(**********************************************************************************
    CppOptimize.m -- Multi-pass optimization pipeline for numerical expressions

    Internal (all used by CppCode/JuliaCode via optimizeExpression):
      optimizeExpression         -- Pipeline orchestrator: runs all passes
      hoistInterpolators         -- Pass 1: extracts global interpolator calls
      orderLookupDefinitions     -- Pass 1 helper: places shared-index defs before their users
      earlySplit                 -- Pass 2: decides single vs multi-kernel split
      dagCSE                     -- Pass 3: DAG-based common subexpression elimination
      fallbackCSE                -- Pass 3 fallback: weighted-frequency CSE
      normalizePowerBases        -- Pass 4: rewrites powers via existing temporaries
      algebraicFactor            -- Pass 5: applies FactorTerms iteratively
      hoistTranscendentals       -- Pass 6: hoists expensive transcendental calls
      buildFMAChain              -- Pass 7 helper: chains FMA patterns from sum terms
      fmaRestructure             -- Pass 7: restructures a*b+c into fma() calls
      extractSummationCore       -- Extracts Plus core from Times[pref, Plus[...]]
      optimizeSubKernel          -- Runs per-kernel optimization passes
      splitIntoSubKernels        -- Post-optimization sub-kernel splitting
      formatDefinitions          -- Formats defs as C++ const auto declarations
                                    (used by Cpp, Julia)
      formatReturnStatement      -- Formats a return statement
                                    (used by Cpp)
      boundedStatement           -- Emits one statement, as partial results if it exceeds
                                    $codeMaxStatementDepth/$codeMaxStatementLength
                                    (used by Cpp)
      stripQuotedNames           -- Removes quotes around CSE variable names
                                    (used by Cpp, Julia)
      getAllVarNames             -- Extracts all variable names from optimized result
                                    (used by Cpp, Julia)

    Pipeline overview:
      GLOBAL: interpolator hoisting -> early split decision
      PER-KERNEL: CSE -> power chains -> factoring -> transcendentals -> FMA
**********************************************************************************)

(**********************************************************************************
    O(1) membership for the placeholder-name lists.

    The split path filters definition lists by name over and over -- once per sub-kernel in
    earlySplit, splitIntoSubKernels and the emitters. Those lists are as long as the kernel has
    hoisted definitions (thousands on a large flow), so a linear MemberQ makes the whole split
    quadratic. Selection ORDER is unchanged: these only replace the predicate, never the list
    being filtered.

    Named makeNameSet rather than nameSet because optimizeSubKernel's topological re-sort already
    has a Module local of that name holding a name -> INDEX map, which is a different thing.
**********************************************************************************)

makeNameSet[names_List] :=
    Association @ Map[# -> True&, names];

inNameSet[set_Association, name_] :=
    TrueQ @ Lookup[set, name, False];

(**********************************************************************************
    Pass 1: Interpolator Call Hoisting
    Extract ALL unique function calls matching $codeOptimizeInterps.
    These are global memory reads (~400 cycle latency) and must be computed once.
**********************************************************************************)

hoistInterpolators[expr_] :=
    Module[{interpPatterns, interpCalls, uniqueCalls, names, rules, newExpr, calls},
        interpPatterns = $codeOptimizeInterps;
        interpCalls = Flatten @ Map[Cases[expr, #, Infinity]&, interpPatterns];
        uniqueCalls = DeleteDuplicates[interpCalls];
        If[Length[uniqueCalls] === 0,
            Return[<|"Expr" -> expr, "Definitions" -> {}, "Count" -> 0|>]
        ];
        (* Use strings as placeholders — CppForm quotes them, stripQuotedNames fixes it *)
        names = Table["_interp" <> ToString[i], {i, 1, Length[uniqueCalls]}];
(* Dispatch, not a bare rule list. A plain list is scanned linearly at every subexpression, so
   the rewrite costs O(|expr| * |rules|) -- and both factors grow with the flow, which made this
   the single largest cost in code generation on a NumTracer kernel (measured: 51 s of a 124 s
   run at 1834 hoisted calls; 2.4 s with Dispatch, byte-identical output). Dispatch only changes
   how the matcher indexes the rules, never which one fires.

   /. rather than //., which is the same thing here at half the cost: every replacement is a
   String, ReplaceAll does not descend into what it replaced, and no pattern in
   $codeOptimizeInterps can match an atom -- so one pass already reaches the fixed point and //.
   only ever paid for a second pass that finds nothing. *)
        rules = Dispatch @ Thread[uniqueCalls -> names];
        newExpr = expr /. rules;
(* A hoisted call can also sit in the ARGUMENTS of other hoisted calls -- sin(phi) inside
   RF(k^2, l^2 - S1 sin(phi)), next to its own _interpK = sin(phi). The definitions name it there
   too, so that it is evaluated once: device compilers do not merge the repeats (nvcc inlines a
   range reduction with local-memory stores per textual sinf), and on a large GPU kernel ~1000
   copies of one sin() in the lookup arguments cost ptxas several times the arithmetic.
   Rewriting only the arguments, with all the rules, never maps a call onto its own name, since a
   call cannot contain itself; and Cases lists a subexpression before anything containing it, so
   every name a definition uses is that of an earlier definition. *)
        calls = Map[Head[#] @@ ((List @@ #) /. rules)&, uniqueCalls];
        Module[{gixDefs, bodies},
            {gixDefs, bodies} = shareGridIndices[calls];
            <|"Expr" -> newExpr,
              "Definitions" -> orderLookupDefinitions[gixDefs, Transpose[{names, bodies}]],
              "Count" -> Length[uniqueCalls]|>
        ]
    ];

(* The _gixK index definitions go in front of the lookups, except one whose argument names a
   hoisted call: that one goes right before the first lookup that reads it. *)
orderLookupDefinitions[gixDefs_List, interpDefs_List] :=
    Module[{interpSet, late},
        If[gixDefs === {}, Return[interpDefs, Module]];
        interpSet = makeNameSet[interpDefs[[All, 1]]];
        late = Association @ Map[#[[1]] -> #&,
            Select[gixDefs, AnyTrue[Cases[#[[2]], _String, {0, Infinity}], inNameSet[interpSet, #]&]&]];
        If[late === <||>, Return[Join[gixDefs, interpDefs], Module]];
        Join[
            Select[gixDefs, !KeyExistsQ[late, #[[1]]]&],
            Flatten[
                Map[
                    Function[d,
                        Append[
                            Map[With[{g = late[#]}, late = KeyDrop[late, #]; g]&,
                                Select[DeleteDuplicates @ Cases[d[[2]], _String, {0, Infinity}], KeyExistsQ[late, #]&]],
                            d]],
                    interpDefs],
                1]]
    ];

(**********************************************************************************
    Pass 1a: Shared coordinate transforms of interpolator lookups
    A lookup f(x) is f.at(f.index(x)), and index() -- the coordinate transform -- is the
    expensive half (log/asinh on the logarithmic grids). Lookups of interpolators on ONE grid
    with identical arguments can share it. Which interpolators share a grid is only known to
    the caller, through $codeSharedInterpolatorGrids.

    Returns {gixDefs, bodies}: the `_gixK` index definitions, and per hoisted call its new
    definition body -- the call itself, or CppMemberCall[f, "at", "_gixK"].
**********************************************************************************)

gridGroupOf[head_] :=
    Module[{name = If[Head[head] === Symbol, SymbolName[head], ToString[head]]},
        FirstPosition[$codeSharedInterpolatorGrids,
            g_List /; MemberQ[Map[If[Head[#] === Symbol, SymbolName[#], ToString[#]]&, g], name], None, {1}]
    ];

shareGridIndices[calls_List] :=
    Module[{keys, groups, gixDefs = {}, bodies = calls, k = 0},
        If[$codeSharedInterpolatorGrids === {}, Return[{{}, calls}]];
        keys = Map[{gridGroupOf[Head[#]], List @@ #}&, calls];
        groups = Select[PositionIndex[keys], Length[#] > 1&];
        KeyValueMap[
            Function[{key, positions},
                If[key[[1]] =!= None,
                    k++;
                    With[{gix = "_gix" <> ToString[k]},
                        AppendTo[gixDefs, {gix, CppMemberCall[Head[calls[[First[positions]]]], "index", Sequence @@ key[[2]]]}];
                        Scan[(bodies[[#]] = CppMemberCall[Head[calls[[#]]], "at", gix])&, positions]
                    ]
                ]
            ],
            groups
        ];
        {gixDefs, bodies}
    ];

(**********************************************************************************
    Pass 1b: Composite-Denominator Hoisting
    Extract every distinct negative-integer power of a composite (Plus/Times) base
    -- the regulated-propagator denominators 1/(M^2 + q*(...)^2) etc. These are NOT
    interpolator leaves, so without global hoisting they fall to the per-sub-kernel
    CSE (Pass 3) and are recomputed once per chunk when the term-sum is split.
    Hoisting them to shared "_den" defs (like interpolators) computes each once.

    Bases are sorted by LeafCount ascending so a denominator nested inside another
    gets a lower index; each def body then substitutes the already-assigned inner
    "_denK" (rules without its own), making the def list topologically ordered.
    Runs AFTER interpolator hoisting, so bases already carry "_interp" placeholders.
**********************************************************************************)

hoistDivisions[expr_] :=
    Module[{cands, uniqueDens, names, rules, newExpr, defs},
        If[Not @ TrueQ[$codeHoistDivisions],
            Return[<|"Expr" -> expr, "Definitions" -> {}, "Count" -> 0|>]
        ];
        (* composite reciprocals: Power[base, n<0] with base a Plus or Times (a shared,
           non-trivial denominator), not a bare symbol/number/placeholder *)
        cands = Cases[expr,
            Power[b_, n_Integer] /; n < 0 && (Head[b] === Plus || Head[b] === Times),
            Infinity];
        (* inner (smaller) denominators first -> def list is dependency-ordered *)
        uniqueDens = SortBy[DeleteDuplicates[cands], LeafCount];
        If[Length[uniqueDens] === 0,
            Return[<|"Expr" -> expr, "Definitions" -> {}, "Count" -> 0|>]
        ];
        names = Table["_den" <> ToString[i], {i, 1, Length[uniqueDens]}];
        rules = Thread[uniqueDens -> names];
(* Dispatch + /. for the whole-expression rewrite, for the reason spelled out in
   hoistInterpolators: a bare rule list is rescanned at every subexpression, and the replacements
   are atoms so one pass is already the fixed point. The per-def bodies below keep the plain list:
   each needs its OWN rule dropped, so they cannot share one Dispatch, and each body is small. *)
        newExpr = expr /. Dispatch[rules];
        (* def body for _denI: replace NESTED denominators (all rules except its own,
           which would otherwise collapse the whole body to its own name) *)
        defs = Table[{names[[i]], uniqueDens[[i]] //. Drop[rules, {i}]}, {i, 1, Length[uniqueDens]}];
        <|"Expr" -> newExpr, "Definitions" -> defs, "Count" -> Length[uniqueDens]|>
    ];

(**********************************************************************************
    Power Basis Normalization
    After CSE, rewrite Power[base, m] in terms of an already-hoisted Power[base, n]
    temporary when m is a nonzero integer multiple of n.  This prevents independent
    hoisting of e.g. powr<2>(l1) and powr<-4>(l1) when the latter is just
    powr<-2>(_cse1).
**********************************************************************************)

normalizePowerBases[expr_, defs_] :=
    Module[
        {powerDefs, grouped, rules, newExpr, newDefs}
        ,
        (* Collect CSE defs that are pure integer powers of a non-string base *)
        powerDefs = Cases[defs, {name_, Power[base_ /; Not[StringQ[base]], n_Integer] /; Abs[n] > 1} :> {name, base, n}];
        If[Length[powerDefs] === 0,
            Return[{expr, defs}]
        ];
        (* Group by base: base -> list of {name, exponent} *)
        grouped = GroupBy[powerDefs, #[[2]]& -> ({#[[1]], #[[3]]}&)];
(* For each base build a rule: Power[base, m] -> Power[repName, m/repN]
   Representative = entry with smallest Abs[n]; tie broken by positive exponent first *)
        rules =
            Flatten @
                KeyValueMap[
                    Function[{base, entries},
                        Module[{rep, repName, repN},
                            rep = First @ SortBy[entries, {Abs[#[[2]]]&, -Sign[#[[2]]]&}];
                            repName = rep[[1]];
                            repN = rep[[2]];
                            (* Inject concrete base, repN, repName so the rule matches literally *)
                            With[{b = base, n = repN, r = repName},
                                HoldPattern[Power[b, m_Integer]] /; m =!= n && Divisible[m, n] :> Power[r, m / n]
                            ]
                        ]
                    ]
                    ,
                    grouped
                ];
        newExpr = expr //. rules;
        newDefs = Map[{#[[1]], #[[2]] //. rules}&, defs];
        {newExpr, newDefs}
    ];

(**********************************************************************************
    Recompute-cost estimate for a CSE candidate (register-pressure-aware CSE).
    Atoms (numbers, symbols, string placeholders) are free; +,* cost 1 per extra arg;
    a small positive integer power (powr<n>, n<=8) costs 1; negative/fractional powers
    (division, pow()) and any other call (sqrt/exp/log/interpolators) cost ~8.
    A candidate is "cheap to rematerialize" when its cost <= $cseCostThreshold, in which
    case it is left inline rather than spending a long-lived register on it.
**********************************************************************************)

cseRematCost[e_] /; NumericQ[e] := 0;
cseRematCost[_Symbol] := 0;
cseRematCost[_String] := 0;
cseRematCost[Power[b_, n_Integer]] := cseRematCost[b] + If[n > 0, If[n <= 8, 1, 2], 8];
cseRematCost[Power[b_, _]] := cseRematCost[b] + 8;
cseRematCost[Times[args__]] := Total[cseRematCost /@ {args}] + (Length[{args}] - 1);
cseRematCost[Plus[args__]] := Total[cseRematCost /@ {args}] + (Length[{args}] - 1);
cseRematCost[_[args__]] := 8 + Total[cseRematCost /@ {args}];
cseRematCost[_] := 8;

cheapToRemat[e_] := TrueQ[$codeCSECostFilter] && cseRematCost[e] <= $cseCostThreshold;

(**********************************************************************************
    DAG-Based Common Subexpression Elimination
    Uses Experimental`OptimizeExpression with fallback to weighted frequency CSE.
**********************************************************************************)

dagCSE[expr_, remainingRegisters_Integer] :=
    Module[{result, assignments, finalExpr, cleanExpr, stringRules, reverseStringRules, stringNames},
        If[remainingRegisters <= 0,
            Return[<|"Expr" -> expr, "Definitions" -> {}|>]
        ];
(* Collect all string placeholders in the expression and temporarily replace
   them with clean symbols so Experimental`OptimizeExpression can work properly *)
        stringNames = DeleteDuplicates @ Cases[expr, _String, Infinity];
        If[Length[stringNames] > 0,
            stringRules = Table[stringNames[[idx]] -> Symbol["placeholder" <> ToString[idx]], {idx, 1, Length[stringNames]}];
            reverseStringRules = Map[Reverse, stringRules];
            cleanExpr = expr //. stringRules;
            ,
            cleanExpr = expr;
            reverseStringRules = {};
        ];
        (* Try Experimental`OptimizeExpression with timeout *)
        result = cgTimed[$ProfileCgOptExpr, Quiet @ TimeConstrained[Experimental`OptimizeExpression[cleanExpr], 120, $Failed]];
        If[result =!= $Failed && Head[result] === Experimental`OptimizedExpression,
            Module[
                {heldBlock, numParts, allAssignments, kept, dropped, inlineRules, cseNames, symbolToString}
                ,
                (* Extract with Hold to prevent Block from evaluating *)
                heldBlock = Extract[result, {1}, Hold];
                If[MatchQ[
                    heldBlock
                    ,
                    Hold[
                        Block[_,
                            _CompoundExpression
                        ]
                    ]
                ],
(* Count CompoundExpression parts without evaluating them.
   Replace wraps the matched sequence in Hold, then Length
   counts Hold's arguments — all without triggering evaluation. *)
                    numParts =
                        Replace[
                            heldBlock
                            ,
                            Hold[
                                    Block[_,
                                        CompoundExpression[args___]
                                    ]
                                ] :> Length[Hold[args]]
                        ];
(* Extract Set expressions (all but last in CompoundExpression).
   Extract with Hold wrapper prevents each Set from evaluating. *)
                    allAssignments = Table[Extract[heldBlock, {1, 2, i}, Hold] /. Hold[Set[var_, val_]] :> {var, val}, {i, 1, numParts - 1}];
(* Extract final expression via Hold then release — the symbolic
   expression doesn't have side effects, so ReleaseHold is safe *)
                    finalExpr = ReleaseHold @ Extract[heldBlock, {1, 2, numParts}, Hold];
(* Register-pressure-aware rematerialization: drop CSE temporaries that are cheap to
   recompute (small positive powers, a single add or multiply) so they are not held in long-lived
   registers across a large basic block. Inline the dropped defs back into the remaining
   defs and the final expression (//. resolves chains of dropped-on-dropped deps). *)
                    If[TrueQ[$codeCSECostFilter] && Length[allAssignments] > 0,
                        Module[{cheapMask, cheapDefs, keepDefs, rematRules},
                            cheapMask = Map[cheapToRemat[#[[2]]]&, allAssignments];
                            cheapDefs = Pick[allAssignments, cheapMask, True];
                            keepDefs = Pick[allAssignments, cheapMask, False];
                            If[Length[cheapDefs] > 0,
                                rematRules = Map[#[[1]] -> #[[2]]&, cheapDefs];
                                finalExpr = finalExpr //. rematRules;
                                allAssignments = Map[{#[[1]], #[[2]] //. rematRules}&, keepDefs];
                            ];
                        ];
                    ];
                    (* Limit to remaining register budget *)
                    If[Length[allAssignments] > remainingRegisters,
                        kept = Take[allAssignments, remainingRegisters];
                        dropped = Drop[allAssignments, remainingRegisters];
                        inlineRules = Map[#[[1]] -> #[[2]]&, dropped];
                        finalExpr = finalExpr //. inlineRules;
                        kept = Map[{#[[1]], #[[2]] //. inlineRules}&, kept];
                        allAssignments = kept;
                    ];
                    (* Rename optimizer symbols to string names "_cseN" *)
                    cseNames = Table["_cse" <> ToString[idx], {idx, 1, Length[allAssignments]}];
                    symbolToString = Table[allAssignments[[idx, 1]] -> cseNames[[idx]], {idx, 1, Length[allAssignments]}];
                    finalExpr = finalExpr //. symbolToString //. reverseStringRules;
                    assignments = Table[{cseNames[[idx]], allAssignments[[idx, 2]] //. symbolToString //. reverseStringRules}, {idx, 1, Length[allAssignments]}];
                    Return[<|"Expr" -> finalExpr, "Definitions" -> assignments|>]
                    ,
                    (* Not the expected structure — try fallback *)
                    fallbackCSE[expr, remainingRegisters]
                ]
            ]
            ,
            (* Fallback: weighted frequency CSE (enhanced version of current algorithm) *)
            fallbackCSE[expr, remainingRegisters]
        ]
    ];

fallbackCSE[expr_, maxVars_Integer] :=
    cgTimed[$ProfileCgFallbackCSE,
    Module[{optList, subexprs, replacementObj, replacementKeys, names, rules, rulesFS, newExpr, definitions},
        optList = $codeOptimizeFunctions;
        subexprs = Flatten @ Map[Cases[expr, #, Infinity]&, optList];
        replacementObj = Select[Counts[subexprs], # > 1&];
        (* Register-pressure-aware: drop cheap-to-recompute candidates (rematerialize). *)
        If[TrueQ[$codeCSECostFilter],
            replacementObj = KeySelect[replacementObj, Not @ cheapToRemat[#]&];
        ];
        replacementObj = TakeLargest[replacementObj, Min[maxVars, Length[replacementObj]]];
        replacementKeys = Keys[replacementObj];
        If[Length[replacementKeys] === 0,
            Return[<|"Expr" -> expr, "Definitions" -> {}|>]
        ];
        (* Use strings as placeholders, same pattern as legacy code *)
        names = Table["_cse" <> ToString[i], {i, 1, Length[replacementKeys]}];
        rules = Table[replacementKeys[[i]] -> names[[i]], {i, 1, Length[replacementKeys]}];
        (* Parallelize FullSimplify across CSE candidates *)
        rulesFS = Thread[parallelSimplify[replacementKeys] -> names];
        newExpr = expr //. Reverse[rules] //. Reverse[rulesFS];
        definitions = Table[{names[[i]], replacementKeys[[i]] //. Reverse[rules[[ ;; i - 1]]] //. Reverse[rulesFS[[ ;; i - 1]]]}, {i, 1, Length[replacementKeys]}];
        <|"Expr" -> newExpr, "Definitions" -> definitions|>
    ]
    ];

(**********************************************************************************
    Algebraic Factoring
    Apply FactorTerms to group additive terms by common multiplicative factors.
**********************************************************************************)

(* per output: FactorTerms on a List could pull a factor common to all outputs out of the List *)
algebraicFactor[exprs_List] :=
    Map[algebraicFactor, exprs];

algebraicFactor[expr_] :=
    Module[{result, prev},
        If[Not @ $codeFactorTerms,
            Return[expr]
        ];
        result = expr;
        Do[
            prev = result;
            result = FactorTerms[result];
            If[result === prev,
                Break[]
            ];
            ,
            {3}
        ];
        result
    ];

(**********************************************************************************
    FMA Pattern Restructuring
    Restructure a*b + c patterns into explicit fma(a, b, c) calls.
    GPU FMA units execute this as a single instruction with better precision.
**********************************************************************************)

buildFMAChain[{}] :=
    0;

buildFMAChain[{x_}] :=
    x;

buildFMAChain[terms_List] :=
    Module[{mulTerms, nonMulTerms, result},
        mulTerms = Select[terms, MatchQ[#, _Times]&];
        nonMulTerms = Select[terms, Not @ MatchQ[#, _Times]&];
        If[Length[mulTerms] === 0,
            Return[Plus @@ terms]
        ];
        (* Build FMA chain: pair each Times term with remaining sum *)
        result =
            If[Length[nonMulTerms] > 0,
                Plus @@ nonMulTerms
                ,
                0
            ];
        (* Chain from last to first for maximum throughput *)
        Do[
            Module[{factors, a, b},
                factors = List @@ mulTerms[[i]];
                a = First[factors];
                b = Times @@ Rest[factors];
                result = fmaGroup[a, b, result];
            ]
            ,
            {i, Length[mulTerms], 1, -1}
        ];
        result
    ];

fmaRestructure[expr_] :=
    If[Not @ $codeFMARestructure,
        expr
        ,
        expr /. p_Plus :> buildFMAChain[List @@ p]
    ];

(**********************************************************************************
    Transcendental Hoisting
    Hoist expensive transcendental calls to temporaries.
    On GPU, these cost 20-100 cycles vs 4 for multiply.
    Accepts maxVars parameter to limit number of hoisted variables.
**********************************************************************************)

hoistTranscendentals[expr_, maxVars_Integer] :=
    Module[{transcCalls, uniqueCalls, names, rules, newExpr, expBases, expPairs, extraDefs},
        If[maxVars <= 0,
            Return[<|"Expr" -> expr, "Definitions" -> {}, "Count" -> 0|>]
        ];
(* Find all transcendental calls with non-trivial arguments.
   Note: Exp[x] evaluates to Power[E, x] in Mathematica, so we must match that form too. *)
        transcCalls = Join[Cases[expr, (h : Exp | cppExp | Log | Sin | Cos | Tan | Sqrt | Tanh | Sinh | Cosh)[a_] /; !AtomQ[a], Infinity], Cases[expr, Power[E, a_] /; !AtomQ[a], Infinity]];
        uniqueCalls = DeleteDuplicates[transcCalls];
        If[Length[uniqueCalls] === 0,
            Return[<|"Expr" -> expr, "Definitions" -> {}, "Count" -> 0|>]
        ];
        (* Detect Exp[x] / Exp[-x] pairs for reciprocal reuse *)
        expBases = Join[Cases[uniqueCalls, (Exp | cppExp)[a_] :> a], Cases[uniqueCalls, Power[E, a_] :> a]];
        expPairs = {};
        extraDefs = {};
        Do[
            If[MemberQ[expBases, -base],
                (* Both Exp[x] and Exp[-x] exist — we'll hoist Exp[x] and derive Exp[-x] via reciprocal *)
                AppendTo[expPairs, base];
            ]
            ,
            {base, expBases}
        ];
        (* Remove Exp[-x] from uniqueCalls if Exp[x] exists, to avoid double-hoisting *)
        uniqueCalls = Select[uniqueCalls, Not[MatchQ[#, (Exp | cppExp)[a_] /; MemberQ[expPairs, -a]] || MatchQ[#, Power[E, a_] /; MemberQ[expPairs, -a]]]&];
        (* Sort by frequency (descending) and limit to maxVars *)
        If[Length[uniqueCalls] > maxVars,
            Module[{freqs},
                freqs = Map[Count[expr, #, Infinity]&, uniqueCalls];
                uniqueCalls = Take[uniqueCalls[[Ordering[freqs, All, GreaterEqual]]], maxVars];
            ];
        ];
        names = Table["_tran" <> ToString[i], {i, 1, Length[uniqueCalls]}];
        rules = Thread[uniqueCalls -> names];
        newExpr = expr //. rules;
        (* For Exp[-x] where Exp[x] was hoisted, replace with powr<-1>(hoisted) *)
        Do[
            Module[{negCall, posCall, posName, negRule},
                posCall = Select[uniqueCalls, MatchQ[#, (Exp | cppExp)[b_] /; b === base]&];
                If[Length[posCall] > 0,
                    posName = posCall[[1]] /. rules;
                    negCall = (Head[posCall[[1]]])[-base];
                    negRule = negCall -> Power[posName, -1];
                    newExpr = newExpr //. negRule;
                ];
            ]
            ,
            {base, DeleteDuplicates[expPairs]}
        ];
        <|"Expr" -> newExpr, "Definitions" -> Table[{names[[i]], uniqueCalls[[i]]}, {i, 1, Length[uniqueCalls]}], "Count" -> Length[uniqueCalls]|>
    ];

(* Backward-compatible no-limit version *)

hoistTranscendentals[expr_] :=
    hoistTranscendentals[expr, Infinity];

(**********************************************************************************
    Early Splitting
    Decides whether to split into sub-kernels BEFORE running per-kernel optimization.
    Only receives interpDefs as global defs; splits the raw expression into chunks.
    Partitions interps into shared (referenced by 2+ kernels) and local (1 kernel).
**********************************************************************************)

(* Extract the summation core from an expression.
   If expr = prefactor * Plus[terms...], returns {prefactor, {term1, term2, ...}}.
   If expr = Plus[terms...], returns {1, {term1, term2, ...}}.
   When multiple Plus factors exist in a Times, selects the largest by LeafCount.
   If expr = h[sum] with h in $codeAdditiveHeads, returns {1, {h[term1], h[term2], ...}}, and
   for prefactor * h[sum] {prefactor, {h[term1], ...}}.
   Otherwise returns {1, {expr}} (single-term, no splitting possible). *)

extractSummationCore[expr_] :=
    Module[
        {innerPlus, prefactors}
        ,
        (* Direct Plus at top level *)
        If[Head[expr] === Plus,
            Return[{1, List @@ expr}]
        ];
        (* Times[prefactors..., Plus[terms...]] — find the largest Plus factor *)
        If[Head[expr] === Times,
            Module[{factors = List @@ expr, plusPositions, headPositions, headTerms, bestPos},
                plusPositions = Flatten @ Position[factors, _Plus, {1}];
                If[Length[plusPositions] > 0,
                    (* Pick the Plus with the largest LeafCount *)
                    bestPos = First @ MaximalBy[plusPositions, LeafCount[factors[[#]]]&];
                    innerPlus = factors[[bestPos]];
                    prefactors = Delete[factors, bestPos];
                    Return[{Times @@ prefactors, List @@ innerPlus}]
                ];
                (* Times[prefactors..., h[sum]] with an additive head h, e.g. 2 Re[sum] *)
                headPositions = Flatten @ Position[factors, h_[_] /; MemberQ[$codeAdditiveHeads, h], {1}, Heads -> False];
                If[Length[headPositions] > 0,
                    bestPos = First @ MaximalBy[headPositions, LeafCount[factors[[#]]]&];
                    headTerms = Last @ extractSummationCore[factors[[bestPos]]];
                    If[Length[headTerms] > 1,
                        Return[{Times @@ Delete[factors, bestPos], headTerms}]
                    ]
                ];
            ];
        ];
        (* h[sum] with an additive head h: split inside it, h[pf (a + b)] == h[pf a] + h[pf b] *)
        If[MatchQ[expr, h_[_] /; MemberQ[$codeAdditiveHeads, h]],
            Module[{pf, terms},
                {pf, terms} = extractSummationCore[First[expr]];
                If[Length[terms] > 1,
                    Return[{1, Map[Head[expr][pf * #]&, terms]}]
                ]
            ]
        ];
        (* No Plus found — single term *)
        {1, {expr}}
    ];

(* Recursively refine a single term for KernelSplitLevel > 1: split the term's largest
   nested Plus in half, `level`-1 times. Returns a list of sub-terms whose sum equals the
   input term (algebraic identity: pf*(a+b) == pf*a + pf*b). Terms with no nested Plus are
   returned unchanged. This turns a single heavy "prefactor * big-polynomial * propagators"
   term into several smaller terms the partitioner can place in separate sub-kernels. *)

splitDeep[term_, level_Integer] :=
    If[level <= 1,
        {term}
        ,
        Module[{pf, subterms, half},
            {pf, subterms} = extractSummationCore[term];
            If[Length[subterms] <= 1,
                {term}
                ,
                half = Ceiling[Length[subterms] / 2];
                Join[
                    splitDeep[pf * (Plus @@ Take[subterms, half]), level - 1],
                    splitDeep[pf * (Plus @@ Drop[subterms, half]), level - 1]
                ]
            ]
        ]
    ];

FunKit::wrappedSum = "The expression exceeds the sub-kernel limit, but its sum is wrapped in `1`[...] and is emitted as one kernel. If `1` distributes over sums, register it with FSetAdditiveHeads.";

earlySplit[interpDefs_, expr_] :=
    Module[
        {prefactor, terms, numTerms, exprComplexity, totalWeight, chunkSize, chunks, subKernelData, interpNames, interpsByName}
        ,
        (* Extract the summation core, handling Times[prefactor, Plus[...]] *)
        {prefactor, terms} = extractSummationCore[expr];
        (* KernelSplitLevel > 1: refine heavy terms by splitting their nested sums, so a
           single big nested term becomes several smaller ones for the partitioner. *)
        If[$kernelSplitLevel > 1,
            terms = Flatten[splitDeep[#, $kernelSplitLevel]& /@ terms]
        ];
        numTerms = Length[terms];
        exprComplexity = Total[LeafCount /@ terms];
        totalWeight = Length[interpDefs] + exprComplexity;
        chunkSize = $codeMaxKernelTerms;
        FunKitDebug[2, "Early split check: ", numTerms, " terms (split level ", $kernelSplitLevel, "), LeafCount ", exprComplexity, ", ", Length[interpDefs], " interp defs, total weight ", totalWeight, " vs threshold ", chunkSize];
        (* Too large, but a one-argument head around the sum blocks the split *)
        If[numTerms <= 1 && totalWeight > chunkSize,
            Replace[expr, (h_[_Plus] | Times[___, h_[_Plus], ___]) :> Message[FunKit::wrappedSum, h]]
        ];
        (* Below threshold or cannot split — single kernel *)
        If[(totalWeight <= chunkSize && numTerms <= chunkSize) || numTerms <= 1,
            Return[<|"Split" -> False, "Expr" -> expr, "SharedDefs" -> interpDefs|>]
        ];
        (* Determine per-chunk size *)
        Module[{targetChunks},
            targetChunks = Max[2, Ceiling[totalWeight / chunkSize]];
            chunkSize = Ceiling[numTerms / targetChunks];
        ];
        chunks = Partition[terms, UpTo[chunkSize]];
        (* Build chunk expressions with prefactor *)
        chunks =
            Map[
                If[prefactor =!= 1,
                    prefactor * Plus @@ #
                    ,
                    Plus @@ #
                ]&
                ,
                chunks
            ];
        earlySplitChunks[interpDefs, chunks]
    ];

(* Multi-output (List) expressions. Every output's summation core is flattened into one list of
   {output, term}, so the splitter chunks the terms of all outputs together; a chunk is then a List
   with, per output, its prefactor times its terms in the chunk (0 where it has none). *)
taggedSummationTerms[exprs_List] :=
    Module[{cores = Map[extractSummationCore, exprs], tagged},
        tagged = Flatten[Table[Map[{j, #}&, cores[[j, 2]]], {j, Length[cores]}], 1];
        If[$kernelSplitLevel > 1,
            tagged = Flatten[Map[Function[{tt}, Map[{tt[[1]], #}&, splitDeep[tt[[2]], $kernelSplitLevel]]], tagged], 1]
        ];
        {cores[[All, 1]], tagged}
    ];

taggedChunkExpr[chunk_List, prefactors_List] :=
    Table[
        With[{ts = Cases[chunk, {j, t_} :> t]},
            If[ts === {}, 0, prefactors[[j]] * Plus @@ ts]
        ],
        {j, Length[prefactors]}
    ];

(* Chunk size of the splitters: Automatic if the terms stay in one kernel. *)
splitChunkSize[numTerms_, totalWeight_] :=
    If[(totalWeight <= $codeMaxKernelTerms && numTerms <= $codeMaxKernelTerms) || numTerms <= 1,
        Automatic
        ,
        Ceiling[numTerms / Max[2, Ceiling[totalWeight / $codeMaxKernelTerms]]]
    ];

earlySplit[interpDefs_, exprs_List] :=
    Module[{prefactors, tagged, chunkSize},
        {prefactors, tagged} = taggedSummationTerms[exprs];
        chunkSize = splitChunkSize[Length[tagged], Length[interpDefs] + Total[LeafCount /@ tagged[[All, 2]]]];
        FunKitDebug[2, "Early split check (", Length[exprs], " outputs): ", Length[tagged], " terms, chunk size ", chunkSize];
        If[chunkSize === Automatic,
            Return[<|"Split" -> False, "Expr" -> exprs, "SharedDefs" -> interpDefs|>]
        ];
        earlySplitChunks[interpDefs, Map[taggedChunkExpr[#, prefactors]&, Partition[tagged, UpTo[chunkSize]]]]
    ];

(* The sub-kernels of earlySplit for the given chunk expressions. *)
earlySplitChunks[interpDefs_, chunks_] :=
    Module[{interpNames, interpsByName, subKernelData},
        (* Partition interp defs: shared (used by 2+ chunks) vs local (1 chunk) *)
        interpNames = #[[1]]& /@ interpDefs;
        interpsByName = Association @ Table[interpDefs[[i, 1]] -> interpDefs[[i]], {i, Length[interpDefs]}];
        Module[
            {chunkRefs, useCounts, sharedNames, sharedSet, sharedDefs, defsByName}
            ,
            (* name -> definition, for transitive reference expansion *)
            defsByName = Association @ Table[interpDefs[[i, 1]] -> interpDefs[[i]], {i, Length[interpDefs]}];
            (* Find which def names each chunk references -- TRANSITIVELY: a chunk that
               references _den5 also "uses" every _interp/_den that _den5's body reads,
               so a denominator shared across chunks (and its inputs) is correctly counted
               as shared rather than dropped or recomputed per chunk. *)
            chunkRefs =
                Map[
                    Function[{chunk},
                        Module[{refs, prevLen = -1},
                            (* level {0, Infinity}: a chunk (or def body) that IS a bare
                               placeholder string -- e.g. a term that is a single hoisted
                               reciprocal _denK with no other factors -- sits at level 0 and
                               would be missed by the default Infinity (= {1, Infinity}). *)
                            refs = Intersection[interpNames, DeleteDuplicates @ Cases[chunk, _String, {0, Infinity}]];
                            While[Length[refs] =!= prevLen,
                                prevLen = Length[refs];
                                refs = DeleteDuplicates @ Join[refs,
                                    Intersection[interpNames,
                                        Flatten @ Map[Cases[defsByName[#][[2]], _String, {0, Infinity}]&, refs]]];
                            ];
                            refs
                        ]
                    ],
                    chunks
                ];
            (* Count how many chunks reference each interp/den *)
            useCounts = Counts[Flatten[chunkRefs]];
            sharedNames = Keys @ Select[useCounts, # > 1&];
            sharedSet = makeNameSet[sharedNames];
            sharedDefs = Select[interpDefs, inNameSet[sharedSet, #[[1]]]&];
            (* Build sub-kernel data with local interps *)
            subKernelData =
                Table[
                    Module[{localInterpNames, localSet, localInterps},
                        localInterpNames = Select[chunkRefs[[i]], Not @ inNameSet[sharedSet, #]&];
                        localSet = makeNameSet[localInterpNames];
                        localInterps = Select[interpDefs, inNameSet[localSet, #[[1]]]&];
                        <|"Expr" -> chunks[[i]], "InterpDefs" -> localInterps|>
                    ]
                    ,
                    {i, Length[chunks]}
                ];
            <|"Split" -> True, "SharedDefs" -> sharedDefs, "SubKernels" -> subKernelData|>
        ]
    ];

(**********************************************************************************
    Per-Kernel Optimization
    Runs CSE, power chains, factoring, transcendental hoisting, and FMA
    independently for a single sub-kernel expression with its own register budget.
**********************************************************************************)

optimizeSubKernel[expr_, sharedDefCount_Integer] :=
    Module[{e, perKernelBudget, cseResult, cseDefs, remainingBudget, tranResult, allDefs},
        perKernelBudget = Max[0, $availableRegisters - sharedDefCount];
        FunKitDebug[2, "  Per-kernel budget: ", perKernelBudget, " (registers=", $availableRegisters, ", shared=", sharedDefCount, ")"];
        e = expr;
        (* CSE with per-kernel budget *)
        cseResult = cgTimed[$ProfileCgCSE, dagCSE[e, perKernelBudget]];
        e = cseResult["Expr"];
        cseDefs = cseResult["Definitions"];
        FunKitDebug[2, "  CSE found ", Length[cseDefs], " subexpressions"];
(* Normalize power bases: rewrite Power[base, m] using an already-hoisted
   Power[base, n] temporary when m is a nonzero integer multiple of n *)
        {e, cseDefs} = cgTimed[$ProfileCgPowerNorm, normalizePowerBases[e, cseDefs]];
(* Topological sort: normalizePowerBases can introduce forward references
   (e.g. _cse6 = 1/_cse7 when _cse7 = l1^2) by rewriting powers in terms
   of later-defined temporaries.  Re-sort so each def comes after its deps. *)
        If[Length[cseDefs] > 1,
            cseDefs = cgTimed[$ProfileCgTopoSort, Module[{names, nameSet, deps, visited, order, visit},
                names = cseDefs[[All, 1]];
                nameSet = Association @ Table[names[[i]] -> i, {i, Length[names]}];
                deps = Map[
                    Function[{def}, Select[Cases[def[[2]], _String, Infinity], KeyExistsQ[nameSet, #]&]],
                    cseDefs
                ];
                visited = <||>;
                order = {};
                visit[idx_] := (
                    If[Lookup[visited, idx, False], Return[]];
                    visited[idx] = True;
                    Scan[Function[{dep}, visit[nameSet[dep]]], deps[[idx]]];
                    AppendTo[order, idx];
                );
                Do[visit[i], {i, 1, Length[cseDefs]}];
                cseDefs[[order]]
            ]];
        ];
        FunKitDebug[2, "  Power basis normalization done"];
        (* Algebraic factoring *)
        cgTimed[$ProfileCgFactor,
            If[Length[cseDefs] > 0,
(* Serial, deliberately. This used to take the same opportunistic ParallelMap that
   parallelSimplify does -- gated on item COUNT alone, which says nothing about the work. It is a
   measured loss in every regime, because FactorTerms on these inputs is far cheaper than one WSTP
   round trip, and on a split kernel the map runs once per sub-kernel:

     regime                              ParallelMap   serial
     NumTracer, unsplit (few huge defs)     0.010 s    0.0003 s
     NumTracer, 120 sub-kernels             1.338 s    0.131 s
     ZA4 (dense polynomial)                 0.035 s    0.0002 s

   parallelSimplify keeps its parallel branch -- there it wins in every one of those regimes
   (17.4 -> 3.8 s on the first), because Simplify actually is expensive per item. *)
                Module[{allExprsToFactor, factoredExprs},
                    allExprsToFactor = Prepend[cseDefs[[All, 2]], e];
                    factoredExprs = Map[algebraicFactor, allExprsToFactor];
                    e = factoredExprs[[1]];
                    cseDefs = Table[{cseDefs[[idx, 1]], factoredExprs[[idx + 1]]}, {idx, 1, Length[cseDefs]}];
                ];
                ,
                e = algebraicFactor[e];
            ]
        ];
        (* Transcendental hoisting with remaining budget *)
        remainingBudget = Max[0, perKernelBudget - Length[cseDefs]];
        tranResult = cgTimed[$ProfileCgTranscendental, hoistTranscendentals[e, remainingBudget]];
        e = tranResult["Expr"];
        FunKitDebug[2, "  Transcendental hoisting: ", tranResult["Count"], " (budget was ", remainingBudget, ")"];
        (* FMA restructuring *)
        e = cgTimed[$ProfileCgFMA, fmaRestructure[e]];
        allDefs = Join[cseDefs, tranResult["Definitions"]];
        If[Length[allDefs] > 0,
            allDefs = cgTimed[$ProfileCgFMA, Map[{#[[1]], fmaRestructure[#[[2]]]}&, allDefs]];
        ];
        <|"Expr" -> e, "Definitions" -> allDefs|>
    ];

(**********************************************************************************
    Legacy Sub-Kernel Splitting (post-optimization)
    Used by the single-kernel path to split into sub-kernels after optimization,
    when the combined defs + expression exceed $codeMaxKernelTerms.
**********************************************************************************)

splitIntoSubKernels[allDefs_, finalExpr_] :=
    Module[
        {terms, numTerms, chunkSize, chunks, subKernels, sharedDefs, defNames, defsByName, prefactor, exprComplexity, totalWeight}
        ,
        (* Extract the summation core, handling Times[prefactor, Plus[...]] *)
        {prefactor, terms} = extractSummationCore[finalExpr];
        numTerms = Length[terms];
        exprComplexity = Total[LeafCount /@ terms];
        totalWeight = Length[allDefs] + exprComplexity;
        chunkSize = $codeMaxKernelTerms;
        FunKitDebug[2, "Sub-kernel check: ", numTerms, " terms, LeafCount ", exprComplexity, ", ", Length[allDefs], " defs, total weight ", totalWeight, " vs threshold ", chunkSize];
        If[(totalWeight <= chunkSize && numTerms <= chunkSize) || numTerms <= 1,
            (* Below threshold or single term — no split needed *)
            Return[<|"UseSubKernels" -> False, "Definitions" -> allDefs, "Expr" -> finalExpr|>]
        ];
(* Determine per-chunk size: aim for chunks where each chunk's
   LeafCount stays under the budget *)
        Module[{targetChunks},
            targetChunks = Max[2, Ceiling[totalWeight / chunkSize]];
            chunkSize = Ceiling[numTerms / targetChunks];
        ];
        (* Partition into sub-kernel chunks *)
        chunks = Partition[terms, UpTo[chunkSize]];
        subKernelsOfChunks[allDefs,
            Map[If[prefactor =!= 1, prefactor * Plus @@ #, Plus @@ #]&, chunks]]
    ];

splitIntoSubKernels[allDefs_, finalExprs_List] :=
    Module[{prefactors, tagged, chunkSize},
        {prefactors, tagged} = taggedSummationTerms[finalExprs];
        chunkSize = splitChunkSize[Length[tagged], Length[allDefs] + Total[LeafCount /@ tagged[[All, 2]]]];
        If[chunkSize === Automatic,
            Return[<|"UseSubKernels" -> False, "Definitions" -> allDefs, "Expr" -> finalExprs|>]
        ];
        subKernelsOfChunks[allDefs, Map[taggedChunkExpr[#, prefactors]&, Partition[tagged, UpTo[chunkSize]]]]
    ];

(* The sub-kernels of splitIntoSubKernels for the given chunk expressions. *)
subKernelsOfChunks[allDefs_, chunkExprs_] :=
    Module[{defNames, defsByName, subKernels, sharedDefs},
        (* Build name -> definition mapping *)
        defNames = #[[1]]& /@ allDefs;
        defsByName = Association @ Table[allDefs[[i, 1]] -> allDefs[[i]], {i, Length[allDefs]}];
        (* For each chunk, find which definitions it references *)
        subKernels =
            Table[
                Module[{referencedNames, relevantDefs},
                    referencedNames = Intersection[defNames, DeleteDuplicates @ Cases[chunkExpr, _String, Infinity]];
                    (* Also include definitions referenced by other definitions (transitive) *)
                    Module[{prevLen = 0},
                        While[
                            Length[referencedNames] =!= prevLen
                            ,
                            prevLen = Length[referencedNames];
                            referencedNames = DeleteDuplicates @ Join[referencedNames, Intersection[defNames, Flatten @ Map[Cases[defsByName[#][[2]], _String, Infinity]&, referencedNames]]];
                        ];
                    ];
                    relevantDefs = With[{refSet = makeNameSet[referencedNames]},
                        Select[allDefs, inNameSet[refSet, #[[1]]]&]];
                    <|"Terms" -> chunkExpr, "Definitions" -> relevantDefs|>
                ]
                ,
                {chunkExpr, chunkExprs}
            ];
        (* Find definitions used by multiple sub-kernels — these are "shared" *)
        Module[{allUsed, useCounts, sharedNames, sharedSet},
            allUsed = Flatten @ Map[#["Definitions"][[All, 1]]&, subKernels];
            useCounts = Counts[allUsed];
            sharedNames = Keys @ Select[useCounts, # > 1&];
            sharedSet = makeNameSet[sharedNames];
            sharedDefs = Select[allDefs, inNameSet[sharedSet, #[[1]]]&];
            (* Remove shared defs from per-kernel defs *)
            subKernels = Map[<|"Terms" -> #["Terms"], "Definitions" -> Select[#["Definitions"], Not @ inNameSet[sharedSet, #[[1]]]&]|>&, subKernels];
        ];
        <|"UseSubKernels" -> True, "SharedDefinitions" -> sharedDefs, "SubKernels" -> subKernels|>
    ];

(**********************************************************************************
    Pipeline Orchestrator
    Runs all passes and returns an Association with optimization results.

    GLOBAL: interpolator hoisting → early split decision
    PER-KERNEL: CSE → power chains → factoring → transcendentals → FMA
**********************************************************************************)

optimizeExpression[equation_] :=
    Module[{expr, interpResult, interpCount, divResult, divCount, globalDefs, splitResult, sharedDefs, subKernels, result, allDefs},
        FunKitDebug[1, "Starting optimization pipeline (optimize = ", $codeOptimize, ")"];
        (* If optimization is disabled, return raw expression with no passes *)
        If[!TrueQ[$codeOptimize],
            Return[<|"Definitions" -> {}, "Expr" -> equation, "UseSubKernels" -> False|>]
        ];
        expr = equation;
        (* === GLOBAL PASSES === *)
        (* Pass 1: Interpolator hoisting — extract global memory reads *)
        interpResult = cgTimed[$ProfileCgHoist, hoistInterpolators[expr]];
        expr = interpResult["Expr"];
        interpCount = interpResult["Count"];
        FunKitDebug[2, "Hoisted ", interpCount, " interpolator calls"];
        (* Pass 1b: Composite-denominator hoisting — share reciprocals across chunks *)
        divResult = cgTimed[$ProfileCgHoistDiv, hoistDivisions[expr]];
        expr = divResult["Expr"];
        divCount = divResult["Count"];
        FunKitDebug[2, "Hoisted ", divCount, " composite denominators"];
        (* global defs: interps FIRST, then denominators (which reference interps) *)
        globalDefs = Join[interpResult["Definitions"], divResult["Definitions"]];
        (* Pass 2: Early split decision *)
        splitResult = cgTimed[$ProfileCgSplit, earlySplit[globalDefs, expr]];
        FunKitDebug[2, "Early split: ", splitResult["Split"]];
        (* === PER-KERNEL PASSES === *)
        If[TrueQ[splitResult["Split"]],
            (* Multi-kernel path: optimize each sub-kernel independently *)
            sharedDefs = splitResult["SharedDefs"];
            subKernels =
                Table[
                    Module[{kernelResult, localInterpDefs, totalShared, t0},
                        localInterpDefs = splitResult["SubKernels"][[i]]["InterpDefs"];
                        totalShared = Length[sharedDefs] + Length[localInterpDefs];
                        FunKitDebug[2, "Optimizing sub-kernel ", i, " of ", Length[splitResult["SubKernels"]], " (shared=", Length[sharedDefs], ", localInterps=", Length[localInterpDefs], ")"];
(* Per-sub-kernel wall time, recorded only under the profiling switch: this loop is the unit any
   parallelisation maps over, so its skew is the Amdahl bound on that. See PrintCodegenProfile. *)
                        t0 = If[TrueQ[$ProfileCodegenOn], AbsoluteTime[], 0];
                        kernelResult = optimizeSubKernel[splitResult["SubKernels"][[i]]["Expr"], totalShared];
                        If[TrueQ[$ProfileCodegenOn],
                            AppendTo[$ProfileCgSubKernelTimes, AbsoluteTime[] - t0]
                        ];
(* Disambiguate this block's minted names. dagCSE/fallbackCSE/hoistTranscendentals each number from
   1 on every call, so `_cse6` in this block and `_cse6` in another are unrelated values. That is
   harmless while both stay block-scoped, but CppCode lifts type-introducing defs into one shared
   scope to make them nameable at the `_T` decltype -- and two same-named lifts are a miscompile
   (see the guard in Cpp.m). Suffixing here is the fix: the minters stay simple, and the caller,
   which is the only place that knows the block index, makes the names globally unique.

   Only kernelResult's names are renamed. localInterpDefs are `_interpN`/`_denN` from the GLOBAL
   hoisting passes -- already unique, and shared by reference across blocks, so renaming them per
   block would break exactly the sharing they exist for.

   The names are String atoms in the expression, so ReplaceAll matches whole names: no `_cse1`
   vs `_cse12` prefix hazard. Suffix rather than prefix keeps the `_cse`/`_tran` prefix grammar
   intact for the other backends, and `_cse6_k3` stays inside $placeholderNameChar so
   stripQuotedNames keeps its fast path. *)
                        Module[{localNames, renameRules},
                            localNames = kernelResult["Definitions"][[All, 1]];
                            If[localNames =!= {},
                                renameRules = Thread[localNames -> Map[# <> "_k" <> ToString[i]&, localNames]];
                                kernelResult = <|
                                    "Expr" -> (kernelResult["Expr"] /. renameRules),
                                    "Definitions" -> Map[{#[[1]] /. renameRules, #[[2]] /. renameRules}&, kernelResult["Definitions"]]
                                |>;
                            ];
                        ];
                        <|"Terms" -> kernelResult["Expr"], "Definitions" -> Join[localInterpDefs, kernelResult["Definitions"]]|>
                    ]
                    ,
                    {i, Length[splitResult["SubKernels"]]}
                ];
            (* Apply FMA to shared definitions *)
            If[Length[sharedDefs] > 0,
                sharedDefs = Map[{#[[1]], fmaRestructure[#[[2]]]}&, sharedDefs];
            ];
            FunKitDebug[2, "Multi-kernel optimization complete: ", Length[subKernels], " sub-kernels"];
            <|"UseSubKernels" -> True, "SharedDefinitions" -> sharedDefs, "SubKernels" -> subKernels|>
            ,
            (* Single-kernel path: optimize the whole expression *)
            result = optimizeSubKernel[expr, interpCount + divCount];
            allDefs = Join[globalDefs, result["Definitions"]];
            FunKitDebug[2, "Single-kernel optimization complete: ", Length[allDefs], " total defs"];
            (* Try splitting for registers if expression is large *)
            splitResult = cgTimed[$ProfileCgSplit, splitIntoSubKernels[allDefs, result["Expr"]]];
            FunKitDebug[2, "Post-optimization split: SubKernels=", TrueQ[splitResult["UseSubKernels"]]];
            splitResult
        ]
    ];

(**********************************************************************************
    Statement Bounds
    Compilers fail on single statements, whatever the file size: clang rejects or crashes on
    deeply nested brackets, and one multi-megabyte statement exhausts g++'s memory. fmaRestructure
    turns a sum of N products into an fma chain N levels deep, so a large kernel exceeds both.
    boundedStatement emits a statement with more than $codeMaxStatementDepth nested brackets
    or more than $codeMaxStatementLength characters as a sequence of `const auto` partial
    results, each within both bounds.

    Only subexpressions that C++ evaluates as a unit anyway are named: a call `f<..>(...)`,
    a parenthesized group, an argument of a call, and a leading run `t1 + ... + tk` of a sum
    (a sum associates to the left). An fma chain is cut into partial chains evaluated innermost
    first. Order and grouping of every operation are unchanged and no multiplication is named
    apart from the addition it feeds, so the result is bitwise the same, also where the compiler
    contracts a * b + c into an fma. Substituting the definitions back reproduces the statement
    character for character.
**********************************************************************************)

(* One pass over the statement codes `c` (string literals blanked by the caller). Per bracket `(`
   or `{`, in opening order: its position, the position of its closing bracket, the enclosing
   bracket (0 at top level), its nesting level and the deepest level inside it. Then per comma
   the bracket whose arguments it separates. *)

scanBrackets =
    Compile[{{c, _Integer, 1}, {nb, _Integer}, {nc, _Integer}},
        Module[{open = Table[0, {nb}], close = Table[0, {nb}], parent = Table[0, {nb}], level = Table[0, {nb}],
                deepest = Table[0, {nb}], owner = Table[0, {nc}], stack = Table[0, {nb + 1}], sp = 0, k = 0, j = 0, top = 0},
            Do[
                Which[
                    c[[i]] == 40 || c[[i]] == 123,
                        k++;
                        open[[k]] = i;
                        If[sp > 0,
                            parent[[k]] = stack[[sp]]
                        ];
                        sp++;
                        stack[[sp]] = k;
                        level[[k]] = sp;
                        deepest[[k]] = sp
                    ,
                    c[[i]] == 41 || c[[i]] == 125,
                        top = stack[[sp]];
                        close[[top]] = i;
                        sp--;
                        If[sp > 0,
                            deepest[[stack[[sp]]]] = Max[deepest[[stack[[sp]]]], deepest[[top]]]
                        ]
                    ,
                    c[[i]] == 44,
                        j++;
                        If[sp > 0,
                            owner[[j]] = stack[[sp]]
                        ]
                ]
                ,
                {i, Length[c]}
            ];
            Join[open, close, parent, level, deepest, owner]
        ]
    ];

(* Codes of a statement with every character inside a string literal set to 0, and the bracket
   nesting level after each character. *)

statementCodes[s_String] :=
    Module[{codes = ToCharacterCode[s], c},
        c = codes * (1 - Mod[Accumulate[1 - Unitize[codes - 34]], 2]);
        {c, Accumulate[(1 - Unitize[c - 40]) + (1 - Unitize[c - 123]) - (1 - Unitize[c - 41]) - (1 - Unitize[c - 125])]}
    ];

(* For each of the sorted positions `ps`, the index of the piece it falls into when the text is
   cut at the sorted positions `seps` (1 = before the first cut). *)

pieceIndex[seps_List, ps_List] :=
    Ordering[Ordering[Join[seps, ps]]][[Length[seps] + 1 ;;]] - Range[Length[ps]] + 1;

(* {defs, residual}: the partial results {name, code} in evaluation order and the statement's
   right-hand side in terms of them. Every code has at most `target` characters and maxDepth
   nested brackets (one term of a sum longer than `target` stays whole). *)

splitStatement[rhs_String, stem_String, target_, maxDepth_] :=
    Module[{c, depthAt, n, nb, scan, open, close, parent, level, deepest, owner, commaPos, start, kind, rawLen, resLen,
            resDepth, marks, kidsOf, commasOf, nameLen, items = Internal`Bag[], additiveOps = None, hoistNode, nodeLen, hoistLargest,
            doSlot, doNode, dirty, names, kidsOfItem, stack, codeOf, calls},
        {c, depthAt} = statementCodes[rhs];
        n = Length[c];
        If[n === 0 || depthAt[[-1]] =!= 0 || Min[depthAt] < 0,
            Return[{{}, rhs}, Module]
        ];
        (* call heads `name(`, `name<...>(` or `obj.name(`; a comma in their template arguments
           separates no call arguments *)
        calls = Select[StringPosition[rhs, RegularExpression["[A-Za-z_][\\w.:]*(?:<[^<>()\"]*>)?\\("], Overlaps -> False], c[[#[[2]]]] == 40&];
        Scan[(c[[#[[1]] ;; #[[2]]]] *= Unitize[c[[#[[1]] ;; #[[2]]]] - 44])&, calls];
        nb = Total[(1 - Unitize[c - 40]) + (1 - Unitize[c - 123])];
        scan = scanBrackets[c, nb, Total[1 - Unitize[c - 44]]];
        {open, close, parent, level, deepest} = Table[scan[[i nb + 1 ;; (i + 1) nb]], {i, 0, 4}];
        owner = scan[[5 nb + 1 ;;]];
        commaPos = Pick[Range[n], c, 44];
        (* kind: 1 call, 2 parenthesized group, 3 braced list (only ever named element-wise); a
           call starts at its head *)
        start = open;
        kind = 2 + (1 - Unitize[c[[open]] - 123]);
        If[calls =!= {},
            With[{ks = Lookup[AssociationThread[open, Range[nb]], calls[[All, 2]]]},
                start[[ks]] = calls[[All, 1]];
                kind[[ks]] = 1
            ]
        ];
        rawLen = close - start + 1;
        resLen = rawLen;
        resDepth = deepest - level + 1;
        marks = ConstantArray[0, nb];
        nameLen = StringLength[stem] + 2 + IntegerLength[n];
        hoistNode[k_] :=
            (
                Internal`StuffBag[items, {start[[k]], close[[k]]}];
                marks[[k]] = 1
            );
        (* current length of nodes: their name if named *)
        nodeLen[ks_] :=
            resLen[[ks]] + marks[[ks]] (nameLen - resLen[[ks]]);
        (* name the longest of the nodes `cands` until `len` is at most `limit`; returns the new length *)
        hoistLargest[cands_, len0_, limit_] :=
            Module[{len = len0},
                Do[
                    If[len <= limit || resLen[[k]] <= nameLen,
                        Break[]
                    ];
                    hoistNode[k];
                    len -= resLen[[k]] - nameLen
                    ,
                    {k, SortBy[Select[cands, kind[[#]] =!= 3 && marks[[#]] === 0&], -resLen[[#]]&]}
                ];
                len
            ];
        (* One expression: an argument, a group's content or the whole right-hand side, at bracket
           level lvl, containing the nodes `kids`. Returns {length, depth, first, last} after naming. *)
        doSlot[a0_, b0_, lvl_, kids_] :=
            Module[{a = a0, b = b0, len, ops},
                While[a <= b && c[[a]] == 32, a++];
                While[b >= a && c[[b]] == 32, b--];
                If[a > b,
                    Return[{0, 0, a, b}, Module]
                ];
                len = b - a + 1 - Total[rawLen[[kids]] - resLen[[kids]]];
                Scan[
                    (hoistNode[#]; len -= resLen[[#]] - nameLen)&,
                    Select[kids, kind[[#]] =!= 3 && resDepth[[#]] >= maxDepth&]
                ];
                If[len > target,
                    If[additiveOps === None,
                        additiveOps = Select[StringPosition[rhs, " + " | " - ", Overlaps -> False][[All, 1]], c[[# + 1]] =!= 0&]
                    ];
                    ops = Pick[additiveOps, UnitStep[additiveOps - a] UnitStep[b - additiveOps], 1];
                    ops = Pick[ops, depthAt[[ops]], lvl];
                    len =
                        If[ops === {},
                            hoistLargest[kids, len, target]
                            ,
                            (* a sum: name leading runs of terms, after shortening every term that
                               cannot share a statement with a name. The first run has two terms or
                               more: a lone product `a * b` named apart from `a * b + c * d` would
                               change which multiplication a contracting compiler fuses into the add. *)
                            Module[{termOf, termLen, limit, cur},
                                termOf = pieceIndex[ops, open[[kids]]];
                                termLen = Differences[Join[{a - 3}, ops, {b + 1}]] - 3 -
                                    Lookup[GroupBy[Transpose[{termOf, rawLen[[kids]] - nodeLen[kids]}], First -> Last, Total],
                                        Range[Length[ops] + 1], 0];
                                Do[
                                    limit = If[t <= 2, Floor[(target - nameLen - 3) / 2], target - nameLen - 3];
                                    If[termLen[[t]] > limit,
                                        termLen[[t]] = hoistLargest[Pick[kids, termOf, t], termLen[[t]], limit]
                                    ]
                                    ,
                                    {t, Length[termLen]}
                                ];
                                cur = termLen[[1]];
                                Do[
                                    If[t > 2 && cur + 3 + termLen[[t]] > target,
                                        Internal`StuffBag[items, {a, ops[[t - 1]] - 1}];
                                        cur = nameLen
                                    ];
                                    cur += 3 + termLen[[t]]
                                    ,
                                    {t, 2, Length[termLen]}
                                ];
                                cur
                            ]
                        ]
                ];
                {len, Max[0, resDepth[[Select[kids, marks[[#]] === 0&]]]], a, b}
            ];
        (* A bracket node whose descendants are done: bound its arguments, then the node itself *)
        doNode[k_] :=
            Module[{kids = Lookup[kidsOf, k, {}], seps, slots, kidSlot, len, ds},
                seps = commaPos[[Lookup[commasOf, k, {}]]];
                kidSlot = pieceIndex[seps, open[[kids]]];
                slots = MapIndexed[doSlot[#1[[1]] + 1, #1[[2]] - 1, level[[k]], Pick[kids, kidSlot, #2[[1]]]]&,
                    Partition[Join[{open[[k]]}, seps, {close[[k]]}], 2, 1]];
                len = rawLen[[k]] - Total[slots[[All, 4]] - slots[[All, 3]] + 1 - slots[[All, 1]]];
                ds = slots[[All, 2]];
                (* name arguments: of a braced list to keep it below the bound (it cannot be named
                   itself), of a call that is too long; never an argument that is a braced list *)
                Do[
                    If[c[[slots[[j, 3]]]] =!= 123 && slots[[j, 1]] > nameLen &&
                            ((kind[[k]] === 3 && ds[[j]] >= maxDepth - 1) || (kind[[k]] =!= 2 && len > target)),
                        Internal`StuffBag[items, slots[[j, 3 ;; 4]]];
                        len -= slots[[j, 1]] - nameLen;
                        ds[[j]] = 0
                    ]
                    ,
                    {j, If[kind[[k]] === 3, Range[Length[slots]], Ordering[slots[[All, 1]], All, Greater]]}
                ];
                resLen[[k]] = len;
                resDepth[[k]] = 1 + Max[0, ds]
            ];
        (* nodes that need work, inner ones first; all others are kept as they are *)
        dirty = Select[Range[nb], rawLen[[#]] > target || resDepth[[#]] > maxDepth - If[kind[[#]] === 3, 1, 0]&];
        kidsOf = PositionIndex[parent];
        commasOf = PositionIndex[owner];
        Scan[doNode, SortBy[dirty, close[[#]]&]];
        doSlot[1, n, 0, Lookup[kidsOf, 0, {}]];
        (* Emit: inner definitions first; each code is its range with the ranges of the
           definitions directly inside replaced by their names. *)
        items = SortBy[DeleteDuplicates[Internal`BagPart[items, All]], {#[[2]]&, -#[[1]]&}];
        names = Table[stem <> "_p" <> ToString[i], {i, Length[items]}];
        kidsOfItem = Association[0 -> {}];
        stack = {0};
        Do[
            While[stack[[-1]] =!= 0 && items[[stack[[-1]], 2]] < items[[i, 1]],
                stack = Most[stack]
            ];
            kidsOfItem[stack[[-1]]] = Append[Lookup[kidsOfItem, stack[[-1]], {}], i];
            AppendTo[stack, i]
            ,
            {i, SortBy[Range[Length[items]], {items[[#, 1]]&, -items[[#, 2]]&}]}
        ];
        codeOf[{s_, e_}, ks_] :=
            StringJoin @ Riffle[
                StringTake[rhs, Partition[Join[{s}, Flatten[Map[{#[[1]] - 1, #[[2]] + 1}&, items[[ks]]]], {e}], 2]],
                names[[ks]]];
        {
            Table[{names[[i]], codeOf[items[[i]], Lookup[kidsOfItem, i, {}]]}, {i, Length[items]}],
            codeOf[{1, n}, kidsOfItem[0]]
        }
    ];

(* `lhs <> rhs <> end`, preceded by the partial results of rhs if the statement exceeds a bound.
   `stem` names the partial results (stem_p1, stem_p2, ...): unique in the statement's scope. *)

boundedStatement[lhs_String, rhs_String, end_String, stem_String] :=
    Module[{maxLen = $codeMaxStatementLength, maxDepth = $codeMaxStatementDepth, defs, residual},
        If[StringLength[lhs] + StringLength[rhs] + StringLength[end] <= maxLen &&
                (StringLength[rhs] <= maxDepth || Max[0, Last[statementCodes[rhs]]] <= maxDepth),
            Return[lhs <> rhs <> end, Module]
        ];
        {defs, residual} = splitStatement[rhs, stem,
            maxLen - Max[StringLength[lhs] + StringLength[end],
                StringLength["const auto  = ();"] + StringLength[stem] + 2 + IntegerLength[StringLength[rhs]]],
            maxDepth];
        StringJoin[Map["const auto " <> #[[1]] <> " = " <> #[[2]] <> ";\n"&, defs]] <> lhs <> residual <> end
    ];

(**********************************************************************************
    Formatting: Convert optimized result to C++ code string
**********************************************************************************)

formatDefinitions[defs_] :=
    Module[{simplifiedExprs, result = ""},
        If[Length[defs] === 0,
            Return[""]
        ];
        (* FullSimplify is the dominant cost — parallelize it across definitions *)
        simplifiedExprs = parallelSimplify[defs[[All, 2]]];
(* One printer-rule installation for the whole batch, not one per definition (see
   withCppFormRules in Cpp.m). A split kernel calls this once per sub-kernel with a definition
   list each time, so the per-call install was over half of CppForm's total cost. *)
        result =
            withCppFormRules[
                StringJoin @ Table[boundedStatement["const auto " <> defs[[i, 1]] <> " = ", cppFormBatched[simplifiedExprs[[i]]], ";", defs[[i, 1]]] <> "\n", {i, 1, Length[defs]}]
            ];
        result <> "\n"
    ];

formatReturnStatement[expr_] :=
    boundedStatement["  return ", CppForm[expr], ";", "_ret"];

(* One pass over the code with an O(1) membership test, not one StringReplace rule per name.
   The rule-list form costs O(|code| * |names|), and BOTH grow with the flow: `names` is every
   placeholder in the whole kernel and this is called once per sub-kernel, so on a NumTracer
   kernel it was 5.6 s of a 124 s run, against 0.05 s here for byte-identical output.

   The scanned token is restricted to the placeholder alphabet -- an underscore-or-word-character
   run, which is what hoistInterpolators/hoistDivisions/dagCSE/hoistTranscendentals mint (_interpN,
   _denN, _cseN, _tranN) -- rather than "anything between two quotes". That matters for an EMPTY
   string literal in the emitted code: `"" + "_cse1"` would let a quote-agnostic scan pair the
   closing quote of `""` with the opening quote of `"_cse1"`, shifting the parity for the rest of
   the line and leaving the real placeholder quoted. A name-character run cannot start on the `"`
   of an empty literal, so the scan re-syncs.

   Note WordCharacter does NOT include "_", so the alternative below has to spell it out; a guard
   that forgets it sends every call down the slow fallback and the pass silently goes quadratic
   again. Names outside the alphabet do fall back to the exact rule-list form, so correctness
   never depends on the caller's naming scheme. *)

$placeholderNameChar = "_" | WordCharacter;

stripQuotedNames[code_String, names_List] :=
    cgTimed[$ProfileCgStripNames,
        If[AllTrue[names, StringMatchQ[#, $placeholderNameChar ..]&],
            With[{nameLookup = Association[Thread[names -> True]]},
                StringReplace[code,
                    "\"" ~~ n : $placeholderNameChar .. ~~ "\"" :>
                        If[TrueQ[nameLookup[n]], n, "\"" <> n <> "\""]]
            ]
            ,
            StringReplace[code, Map["\"" <> # <> "\"" -> #&, names]]
        ]
    ];

getAllVarNames[optimized_] :=
    If[TrueQ[optimized["UseSubKernels"]],
        Join[Map[#[[1]]&, optimized["SharedDefinitions"]], Flatten @ Map[Map[#[[1]]&, #["Definitions"]]&, optimized["SubKernels"]]]
        ,
        Map[#[[1]]&, optimized["Definitions"]]
    ];
