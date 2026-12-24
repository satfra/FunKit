(**********************************************************************************
    Notation.m -- FTerm/FEx data type definitions and notation system

    Public API:
      FTermQ                     -- Predicate: True if expression is an FTerm
      AssertFTerm                -- Aborts if expression is not an FTerm
      FExQ                       -- Predicate: True if expression is an FEx
      AssertFEx                  -- Aborts if expression is not an FEx
      FDOpQ                      -- Predicate: True if expression is a valid FDOp
      AssertFDOp                 -- Aborts if expression is not a valid FDOp
      FExNumericMerge            -- Sums numeric FTerms in an FEx
      FExMerge                   -- Flattens nested FEx heads
      SplitPrefactor             -- Splits FTerm into prefactor and body
      JoinPrefactor              -- Puts a prefactor back in front of a body
      functionBeforeFDOpQ        -- Tests if a function of a nested FTerm is in front of an FDOp
      SeparateFExAnnotations     -- Splits annotations from FEx terms
      DropFExAnnotations         -- Returns FEx without annotations
      MergeFExAnnotations        -- Recombines FEx terms with annotations
      FSetNotationA              -- Installs {fields},{indices} notation (default)
      FSetNotationB              -- Installs field[index] notation

    Internal:
      couldBeField               -- Tests if expression looks like a field application
                                    (used by FTerm rewrite rules)
      isFreeTerm                 -- Tests if expression has no non-commuting objects
                                    (used by FTerm rewrite rules)
      makeObj                    -- Constructs indexed objects in current notation
                                    (used broadly across all modules)
      correlationFunctionQ       -- Tests if head is in $CorrelationFunctions
      orderedObjectQ             -- Tests if expression is an ordered object
      indexedObjectQ             -- Tests if head is in $indexedObjects
      objectQ                    -- Tests if head is in $allObjects
                                    (used broadly across all modules)
      getFields / getField       -- Extracts field(s) from an indexed object
                                    (used broadly across all modules)
      getIndices / getIndex      -- Extracts index/indices from an indexed object
                                    (used broadly across all modules)
      setField                   -- Replaces a field at a position in an object
                                    (used by Truncation, Simplify)
      getIdxSign                 -- Gets the sign of an index position
                                    (used by Metric)
      PrototypeObjectPattern     -- Returns a pattern matching any object of given head
                                    (used by FunctionalD)

    Formatting:
      FTerm, FEx                 -- Rewrite rules for algebraic simplification
      NonCommutativeMultiply     -- Rules for ** on FTerm/FEx
**********************************************************************************)

type::error = "The expression `1` is neither an FEx nor an FTerm.";

(**********************************************************************************
    RULES: FTerm
**********************************************************************************)

Unprotect[FTerm, NonCommutativeMultiply];

FTerm::TimesError = "An FTerm cannot be multiplied using Times[__]. To multiply FTerms, use term1**term2, also with scalars, a**term. Error in expression
`1`";

(*Multiplication of FTerms. *)

FTerm /: NonCommutativeMultiply[FTerm[], FTerm[]] :=
    FTerm[]

FTerm /: NonCommutativeMultiply[FTerm[a__], FTerm[b__]] :=
    FTerm[a, b]

FTerm /: NonCommutativeMultiply[FTerm[], FTerm[b__]] :=
    FTerm[b]

FTerm /: NonCommutativeMultiply[FTerm[b__], FTerm[]] :=
    FTerm[b]

FTerm /: NonCommutativeMultiply[a_, FTerm[b__]] /; NumericQ[a] :=
    FTerm[a, b]

NonCommutativeMultiply /: FTerm[pre___, NonCommutativeMultiply[in___], post___] :=
    FTerm[pre, in, post]

FTerm[1, post___] :=
    FTerm[post]

couldBeField = MatchQ[#, _Symbol[_Symbol]] || MatchQ[#, _Symbol[-_Symbol]] || MatchQ[#, _Symbol[{_, _List}]] || MatchQ[#, _Symbol[{_, _List}]]&;

isFreeTerm = Not @ (ContainsAny[GetAllSymbols[#], $nonCommutingObjects] || Or @@ Map[couldBeField, #, Infinity])&;

(* Pull a numeric factor out of an inner Times into the coefficient. Bind the whole
   product as t_Times and split via First/Rest: a canonical Times sorts its (single,
   auto-combined) numeric factor first, so NumericQ[First[t]] is an O(1) test. Matching
   Times[a_, other2_] here would instead enumerate all 2^N Orderless+Flat partitions of
   the product before the /; condition could reject them -> exponential blowup. *)
FTerm[first_, pre___, t_Times, post___] /; NumericQ[first] && NumericQ[First[t]] :=
    FTerm[first * First[t], pre, Rest[t], post]

FTerm[first_, pre___, t_Times, post___] /; Not @ NumericQ[first] && NumericQ[First[t]] :=
    FTerm[First[t], first, pre, Rest[t], post]

FTerm[first_, pre___, a_, post___] /; NumericQ[first] && NumericQ[a] :=
    FTerm[first * a, pre, post]

FTerm[first_, pre___, a_, post___] /; Not[NumericQ[first]] && NumericQ[a] :=
    FTerm[a, first, pre, post]

(*Some reduction for FTerm[]*)

FTerm /: FTerm[] * FTerm[a_] :=
    FTerm[a]

FTerm /: Plus[FTerm[], FTerm[b_]] /; NumericQ[b] :=
    FTerm[1 + b];

FTerm /: Power[FTerm[], n_] :=
    FTerm[];

FTerm /: Log[FTerm[]] :=
    FTerm[0];

FTerm[{}] :=
    FTerm[0];

FTerm /: Times[a_, FTerm[]] :=
    FTerm[a];

FTerm /: Power[FTerm[a_], b_] /; NumericQ[a] && NumericQ[b] :=
    FTerm[Power[a, b]];

FTerm /: Plus[FTerm[a_], FTerm[b_]] /; NumericQ[a] && NumericQ[b] :=
    FTerm[a + b];

FTerm /: Times[FTerm[a_], FTerm[b_]] /; NumericQ[a] && NumericQ[b] :=
    FTerm[a * b];

FTerm /: Times[a_, FTerm[b__]] /; NumericQ[a] :=
    FTerm[a, b];

(*Pre-reduction of zero FTerms*)

FTerm[___, 0, ___] :=
    FTerm[0]

FTerm[pre___, FTerm[], post___] :=
    FTerm[pre, post]

(*Reduction of immediately nested FTerms*)

FTerm[pre___, FTerm[in__], post___] :=
    FTerm[pre, in, post]

Protect[FTerm, NonCommutativeMultiply];

(**********************************************************************************
    RULES: FEx
**********************************************************************************)

Unprotect[FEx];

FEx::TimesError = "A FEx cannot be multiplied using Times[__]. To multiply FExs, use eq1**eq2, also with scalars, a**eq. Error in expression
`1`";

(*Removal of zero FTerms*)

FExNumericMerge[expr_] :=
    Module[{ret = expr, numeric = 0},
        ret =
            Map[
                    If[# === FTerm[],
                        numeric = numeric + 1;
                        {}
                        ,
                        If[Length[#] === 1 && NumericQ[#[[1]]],
                            numeric = numeric + #[[1]];
                            {}
                            ,
                            #
                        ]
                    ]&
                    ,
                    ret
                ] // Flatten;
        If[ret === {},
            Return[{FTerm[numeric] /. FTerm[0] -> {} // Flatten}]
            ,
            Return[{FTerm[numeric], ret} /. FTerm[0] -> {} // Flatten]
        ];
    ];

FEx[pre__, FTerm[], post___] :=
    FEx @@ FExNumericMerge[{pre, FTerm[], post}];

FEx[pre__, FTerm[a_], post___] /; NumericQ[a] :=
    FEx @@ FExNumericMerge[{pre, FTerm[a], post}];

FEx[FTerm[0], post___] :=
    FEx[post];

(*Sums of FTerms*)

FEx[preEq___, Plus[FTerm[a__], FTerm[b__], c___], postEq___] :=
    FEx[preEq, FTerm[a], Plus[FTerm[b], c], postEq]

FEx /: Plus[FEx[a___], FTerm[b__]] :=
    FEx[a, FTerm[b]]

(*Sums of FExs*)

FEx /: Plus[preEq___, FEx[terms1___], midEq___, FEx[terms2___], postEq___] :=
    Plus[preEq, midEq, postEq, FEx[terms1, terms2]]

(*Multiplication of FExs*)

FEx /: Times[pre___, FEx[a__], post___] :=
    (
        Message[FEx::TimesError, {pre, FEx[a], post}];
        Abort[]
    );

FEx[preFEx__, Times[pre___, FTerm[a__], post___], postFEx__] :=
    (
        Message[FTerm::TimesError, {pre, FTerm[a], post}];
        Abort[]
    );

FEx /: NonCommutativeMultiply[FTerm[b__], FEx[c__FTerm, d___Rule]] :=
    FEx[Map[FTerm[b] ** #&, FEx[c]], d];

FEx /: NonCommutativeMultiply[FEx[c__, d___Rule], FTerm[b__]] :=
    FEx[Map[# ** FTerm[b]&, FEx[c]], d];

FEx /: NonCommutativeMultiply[FEx[a__, r1___Rule], FEx[b__, r2___Rule]] :=
    FEx[##, r1, r2]& @@ (Flatten @ Table[FEx[{a}[[i]] ** {b}[[j]]], {i, 1, Length[{a}]}, {j, 1, Length[{b}]}]);

(*Removing zeros and ones*)

FEx /: NonCommutativeMultiply[FTerm[b___], FEx[]] :=
    FEx[]

FEx /: NonCommutativeMultiply[FTerm[], FEx[b___]] :=
    FEx[b]

FEx /: NonCommutativeMultiply[FEx[b___], FTerm[]] :=
    FEx[b]

FEx /: NonCommutativeMultiply[FTerm[0], FEx[b___]] :=
    FEx[]

FEx /: NonCommutativeMultiply[FEx[b___], FTerm[0]] :=
    FEx[]

FEx[pre___, 0, post___] :=
    FEx[pre, post]

FEx /: FTerm[FEx[a__]] :=
    FEx[a];

FEx /: FTerm[FEx[a__], FEx[b__]] :=
    FEx @@ (Flatten @ Table[FEx[{a}[[i]] ** {b}[[j]]], {i, 1, Length[{a}]}, {j, 1, Length[{b}]}])

(*Fixing missing FTerms*)

FEx[pre___, a_, post___] /; (Head[a] =!= FTerm && Head[a] =!= FEx && Head[a] =!= Rule && FreeQ[{a}, Pattern, Infinity]) :=
    (FEx[pre, FTerm[a], post]);

(*Reduction of immediately nested FExs*)

FExMerge[a_List] :=
    Module[{prev, ret = a},
        prev = {};
        While[
            ret =!= prev
            ,
            prev = ret;
            ret =
                Map[
                        If[Head[#] === FEx,
                            List @@ #
                            ,
                            #
                        ]&
                        ,
                        ret
                    ] // Flatten;
        ];
        Return[ret];
    ];

FEx[pre___, FEx[in__], post___] :=
    FEx @@ (FExMerge[{pre, in, post}]);

FEx[pre___, FEx[], post___] :=
    FEx @@ (FExMerge[{pre, post}]);

FEx /: FTerm[FEx[a__]] :=
    FEx[a]

FEx /: FTerm[pre___, FEx[a__], post___] :=
    NonCommutativeMultiply[FTerm[pre], FEx[a], FTerm[post]]

(*Expand nested FEx in sub-terms*)

FEx[pre___, FTerm[prein___, FEx[in___], postin___], post___] :=
    FEx[pre, NonCommutativeMultiply[FTerm[prein], FEx[in], FTerm[postin]], post]

(*Annotations are always moved to the back (e.g. "Symmetries"->{...})*)

FEx[pre___, annotation_Rule, post_, end___] /; Head[post] =!= Rule :=
    FEx[pre, post, annotation, end];

FEx[annotations__Rule] :=
    FEx[];

FEx[FTerm[f___], annotations__Rule] /; AllTrue[$allObjects, FreeQ[{f}, #, Infinity]&] :=
    FEx[FTerm[f]];

FEx[pre___, s1_Rule, s2_Rule] /; s1[[1]] === "Symmetries" && s2[[1]] === "Symmetries" :=
    FEx[pre, "Symmetries" -> FMergeSymmetries[s1[[2]], s2[[2]]]];

Protect[FEx, FTerm];

(**********************************************************************************
    Splitting into prefactor and indexed objects. Functions of nested FTerms, such as Log[FTerm[...]],
    are scalars with their own summed indices, and belong to the prefactor.
**********************************************************************************)

SplitPrefactor[setup_, expr_FTerm] :=
    splitPrefactor[expr, GetAllFields[setup] \[Union] {AnyField}];

SplitPrefactor[expr_FTerm] :=
    splitPrefactor[expr, {AnyField}];

splitPrefactor[expr_, fields_] :=
    Module[{factors = List @@ expr, objPattern, prefactors, bodies},
        objPattern = Alternatives @@ Join[Map[Blank, $indexedObjects \[Union] {FDOp}], Map[Blank, fields], Map[Superscript[#, _]&, fields]];
        prefactors = factors /. Dispatch[{nested_FTerm :> nested, objPattern -> 1}];
        bodies =
            MapThread[
                If[#1 === #2,
                    1
                    ,
                    #1 / #2
                ]&
                ,
                {factors, prefactors}
            ];
        Return[{Times @@ prefactors, FTerm @@ bodies}];
    ];

(*Functions of nested FTerms can depend on the fields, so they must stay on the same side of an FDOp.*)

lastFDOpPosition[factors_List] :=
    Max[0, Position[factors, _FDOp, {1}]];

functionBeforeFDOpQ[term_FTerm] :=
    !FreeQ[Take[List @@ term, lastFDOpPosition[List @@ term]], _FTerm];

(*Inverse of SplitPrefactor for terms without functions in front of an FDOp*)

JoinPrefactor[prefactors_List, factors_List] :=
    Module[{front, back},
        {front, back} =
            TakeDrop[
                factors
                ,
                If[FreeQ[prefactors, _FTerm],
                    0
                    ,
                    lastFDOpPosition[factors]
                ]
            ];
        Join[front, prefactors, back]
    ];

(**********************************************************************************
    Annotations
**********************************************************************************)

SeparateFExAnnotations[infex_FEx] :=
    Module[
        {annotations = {}, mainTerms = {}, lastIdx, fex = List @@ infex}
        ,
        (*Just go from the back:*)
        lastIdx = Length[fex];
        While[lastIdx >= 1 && Head[fex[[lastIdx]]] === Rule, lastIdx--;];
        mainTerms = fex[[1 ;; lastIdx]];
        annotations = fex[[lastIdx + 1 ;; ]];
        Return[{mainTerms, Association @@ annotations}];
    ];

DropFExAnnotations[fex_FEx] :=
    SeparateFExAnnotations[fex][[1]];

MergeFExAnnotations[mainTerms_FEx, annotations_Association] :=
    FEx[##]& @@ Join[List @@ mainTerms, Normal @ annotations];

(**********************************************************************************
    Checks and assertions
**********************************************************************************)

FTermQ[expr_] :=
    Head[expr] === FTerm;

FTerm::notFTerm = "The term `1` is not an FTerm.";

AssertFTerm[expr_] :=
    If[Not @ FTermQ[expr],
        Message[FTerm::notFTerm, expr];
        Abort[]
    ];

FExQ[expr_] :=
    Head[expr] === FEx;

FEx::notFEx = "The term `1` is not an FEx.";

AssertFEx[expr_] :=
    If[Not @ FExQ[expr],
        Message[FEx::notFEx, expr];
        Abort[]
    ];

(**********************************************************************************
    FMinus
**********************************************************************************)

Derivative[__][FMinus][__] :=
    0;

Derivative[__][\[Gamma]][__] :=
    0;

Derivative[__][SymmetryFactor][__] :=
    0;

(*In NotationB, fields appear as heads inside object arguments (e.g. S[A[-i1], ...]).
  D sees these as non-constant dependencies and applies the chain rule, producing spurious
  Derivative terms. These objects are opaque — their differentiation is handled by the
  product rule acting on bare fields, not by the chain rule.*)

Derivative[__][S][__] :=
    0;

Derivative[__][R][__] :=
    0;

Derivative[__][Rdot][__] :=
    0;

(* FMinus rules are installed by FSetNotationA[]/FSetNotationB[] below *)

(**********************************************************************************
    FDOp
**********************************************************************************)

Unprotect[FDOp];

FDOp::invalid = "`1` is not a valid FDOp.";

FDOp::invalidArguments = "`1` is not a valid FDOp. FDOp takes a single field with an index as argument.";

FDOp::arithmetic = "An FDOp cannot be included as anything but a factor in an FTerm. Error in 
  `1`";

FDOp /: Times[a___, FDOp[b___], c___] :=
    (
        Message[FDOp::arithmetic, StringTake[ToString @ (Hold @ Times[a, FDOp[b], c]), {6, -2}]];
        Abort[]
    )

FDOp /: Plus[a___, FDOp[b___], c___] :=
    (
        Message[FDOp::arithmetic, StringTake[ToString @ (Hold @ Plus[a, FDOp[b], c]), {6, -2}]];
        Abort[]
    )

FDOp[a_, b__] :=
    (
        Message[FDOp::invalidArguments, StringTake[ToString @ (Hold @ FDOp[a, b]), {6, -2}]];
        Abort[]
    )

FDOpQ[setup_, expr_] :=
    (Head[expr] === FDOp) && MatchQ[expr, (_[_, {__}] | _[_])] && (FieldQ[setup, #] || orderedObjectQ[#])& @@ expr;

AssertFDOp[setup_, expr_] :=
    If[Not @ FDOpQ[setup, expr],
        Message[FDOp::invalid, expr];
        Abort[]
    ];

Protect[FDOp];

(**********************************************************************************
    Utility definitions
**********************************************************************************)

FSetNotationA[] :=
    Block[{$Context = "FunKit`Private`", $ContextPath = Prepend[$ContextPath, "FunKit`Private`"]},
        getFields[obj_] := obj[[1]];
        getField[obj_, pos_] := obj[[1, pos]];
        getIndices[obj_] := obj[[2]];
        getIndex[obj_, pos_] := obj[[2, pos]];
        getIdxSign[obj_, pos_] := -2 * Boole[isNeg[getIndex[obj, pos]]] + 1;
        makeObj[kind_Symbol, fieldList_List, indexList_List] := kind[fieldList, indexList];
        setField[obj_, pos_Integer, field_] := ReplacePart[obj, {1, pos} -> field];
        correlationFunctionQ[expr_] := MemberQ[$CorrelationFunctions, Head[expr]];
        orderedObjectQ[expr_] := MatchQ[expr, _Symbol[_List, _List]] && MemberQ[$OrderedObjects, Head[expr]];
        indexedObjectQ[expr_] := MemberQ[$indexedObjects, Head[expr]];
        objectQ[expr_] := MemberQ[$allObjects, Head[expr]];
        PrototypeObjectPattern[head_Symbol] := head @@ ConstantArray[Blank[], Length[makeObj[head, {}, {}]]];
        (*FMinus rules: two-list notation*)
        Unprotect[FMinus];
        DownValues[FMinus] = {};
        UpValues[FMinus] = {};
        FMinus[{a_, b_}, {Times[-1, ia_], ib_}] := FMinus[{a, b}, {ia, ib}];
        FMinus[{a_, b_}, {ia_, Times[-1, ib_]}] := FMinus[{a, b}, {ia, ib}];
        FMinus /: Power[FMinus[{a_, b_}, {ia_, ib_}], n_Integer] /; EvenQ[n] := 1;
        FMinus /: Power[FMinus[{a_, b_}, {ia_, ib_}], n_Integer] /; OddQ[n] := FMinus[{a, b}, {ia, ib}];
        Protect[FMinus];
        (*List notation conversion for CTrunc: NotationA objects to/from {field, index} pairs*)
        toListNotation[obj_] /; objectQ[obj] && Length[obj] === 2 && ListQ[obj[[1]]] := Head[obj] @@ Transpose[{obj[[1]], obj[[2]]}];
        toListNotation[x_] := x;
        fromListNotation[obj_] /; objectQ[obj] && MatchQ[obj[[1]], {_, _}] := Head[obj][(List @@ obj)[[All, 1]], (List @@ obj)[[All, 2]]];
        fromListNotation[x_] := x;
        (*Clear notation-dependent memoized dispatches, keeping the base definition (which uses Pattern)*)
        DownValues[replFieldsDispatch] = Select[DownValues[replFieldsDispatch], !FreeQ[#, Pattern]&];
        DownValues[replFields] = Select[DownValues[replFields], !FreeQ[#, Pattern]&];
        DownValues[unreplFieldsDispatch] = Select[DownValues[unreplFieldsDispatch], !FreeQ[#, Pattern]&];
        DownValues[unreplFields] = Select[DownValues[unreplFields], !FreeQ[#, Pattern]&];
        DownValues[truncationList] = Select[DownValues[truncationList], !FreeQ[#, Pattern]&];
    ];

FSetNotationB[] :=
    Block[{$Context = "FunKit`Private`", $ContextPath = Prepend[$ContextPath, "FunKit`Private`"]},
        getFields[obj_] := Head /@ (List @@ obj);
        getField[obj_, pos_] := Head[obj[[pos]]];
        getIndices[obj_] := First /@ (List @@ obj);
        getIndex[obj_, pos_] := First[obj[[pos]]];
        getIdxSign[obj_, pos_] := -2 * Boole[isNeg[getIndex[obj, pos]]] + 1;
        makeObj[kind_Symbol, fieldList_List, indexList_List] := kind @@ MapThread[#1[#2]&, {fieldList, indexList}];
        With[{getIndex$ = getIndex},
            setField[obj_, pos_Integer, field_] := ReplacePart[obj, pos -> field[getIndex$[obj, pos]]];
        ];
        correlationFunctionQ[expr_] := MemberQ[$CorrelationFunctions, Head[expr]];
        orderedObjectQ[expr_] := MemberQ[$OrderedObjects, Head[expr]] && Length[expr] > 0 && AllTrue[List @@ expr, MatchQ[#, _[_]]&];
        indexedObjectQ[expr_] := MemberQ[$indexedObjects, Head[expr]];
        objectQ[expr_] := MemberQ[$allObjects, Head[expr]];
        PrototypeObjectPattern[head_Symbol] := head[__];
        (*FMinus rules: field[index] notation*)
        Unprotect[FMinus];
        DownValues[FMinus] = {};
        UpValues[FMinus] = {};
        FMinus[a_[Times[-1, ia_]], b_[ib_]] := FMinus[a[ia], b[ib]];
        FMinus[a_[ia_], b_[Times[-1, ib_]]] := FMinus[a[ia], b[ib]];
        FMinus /: Power[FMinus[a_[ia_], b_[ib_]], n_Integer] /; EvenQ[n] := 1;
        FMinus /: Power[FMinus[a_[ia_], b_[ib_]], n_Integer] /; OddQ[n] := FMinus[a[ia], b[ib]];
(*In NotationB, fields appear as heads inside FMinus arguments (e.g. FMinus[Phi[i1], ...]).
  D sees these as non-constant dependencies and applies the chain rule, producing spurious
  Derivative[1,0][FMinus][...] terms. FMinus is a sign factor and must not be differentiated.*)
        Protect[FMinus];
        (*List notation conversion for CTrunc: NotationB objects to/from {field, index} pairs*)
        toListNotation[obj_] /; objectQ[obj] && Length[obj] >= 1 && MatchQ[obj[[1]], _[_]] := Head[obj] @@ Map[{Head[#], First[#]}&, List @@ obj];
        toListNotation[x_] := x;
        fromListNotation[obj_] /; objectQ[obj] && MatchQ[obj[[1]], {_, _}] := Head[obj] @@ Map[#[[1]][#[[2]]]&, List @@ obj];
        fromListNotation[x_] := x;
        (*Clear notation-dependent memoized dispatches, keeping the base definition (which uses Pattern)*)
        DownValues[replFieldsDispatch] = Select[DownValues[replFieldsDispatch], !FreeQ[#, Pattern]&];
        DownValues[replFields] = Select[DownValues[replFields], !FreeQ[#, Pattern]&];
        DownValues[unreplFieldsDispatch] = Select[DownValues[unreplFieldsDispatch], !FreeQ[#, Pattern]&];
        DownValues[unreplFields] = Select[DownValues[unreplFields], !FreeQ[#, Pattern]&];
        DownValues[truncationList] = Select[DownValues[truncationList], !FreeQ[#, Pattern]&];
    ];

FSetNotationA[];
