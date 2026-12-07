(**********************************************************************************
    Tools.m -- Miscellaneous tools for TRACY

    Public API:
      NormalizeIndices            -- Canonicalizes closed indices in traced expressions
      ImportAndSimplifyFORM      -- Imports FORM output and simplifies to Mathematica

    Internal:
      SafeReplaceTrace           -- Replaces dressings and context-qualified symbols with
                                    unique symbols for FORM
                                    (used by Tracing)
      customExclusions           -- Extended symbol exclusion filter
                                    (used by GetAllCustomSymbols)
      removeFORMTracerRule       -- Rules to strip FormTracer-internal symbols
                                    (used by GetAllCustomSymbols)
      formTracerSymbols          -- Tensor heads and group constants FormTracer translates
                                    (used by SafeReplaceTrace)
      GetAllCustomSymbols        -- Extracts user-defined symbols excluding FormTracer
                                    (used by Tracing)
      GetAllMomenta              -- Extracts all momenta from an expression
                                    (used by Tracing)
      balancedBracesQ            -- Checks balanced parentheses in a string
                                    (used by fortranToMathematica)
      balancedBracketsQ          -- Checks balanced square brackets in a string
                                    (used by ImportAndSimplifyFORM)
      hasFortranOperator         -- Tests if a string contains Fortran operators
                                    (used by fortranToMathematica)
      fortranToMathematica       -- Converts Fortran-style FORM output to Mathematica
                                    (used by ImportAndSimplifyFORM)
      makeHashFile               -- Generates a cache file path from expression hash
                                    (used by Tracing)

    Variables:
      $DefaultTimeConstraint     -- Default time limit for Simplify calls
**********************************************************************************)

SafeReplaceTrace[expr_] :=
    Module[{allDressings, qualifiedSymbols, rule, reverse},
        allDressings = Cases[expr, dressing[__] | _Real, Infinity] // DeleteDuplicates;
        (* Symbols that print with their context (off $ContextPath, or shadowed) would reach
           FORM as Ctx`name, which FORM cannot read; they are traced under plain names.
           Symbols FormTracer translates itself keep theirs. *)
        qualifiedSymbols = Select[DeleteDuplicates @ Cases[expr, _Symbol, {-1}, Heads -> True], StringContainsQ[ToString[#, InputForm], "`"] && Context[#] =!= "System`" && !StringStartsQ[Context[#], "FormTracer`"]&];
        If[qualifiedSymbols =!= {},
            qualifiedSymbols = Complement[qualifiedSymbols, formTracerSymbols[]]
        ];
        rule = Join[Map[# -> Unique["dressing"]&, allDressings], Map[# -> Unique["contextSymbol"]&, qualifiedSymbols]];
        reverse = Map[Values[#] -> Keys[#]&, rule];
        FormTracer`DefineFormAutoDeclareFunctions @@ (FormTracer`Private`formCFunctionAutoDeclareList \[Union] {SymbolName @ dressing});
        Return[{rule, reverse}];
    ];

Protect @ $dummy;

formTracerSymbols[] :=
    Join[Head /@ Values[FormTracer`Private`lorentzTensorReplacementRulesOutput // Normal], Head /@ Values[FormTracer`Private`groupTensorReplacementRulesOutput // Normal], FormTracer`Private`combinedTensorNames, Global`GetFormTracerGroupConstants[]];

removeFORMTracerRule :=
    Map[Head[#][__] :> $dummy[RandomInteger[10^12]]&, Values[FormTracer`Private`lorentzTensorReplacementRulesOutput // Normal]] \[Union] Map[Head[#][__] :> $dummy[RandomInteger[10^12]]&, Values[FormTracer`Private`groupTensorReplacementRulesOutput // Normal]] \[Union] Map[#[__] :> $dummy[RandomInteger[10^12]]&, FormTracer`Private`combinedTensorNames] \[Union] Map[# :> $dummy[RandomInteger[10^12]]&, Global`GetFormTracerGroupConstants[]];

GetAllCustomSymbols[expr_] :=
    Module[{obj},
        obj = DeleteDuplicates @ Cases[expr /. removeFORMTracerRule, (a_Symbol /; customExclusions[a]) | (a_Symbol[__] /; customExclusions[a]), Infinity];
        obj = DeleteDuplicates @ ((# /. a_[__] :> a)& /@ obj);
        Return[obj];
    ];

GetAllMomenta[expr_] :=
    Module[{obj},
        obj = DeleteDuplicates @ Cases[expr, sp[__] | sps[__] | vec[__] | vecs[__], Infinity];
        obj = obj /. {sp[a_, b_] :> {a, b}, sps[a_, b_] :> {a, b}, vecs[a_, _] :> {a}, vec[a_, _] :> {a}} // Flatten;
        obj // DeleteDuplicates
    ];

(* ::Input::Initialization:: *)

balancedBracketsQ[str_String] :=
    Module[{cases, idx},
        If[Not @ (StringCount[str, "["] === StringCount[str, "]"]),
            Return[False]
        ];
        cases = StringCases[str, "[" | "]"];
        For[idx = 1, idx <= Length[cases], idx++,
            If[(Count[cases[[ ;; idx]], "["] < Count[cases[[ ;; idx]], "]"]),
                Return[False]
            ];
        ];
        Return[True];
    ];

hasFortranOperator[a_] :=
    StringContainsQ[a, "*"] || StringContainsQ[a, "/"] || StringContainsQ[a, "+"] || StringContainsQ[a, "-"] || StringContainsQ[a, "**"] || StringContainsQ[a, "^"] || StringContainsQ[a, "="] || StringContainsQ[a, "("] || StringContainsQ[a, ")"] || StringContainsQ[a, " "];

fortranToMathematica[expr_String] :=
    Module[{start, res, pres},
        start = StringPosition[expr, "\n"];
        start =
            If[Length[start] <= 1,
                1
                ,
                start[[2, 1]]
            ];
        res = StringTake[expr, {start, -1}];
        While[
            pres =!= res
            ,
            pres = res;
            res = StringReplace[res, {Shortest[(a_ /; Not @ hasFortranOperator[a]) ~~ "(" ~~ (arg1__ /; balancedBracesQ[arg1]) ~~ ")"] :> a ~~ "[" ~~ arg1 ~~ "]", Shortest["pow(" ~~ (arg1__ /; balancedBracesQ[arg1]) ~~ ")"] :> "Power[" ~~ arg1 ~~ "]", Shortest["sqrt(" ~~ (arg1__ /; balancedBracesQ[arg1]) ~~ ")"] :> "Sqrt[" ~~ arg1 ~~ "]", Shortest["FTxsp(" ~~ (arg1__ /; balancedBracesQ[arg1]) ~~ ")"] :> "sp[" ~~ arg1 ~~ "]", Shortest["FTxsps(" ~~ (arg1__ /; balancedBracesQ[arg1]) ~~ ")"] :> "sps[" ~~ arg1 ~~ "]", Shortest["FTxvec(" ~~ (arg1__ /; balancedBracesQ[arg1]) ~~ ")"] :> "vec[" ~~ arg1 ~~ "]", Shortest["FTxvecs(" ~~ (arg1__ /; balancedBracesQ[arg1]) ~~ ")"] :> "vecs[" ~~ arg1 ~~ "]", Shortest["FTxvecs(" ~~ (arg1__ /; balancedBracesQ[arg1]) ~~ ")"] :> "vecs[" ~~ arg1 ~~ "]", Shortest["w(" ~~ (arg1__ /; balancedBracesQ[arg1]) ~~ ")"] :> "$w$[" ~~ arg1 ~~ "]", "[E]" -> "E", "**" -> "^", " " -> "", "&\n&" -> " ", "i_" -> "Complex[0,1]", "expr=" ~~ a__ :> a}];
            res = StringReplace[res, Map[ToString[#[[2]]] -> ToString[#[[1]]]&, FormTracer`GetExtraVarsSynonyms[]]];
        ];
        StringReplace[res, ";" -> "\n"]
    ];

$DefaultTimeConstraint = 0.1;

ImportAndSimplifyFORM::emptyOutput = "FORM produced empty output from file `1`.";

ImportAndSimplifyFORM::noVariable = "Could not extract variable from line: `1`.";

ImportAndSimplifyFORM[file_, transf_ : (#&)] :=
    Module[{fortran, math, splitmath, getAffectedVar, tempExpr, evalExpr, strExpr, expr, i, monitor, mSimplify = (Simplify[Rationalize[#], Trig -> False, TimeConstraint -> $DefaultTimeConstraint]&)},
        fortran = Import[file, "Text"];
        FunKitDebug[6, "FORM exported code: \n", fortran];
        math = fortranToMathematica[fortran];
        splitmath = StringSplit[math, "\n"];
        If[Length[splitmath] === 0,
            Message[ImportAndSimplifyFORM::emptyOutput, file];
            Abort[]
        ];
        getAffectedVar[line_String] :=
            Module[{pos, str},
                pos = StringPosition[line, Shortest["w[" ~~ (arg1__ /; balancedBracketsQ[arg1]) ~~ "]"]];
                If[Length[pos] === 0,
                    Message[ImportAndSimplifyFORM::noVariable, line];
                    Abort[]
                ];
                str = StringTake[line, pos][[1]];
                Return[str];
            ];
        tempExpr = Select[splitmath, (StringLength[#] > 0 && StringTake[#, {1}] === "w")&];
        evalExpr = splitmath[[-1]];
        If[$FrontEnd === Null || $VersionNumber < 12.0,
            Do[
                strExpr = getAffectedVar[tempExpr[[i]]];
                expr = strExpr ~~ "=" ~~ ToString[mSimplify] ~~ "[" ~~ ToString[transf] ~~ "[" ~~ strExpr ~~ "]]";
                ToExpression[tempExpr[[i]]];
                ToExpression[expr];
                ,
                {i, 1, Length[tempExpr]}
            ];
            ,
            ResourceFunction["MonitorProgress"][
                Do[
                    strExpr = getAffectedVar[tempExpr[[i]]];
                    expr = strExpr ~~ "=" ~~ ToString[mSimplify] ~~ "[" ~~ ToString[transf] ~~ "[" ~~ strExpr ~~ "]]";
                    FunKitDebug[6, "Evaluating: ", tempExpr[[i]]];
                    ToExpression[tempExpr[[i]]];
                    FunKitDebug[6, "Evaluating: ", expr];
                    ToExpression[expr];
                    ,
                    {i, 1, Length[tempExpr]}
                ]
            ];
        ];
        FunKitDebug[6, "Converted Mathematica code: \n", evalExpr];
        Return[ToExpression[evalExpr]];
    ];

(**********************************************************************************
     Trying to normalize indices in expressions
**********************************************************************************)

NormalizeIndices[expr_FTerm] :=
    Module[{cindices, orderingFunction},
        cindices = FormTracer`GetClosedIndices[expr];
        orderingFunction[e1_, e2_] :=
            Module[{p1, p2, idx},
                p1 = FirstPosition[expr, e1];
                p2 = FirstPosition[expr, e2];
                For[idx = 1, idx <= Min[Length[p1], Length[p2]], idx++,
                    If[p1[[idx]] < p2[[idx]],
                        Return[True]
                    ];
                    If[p1[[idx]] > p2[[idx]],
                        Return[False]
                    ];
                ];
                Return[False];
            ];
        cindices = Sort[cindices, orderingFunction];
        expr /. Thread[cindices -> Table[Symbol["nIdx" <> ToString[idx]], {idx, 1, Length[cindices]}]]
    ];

NormalizeIndices[ex_List] :=
    Map[NormalizeIndices, ex];

NormalizeIndices[ex_FEx] :=
    Map[NormalizeIndices, ex];

NormalizeIndices[ex_] :=
    ex;

(* The hash is taken under a fresh subkernel's contexts, so that the index symbols
   NormalizeIndices creates, and with them the file name, do not depend on the caller's
   $Context and $ContextPath. *)
makeHashFile[expr_, subdir_:""] :=
    Block[{$Context = "Global`", $ContextPath = {"System`", "Global`"}},
        $TraceCacheDir <> subdir <> ToString @ If[$VersionNumber >= 13.0,
            Hash[NormalizeIndices @ expr, "SHA256"],
            Hash[ToString[NormalizeIndices @ expr, InputForm], "SHA256"]
        ] <> ".m"
    ]
