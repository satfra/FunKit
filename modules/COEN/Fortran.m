(**********************************************************************************
    Fortran.m -- Fortran code generation

    Public API:
      FortranCodeForm            -- Converts a Mathematica expression to Fortran syntax
      FortranCode                -- Generates optimized Fortran code from an expression
      MakeFortranFunction        -- Wraps expression/body in a Fortran function

    Internal:
      realArguments              -- Turns integer arguments of functions into real numbers
      wrapFortranLines           -- Breaks long statements into continuation lines
      fortranFixNames            -- Renames optimizer variables to valid Fortran identifiers
      Uses IndentCode from Julia.m (shared helper)
**********************************************************************************)

(* Mathematica function -> Fortran intrinsic. The tmp$$ heads are placeholders which do not evaluate. *)
$fortranIntrinsics = <|
    "Sqrt" -> "sqrt", "Log" -> "log", "Abs" -> "abs", "Max" -> "max", "Min" -> "min",
    "Sin" -> "sin", "Cos" -> "cos", "Tan" -> "tan",
    "ArcSin" -> "asin", "ArcCos" -> "acos", "ArcTan" -> "atan",
    "Sinh" -> "sinh", "Cosh" -> "cosh", "Tanh" -> "tanh",
    "ArcSinh" -> "asinh", "ArcCosh" -> "acosh", "ArcTanh" -> "atanh",
    "tmp$$exp" -> "exp", "tmp$$sqrt" -> "sqrt", "tmp$$atan2" -> "atan2",
    "tmp$$sin" -> "sin", "tmp$$cos" -> "cos", "tmp$$tan" -> "tan",
    "tmp$$sinh" -> "sinh", "tmp$$cosh" -> "cosh", "tmp$$tanh" -> "tanh"
|>;

$fortranNames = Join[$fortranIntrinsics, <|"tmp$$cmplx" -> "cmplx", "tmp$$double" -> "kind(1.0d0)", "Pi" -> "acos(-1.0d0)"|>];

(* The arguments of Fortran functions are not converted: an integer has to be passed as a real number. *)
realArguments[expr_, isFunction_] :=
    expr /. f_Symbol[args__] /; isFunction[SymbolName[f]] && MemberQ[{args}, _Integer] :> f @@ Replace[{args}, n_Integer :> N[n], {1}];

$fortranRules = {
    (* Expand fmaGroup to arithmetic since Fortran has no fma intrinsic *)
    fmaGroup[a_, b_, c_] :> a * b + c,
    E^x_ :> Global`tmp$$exp[x],
    E -> Global`tmp$$exp[1],
    Complex[re_, im_] :> Global`tmp$$cmplx[re, im, Global`tmp$$double],
    Power[n_Integer, Rational[1, 2]] :> Global`tmp$$sqrt[n],
    Power[n_Integer, Rational[-1, 2]] :> 1 / Global`tmp$$sqrt[n],
    (* Fortran integers have 32 bits *)
    n : (_Integer | _Rational) /; Max[Abs[{Numerator[n], Denominator[n]}]] >= 2^31 :> N[n],
    (*ArcTan[x, y] is x-part first, ATAN2(Y, X) is y-part first*)
    ArcTan[a_, b_] :> Global`tmp$$atan2[b, a],
    (* Functions without a Fortran intrinsic *)
    Cot[x_] :> 1 / Global`tmp$$tan[x],
    Sec[x_] :> 1 / Global`tmp$$cos[x],
    Csc[x_] :> 1 / Global`tmp$$sin[x],
    Coth[x_] :> 1 / Global`tmp$$tanh[x],
    Sech[x_] :> 1 / Global`tmp$$cosh[x],
    Csch[x_] :> 1 / Global`tmp$$sinh[x],
    ArcCot[x_] :> ArcTan[1 / x],
    ArcSec[x_] :> ArcCos[1 / x],
    ArcCsc[x_] :> ArcSin[1 / x],
    ArcCoth[x_] :> ArcTanh[1 / x],
    ArcSech[x_] :> ArcCosh[1 / x],
    ArcCsch[x_] :> ArcSinh[1 / x]
};

FortranCodeForm[expr_] :=
    Module[{processedExpr, Fstr},
        processedExpr = realArguments[expr //. $fortranRules, KeyExistsQ[$fortranIntrinsics, #]&];
        Fstr = ToString[System`FortranForm[processedExpr]];
        StringReplace[Fstr, {
            (* Real constants in double precision; digits belonging to a name are left alone. *)
            RegularExpression["(?<![\\w.$])(\\d+\\.\\d*)e([+-]?\\d+)"] -> "$1d$2",
            RegularExpression["(?<![\\w.$])(\\d+\\.\\d*)(?![\\w.])"] -> "$1d0",
            RegularExpression["[A-Za-z_$][\\w$]*"] :> Lookup[$fortranNames, "$0", "$0"]
        }]
    ];

(* Statements have at most 132 characters per line up to Fortran 2018. *)
$fortranLineLength = 100;

(* Breaks long lines, preferably at a space, otherwise after a comma or an operator. *)
wrapFortranLines[code_String] :=
    StringRiffle[wrapFortranLine /@ StringSplit[code, "\n", All], "\n"];

wrapFortranLine[line_String] :=
    Module[{rest = line, pieces = {}, lastBreak, cut},
        lastBreak[pattern_] := Max[0, Select[StringPosition[StringTake[rest, $fortranLineLength], pattern][[All, 2]], # < $fortranLineLength&]];
        While[StringLength[rest] > $fortranLineLength,
            cut = lastBreak[" "];
            If[cut < $fortranLineLength / 2, cut = lastBreak[RegularExpression["[ ,/]|\\*(?!\\*)"]]];
            If[cut === 0, Break[]];
            AppendTo[pieces, StringTake[rest, cut]];
            rest = StringDrop[rest, cut];
        ];
        StringRiffle[Append[pieces, rest], "&\n    "]
    ];

(* Fortran identifiers must start with a letter. The optimizer produces names
   like _interp1, _cse1, _tran1, _result1, _den1 which are invalid. The sub-kernel
   accumulator _acc and the ReturnTransform placeholder postAcc<n> are also
   coerced. This function renames them by stripping any leading underscore and
   adding an "fk" prefix. *)
fortranFixNames[code_String] :=
    StringReplace[code, {
        "_" ~~ prefix:("interp"|"cse"|"tran"|"result"|"den") ~~ num:DigitCharacter.. :> "fk" <> prefix <> num,
        WordBoundary ~~ "_acc" ~~ WordBoundary :> "fkacc"
    }];

(* Generate double precision declarations for all optimizer variables in the code *)
fortranVarDeclarations[code_String] :=
    Module[{numbered, accVar, vars},
        numbered = Union @ StringCases[code, "fk" ~~ ("interp"|"cse"|"tran"|"result"|"den") ~~ DigitCharacter..];
        accVar = If[StringContainsQ[code, WordBoundary ~~ "fkacc" ~~ WordBoundary], {"fkacc"}, {}];
        vars = Join[numbered, accVar];
        If[Length[vars] === 0, "",
            "double precision :: " <> StringRiffle[vars, ", "] <> "\n"
        ]
    ];

(* ::Subsection:: *)

(*Fortran code creation*)

(* ::Input::Initialization:: *)

Options[FortranCode] = {"ReturnTransform" -> Identity};

FortranCode[equation_, name_:"kernel", OptionsPattern[]] :=
    Module[{transform, optimized, varNames, fortranFormatDefs, definitions, returnStatement, result},
        transform = OptionValue["ReturnTransform"];
        optimized = optimizeExpression[equation];
        varNames = getAllVarNames[optimized];
        fortranFormatDefs = Function[{defs},
            If[Length[defs] === 0, "",
                Module[{simplifiedExprs},
                    simplifiedExprs = parallelSimplify[defs[[All, 2]]];
                    StringJoin @ Table[
                        defs[[i, 1]] <> " = " <> FortranCodeForm[simplifiedExprs[[i]]] <> "\n",
                        {i, 1, Length[defs]}
                    ] <> "\n"
                ]
            ]
        ];
        (* Sub-kernel path *)
        If[TrueQ[optimized["UseSubKernels"]],
            Module[{subKernels, sharedDefs, sharedCode, allNames, subCode, accSym, accStr, accLine, wrappedReturn},
                sharedDefs = optimized["SharedDefinitions"];
                subKernels = optimized["SubKernels"];
                allNames = Join[
                    sharedDefs[[All, 1]],
                    Flatten @ Map[#["Definitions"][[All, 1]]&, subKernels]
                ];
                sharedCode = fortranFormatDefs[sharedDefs];
                sharedCode = stripQuotedNames[sharedCode, allNames];
                subCode = Table[
                    Module[{localDefs, termsCode},
                        localDefs = fortranFormatDefs[subKernels[[i]]["Definitions"]];
                        localDefs = stripQuotedNames[localDefs, allNames];
                        termsCode = FortranCodeForm[subKernels[[i]]["Terms"]];
                        termsCode = stripQuotedNames[termsCode, allNames];
                        "! subkernel " <> ToString[i] <> "\n" <>
                        localDefs <>
                        "_result" <> ToString[i] <> " = " <> termsCode <> "\n"
                    ],
                    {i, Length[subKernels]}
                ];
                accLine = "_acc = " <> StringRiffle[Table["_result" <> ToString[i], {i, Length[subKernels]}], " + "] <> "\n";
                accSym = Unique["postAcc"];
                accStr = ToString[accSym];
                wrappedReturn = StringReplace[FortranCodeForm[transform[accSym]], accStr -> "_acc"];
                result = sharedCode <> StringJoin[subCode] <> accLine <>
                    name <> " = " <> wrappedReturn;
                Return[wrapFortranLines[fortranFixNames[result]]]
            ]
        ];
        (* Standard path: definitions + return *)
        definitions = fortranFormatDefs[optimized["Definitions"]];
        definitions = stripQuotedNames[definitions, varNames];
        returnStatement = name <> " = " <> FortranCodeForm[transform[optimized["Expr"]]];
        returnStatement = stripQuotedNames[returnStatement, varNames];
        FunKitDebug[2, "Fortran definitions: ", definitions];
        FunKitDebug[2, "Fortran returnStatement: ", returnStatement];
        wrapFortranLines[fortranFixNames[definitions <> returnStatement]]
    ];

(* ::Subsection:: *)

(*Fortran function creation*)

(* ::Input::Initialization:: *)

ClearAll[MakeFortranFunction];

Options[MakeFortranFunction] = {"Parameters" -> {}, "Name" -> "kernel", "Prefix" -> "", "Body" -> "", "ReturnTransform" -> Identity};

fortranParameterNames[parameters_List] :=
    Map[If[AssociationQ[#], #["Name"], ToString[#]]&, parameters];

(* Whether the code uses the given parameter as a function *)
fortranCallsQ[code_String, name_String] :=
    StringContainsQ[code, RegularExpression["(?<![\\w$])\\Q" <> name <> "\\E\\s*\\("]];

MakeFortranFunction[OptionsPattern[]] :=
    Module[
        {functionName, functionParameters, paramNames, paramDeclarations, body, varDecls, functionBody}
        ,
        functionName = OptionValue["Name"];
        paramNames = fortranParameterNames[OptionValue["Parameters"]];
        functionParameters = "(" <> StringRiffle[paramNames, ", "] <> ")";
        body = OptionValue["Body"];
        paramDeclarations = StringJoin @ Map["double precision, " <> If[fortranCallsQ[body, #], "external", "intent(in)"] <> " :: " <> # <> "\n"&, paramNames];
        (* Extract optimizer variable declarations from the body *)
        varDecls = wrapFortranLines[fortranVarDeclarations[body]];
        (*create the body: declarations first, then executable code*)
        functionBody = StringReplace[
            "\nimplicit none\n" <> paramDeclarations <> varDecls <> body <> "\n",
            "\n\n" -> "\n"
        ];
        functionBody = IndentCode[functionBody, 1];
        wrapFortranLines["double precision function " <> functionName <> functionParameters] <> functionBody <> "end function " <> functionName
    ];

MakeFortranFunction[expr_, OptionsPattern[]] :=
    Module[{paramNames, newBody},
        paramNames = fortranParameterNames[OptionValue["Parameters"]];
        newBody = OptionValue["Body"] <> "\n" <> FortranCode[realArguments[expr, MemberQ[paramNames, #]&], OptionValue["Name"], "ReturnTransform" -> OptionValue["ReturnTransform"]];
        MakeFortranFunction @@ (Evaluate @ Join[{"Body" -> newBody}, Thread[Rule @@ {#, OptionValue[MakeFortranFunction, #]}]& @ Keys[Options[MakeFortranFunction]]])
    ];
