(* ::Package:: *)

(**********************************************************************************
    Tests for TRACY module
    Covers: FIterativelySum, FDiagramSimplify, cos, FSetCacheDirectory,
            FClearTraceCache, and FORM-dependent tests (guarded)
**********************************************************************************)

tests = {};

Import[$FunKitDirectory <> "/tests/boilerplate/setups.m"];

(* Detect FORM availability for guarded tests *)
$FORMAvailable = Quiet[RunProcess[{"form", "-v"}]] =!= $Failed;

(**********************************************************************************
    cos: Orderless attribute and self-contraction
**********************************************************************************)

AppendTo[
    tests
    ,
    VerificationTest[
        cos[p, p]
        ,
        1
        ,
        TestID -> "cos: self-contraction cos[p,p] is 1"
    ]
];

AppendTo[
    tests
    ,
    VerificationTest[
        cos[p2, p1] === cos[p1, p2]
        ,
        True
        ,
        TestID -> "cos: Orderless attribute ensures cos[p2,p1] === cos[p1,p2]"
    ]
];

(**********************************************************************************
    FIterativelySum: happy path
**********************************************************************************)

AppendTo[
    tests
    ,
    VerificationTest[
        Module[{result},
            (* FIterativelySum calls FFormSimplify internally; for numeric input
               the total should equal 15 regardless of intermediate simplification *)
            result = FIterativelySum[{1, 2, 3, 4, 5}];
            result === 15
        ]
        ,
        True
        ,
        TestID -> "FIterativelySum: sums list of numbers to 15"
    ]
];

AppendTo[
    tests
    ,
    VerificationTest[
        FIterativelySum[{42}]
        ,
        {42}
        ,
        TestID -> "FIterativelySum: single element returns {element}"
    ]
];

AppendTo[
    tests
    ,
    VerificationTest[
        Module[{result},
            result = FIterativelySum[Range[8], 2];
            Length[result] === 2
        ]
        ,
        True
        ,
        TestID -> "FIterativelySum: with finalSize 2 returns list of length 2"
    ]
];

AppendTo[
    tests
    ,
    VerificationTest[
        Module[{result},
            (* finalSize equal to input length should return input unchanged *)
            result = FIterativelySum[{1, 2, 3}, 3];
            result === {1, 2, 3}
        ]
        ,
        True
        ,
        TestID -> "FIterativelySum: finalSize equals input length returns input"
    ]
];

(**********************************************************************************
    FDiagramSimplify: collects by coupling structure
**********************************************************************************)

AppendTo[
    tests
    ,
    VerificationTest[
        Module[{g, expr, result},
            (* Build a simple expression with symbolic coupling structure *)
            expr = g[1] * x + g[1] * y + g[2] * z;
            result = FDiagramSimplify[expr];
            (* The result should be simplified: g[1]*(x+y) + g[2]*z *)
            Expand[result - expr] === 0
        ]
        ,
        True
        ,
        TestID -> "FDiagramSimplify: result is algebraically equal to input"
    ]
];

(**********************************************************************************
    FMakeFormMomentumExpansion: initialization
**********************************************************************************)

AppendTo[
    tests
    ,
    VerificationTest[
        Module[{},
            FMakeFormMomentumExpansion[];
            (* After init, the standard rules should be an empty list *)
            FunKit`Private`$standardFORMmomentumRules === {}
        ]
        ,
        True
        ,
        TestID -> "FMakeFormMomentumExpansion: init resets standard rules to empty list"
    ]
];

(**********************************************************************************
    FSetCacheDirectory: sets and normalizes path
**********************************************************************************)

AppendTo[
    tests
    ,
    VerificationTest[
        Module[{},
            FSetCacheDirectory[FileNameJoin[{$TemporaryDirectory, "FunKitTestCache"}]];
            FunKit`Private`$TraceCacheDir === FileNameJoin[{$TemporaryDirectory, "FunKitTestCache"}] <> $PathnameSeparator
        ]
        ,
        True
        ,
        TestID -> "FSetCacheDirectory: appends trailing slash"
    ]
];

(* Restore default *)
FSetCacheDirectory[];

(**********************************************************************************
    FClearTraceCache: zero-arg creates fresh directory
**********************************************************************************)

AppendTo[
    tests
    ,
    VerificationTest[
        Module[{cacheDir},
            FSetCacheDirectory[FileNameJoin[{$TemporaryDirectory, "FunKitTestCacheClear"}]];
            cacheDir = FunKit`Private`$TraceCacheDir;
            FClearTraceCache[];
            DirectoryQ[cacheDir]
        ]
        ,
        True
        ,
        TestID -> "FClearTraceCache: zero-arg recreates cache directory"
    ]
];

(* Restore default *)
FSetCacheDirectory[];

(**********************************************************************************
    FORM-dependent tests (guarded)
**********************************************************************************)

If[$FORMAvailable,

    (* FFormSimplify: simplifies a scalar expression *)
    AppendTo[
        tests
        ,
        VerificationTest[
            Module[{result},
                result = FFormSimplify[a + b + c];
                (* Should return a simplified expression, not $Failed or $Aborted *)
                result =!= $Failed && result =!= $Aborted
            ]
            ,
            True
            ,
            TestID -> "FFormSimplify: simplifies scalar expression (FORM)"
        ]
    ];

    (* FFormSimplify: caching — second call should return same result *)
    AppendTo[
        tests
        ,
        VerificationTest[
            Module[{result1, result2},
                result1 = FFormSimplify[x^2 + 2 x y + y^2];
                result2 = FFormSimplify[x^2 + 2 x y + y^2];
                result1 === result2
            ]
            ,
            True
            ,
            TestID -> "FFormSimplify: caching returns identical result (FORM)"
        ]
    ];

    (* FMakeP0Rule: temporal projection rule *)
    AppendTo[
        tests
        ,
        VerificationTest[
            Module[{rules},
                rules = FMakeP0Rule[{p1, p2}, {p10, p20}];
                (* Should produce replacement rules for vec[p1,0] and vec[p2,0] *)
                MatchQ[rules, {(_ -> _) ..}] && Length[rules] === 2
            ]
            ,
            True
            ,
            TestID -> "FMakeP0Rule: generates replacement rules for temporal projections (FORM)"
        ]
    ];

    (* FMakeSPFormRule: symmetric point FORM code *)
    AppendTo[
        tests
        ,
        VerificationTest[
            Module[{code},
                code = FMakeSPFormRule[{l1}, p, {p1, p2}];
                (* Should return a list of strings containing ProjSP *)
                MatchQ[code, {_String ..}] && StringContainsQ[code[[1]], "ProjSP"]
            ]
            ,
            True
            ,
            TestID -> "FMakeSPFormRule: generates FORM code with ProjSP (FORM)"
        ]
    ];

    (* FMakeFiniteTFormMomentumExpansion: returns FORM code *)
    AppendTo[
        tests
        ,
        VerificationTest[
            Module[{code},
                code = FMakeFiniteTFormMomentumExpansion[l1, p1];
                MatchQ[code, {_String ..}] && StringContainsQ[code[[1]], "ExpandFiniteT"]
            ]
            ,
            True
            ,
            TestID -> "FMakeFiniteTFormMomentumExpansion: generates FORM code with ExpandFiniteT (FORM)"
        ]
    ];

    (* FMakeSPFiniteTFormRule: combined SP + finite T *)
    AppendTo[
        tests
        ,
        VerificationTest[
            Module[{code},
                code = FMakeSPFiniteTFormRule[{l1}, p, {p1, p2}];
                MatchQ[code, {_String ..}] && StringContainsQ[code[[1]], "ProjSPFiniteT"]
            ]
            ,
            True
            ,
            TestID -> "FMakeSPFiniteTFormRule: generates FORM code with ProjSPFiniteT (FORM)"
        ]
    ];

    (* FMakeP0FormRule: temporal projection FORM code *)
    AppendTo[
        tests
        ,
        VerificationTest[
            Module[{code},
                code = FMakeP0FormRule[{p1, p2}, {p10, p20}];
                MatchQ[code, {_String ..}] && StringContainsQ[code[[1]], "ProjP0"]
            ]
            ,
            True
            ,
            TestID -> "FMakeP0FormRule: generates FORM code with ProjP0 (FORM)"
        ]
    ];

    (* Regression: FORM's Fortran90 backend wraps the symbol E as [E]
       (because E is Fortran's floating-point exponent character). The
       fortranToMathematica converter must unwrap that bracket-quoting,
       otherwise the downstream ToExpression call chokes on [E]^(...). *)
    AppendTo[
        tests
        ,
        VerificationTest[
            FunKit`Private`fortranToMathematica[
                "HEADER\n\nw(1)=ZQ([E]**(-1/(Pi)*T*k)*T*Pi,0);\n"
            ]
            ,
            "\nw[1]=ZQ[E^(-1/(Pi)*T*k)*T*Pi,0]\n\n"
            ,
            TestID -> "fortranToMathematica: unwraps FORM's [E] bracket-quoting around Euler's E"
        ]
    ];

    (* End-to-end regression of the user-reported failure: FormTrace on an
       FTerm whose argument contains Exp[] must round-trip through FORM
       without ToExpression::sntx. We pre-register ZQ as an extra var to
       mirror a user session where ZQ is part of the active setup. *)
    AppendTo[
        tests
        ,
        VerificationTest[
            Module[{result, savedVars},
                savedVars = FormTracer`GetExtraVars[];
                FormTracer`AddExtraVars[ZQ];
                result = FormTrace[FTerm[ZQ[\[Pi] T Exp[-k/\[Pi] T], 0]]];
                FormTracer`DefineExtraVars[savedVars];
                result =!= $Failed && result =!= $Aborted && FreeQ[result, _String]
            ]
            ,
            True
            ,
            TestID -> "FormTrace: Exp[...] in FTerm argument survives FORM round-trip (FORM)"
        ]
    ];

    (* FEx terms are traced on parallel subkernels, which have not loaded the package a
       symbol comes from. Traced terms and terms read from the trace cache must come back
       with the main kernel's symbols, both for a package context on $ContextPath and for a
       context off it. Each FormTrace runs twice: a fresh trace, then a cache read. *)
    Scan[
        Apply @ Function[{cacheName, context},
            With[{testID = "FormTrace: FEx traced and cache-read on subkernels keeps " <> context <> " symbols (FORM)"},
                AppendTo[
                    tests
                    ,
                    VerificationTest[
                        Block[{$ContextPath = Prepend[$ContextPath, "FunKitTestContexts`"]},
                            With[{d = Symbol[context <> "ctxDressing"]},
                                Module[{terms, expected, results},
                                    FSetCacheDirectory[FileNameJoin[{$TemporaryDirectory, "FunKitTestCacheContexts"}]];
                                    FClearTraceCache[];
                                    terms = FEx[FTerm[2, d[p], vec[p, mu], vec[p, mu]], FTerm[3, d[p] d[q], vec[p, mu], vec[q, mu]]];
                                    expected = {2 d[p] sp[p, p], 3 d[p] d[q] sp[p, q]};
                                    results = CheckAbort[Table[{FormTrace[cacheName, terms], FormTrace[terms]}, {2}], $Aborted];
                                    FClearTraceCache[];
                                    FSetCacheDirectory[];
                                    If[results === ConstantArray[expected, {2, 2}], True, results]
                                ]
                            ]
                        ]
                        ,
                        True
                        ,
                        TestID -> testID
                    ]
                ]
            ]
        ]
        ,
        {{"contextsOnPath", "FunKitTestContexts`"}, {"contextsOffPath", "FunKitTestHidden`"}}
    ];
];

(* The TRACY parallel maps (FEx FormTrace, FIterativelySum, FDiagramSimplify) run their
   function through inCallerEnvironment, so subkernels simplify under the caller's $Assumptions. *)
AppendTo[
    tests
    ,
    VerificationTest[
        Block[{$Assumptions = pAssumed > 0},
            ParallelMap[FunKit`Private`inCallerEnvironment[Simplify], {Sqrt[pAssumed^2], 2 Sqrt[pAssumed^2]}]
        ]
        ,
        {pAssumed, 2 pAssumed}
        ,
        TestID -> "inCallerEnvironment simplifies under the caller's $Assumptions on subkernels"
    ]
];
