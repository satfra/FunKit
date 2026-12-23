(* ReferenceRun.m — Time one DoFun or QMeS derivation in this kernel.

   Started in a fresh kernel by BenchmarkReference (BenchmarkLib.m) with the
   arguments <input file> <output file>. The input holds
     {"DoFun", code string, warm-ups, runs}  or
     {"QMeS", {setup, derivative list}, warm-ups, runs},
   the output receives the list of run times in seconds. It stays empty if the
   derivation did not evaluate. *)

Module[{input, output, tool, derivation, nWarm, nRuns, run},
    {input, output} = Take[$CommandLine, -2];
    {tool, derivation, nWarm, nRuns} = Get[input];
    run =
        Switch[tool,
            "DoFun",
                Block[{Print},
                    Get["DoFun`"]
                ];
                Function[{},
                    ToExpression[derivation]
                ]
            ,
            "QMeS",
                Get["QMeSderivation`"];
                LaunchKernels[];
                Function[{},
                    QMeSderivation`DeriveFunctionalEquation[Sequence @@ derivation, "OutputLevel" -> "SuperindexDiagrams"]
                ]
        ];
    If[MemberQ[{"doRGE", "doDSE", "DeriveFunctionalEquation", "Symbol"}, ToString[Head[run[]]]],
        Exit[1]
    ];
    Do[run[], {nWarm - 1}];
    Put[Table[First @ AbsoluteTiming[run[]], {nRuns}], output];
];

Exit[0];
