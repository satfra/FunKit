(* ::Package:: *)

(**********************************************************************************
    FunKit needs FormTracer 2.3.8 or newer: older versions abort when tracing well-formed
    diagrams, see tests/CrossTests/GhostGluonFormTests.m. Checked here:
      - loading FunKit stops if FormTracer is too old,
      - dependencies/install.sh replaces such a version and keeps newer ones.
**********************************************************************************)

tests = {};

(**********************************************************************************
    Check at load time
**********************************************************************************)

AppendTo[tests, VerificationTest[
    FunKit`Private`versionAtLeastQ[#, "2.3.8"]& /@ {"2.3.7", "2.3.8", "2.3.10", "2.4.0", "2.4", "3.0.0", "0.0.0"},
    {False, True, True, True, True, True, False},
    TestID -> "FormTracer version: versions are compared number by number"
]];

AppendTo[tests, VerificationTest[
    CheckAbort[FunKit`Private`checkFormTracerVersion["2.3.7"], "AbortTriggered"],
    "AbortTriggered",
    {FunKit`FunKit::formTracerVersion},
    TestID -> "FormTracer version: a script stops with a message if FormTracer is too old"
]];

AppendTo[tests, VerificationTest[
    CheckAbort[FunKit`Private`checkFormTracerVersion[Unevaluated[noVersion]], "AbortTriggered"],
    "AbortTriggered",
    {FunKit`FunKit::formTracerVersion},
    TestID -> "FormTracer version: an unknown version counts as too old"
]];

AppendTo[tests, VerificationTest[
    CheckAbort[FunKit`Private`checkFormTracerVersion /@ {"2.3.8", "2.4.0"}; "accepted", "AbortTriggered"],
    "accepted",
    TestID -> "FormTracer version: the required and newer versions are accepted"
]];

AppendTo[tests, VerificationTest[
    CheckAbort[FunKit`Private`checkFormTracerVersion[]; "accepted", "AbortTriggered"],
    "accepted",
    TestID -> "FormTracer version: the loaded FormTracer is accepted"
]];

(* In a notebook, the user is asked. Declining stops as well, without an error message. *)

AppendTo[tests, VerificationTest[
    Module[{question = None},
        {
            Block[{$Notebooks = True, Print, ChoiceDialog = ((question = #; False)&)},
                CheckAbort[FunKit`Private`checkFormTracerVersion["2.3.7"], "AbortTriggered"]
            ],
            StringContainsQ[question, "2.3.7"] && StringContainsQ[question, "2.3.8"]
        }
    ],
    {"AbortTriggered", True},
    TestID -> "FormTracer version: a notebook asks whether to update"
]];

(**********************************************************************************
    Installation scripts
**********************************************************************************)

$dependencyDirectory = FileNameJoin[{$FunKitDirectory, "dependencies"}];

(* An installed copy of FunKit does not contain these scripts. *)

If[FileExistsQ[FileNameJoin[{$dependencyDirectory, "install.sh"}]],

    AppendTo[tests, VerificationTest[
        StringCases[ReadString[FileNameJoin[{$dependencyDirectory, #}]], "ft_required=" ~~ ("\"" | "") ~~ v : (DigitCharacter | ".").. :> v]& /@ {"install.sh", "install.bat"},
        {{FunKit`Private`$requiredFormTracerVersion}, {FunKit`Private`$requiredFormTracerVersion}},
        TestID -> "FormTracer version: the installation scripts require the same version as FunKit"
    ]];

    If[$OperatingSystem =!= "Windows",

        writeVersion[directory_, version_] :=
            Export[
                FileNameJoin[{CreateDirectory[directory], "PacletInfo.m"}],
                "Paclet[\n    Name -> \"\",\n    Version -> \"" <> version <> "\",\n    MathematicaVersion -> \"10+\"\n]\n",
                "Text"
            ];

        formTracerVersion[directory_] :=
            First[StringCases[ReadString[FileNameJoin[{directory, "PacletInfo.m"}]], WordBoundary ~~ "Version -> \"" ~~ v : Except["\""].. :> v], None];

        (* Runs install.sh on a folder containing the given version of FormTracer (None: no FormTracer).
           Returns the exit code and the version that is there afterwards. The other dependencies
           are present, so that the script leaves them alone. *)

        installOver[version_] :=
            Module[{applications = CreateDirectory[], exitCode, result},
                CreateDirectory[FileNameJoin[{applications, "QMeSderivation"}]];
                CreateDirectory[FileNameJoin[{applications, "TensorBases"}]];
                Export[FileNameJoin[{applications, "TensorBases", "PacletInfo.m"}], "PacletObject[<|\"Name\" -> \"TensorBases\", \"Version\" -> \"99.0.0\"|>]", "Text"];
                If[version =!= None,
                    writeVersion[FileNameJoin[{applications, "FormTracer"}], version]
                ];
                exitCode = RunProcess[{"bash", FileNameJoin[{$dependencyDirectory, "install.sh"}], applications}, "ExitCode"];
                result = {exitCode, formTracerVersion[FileNameJoin[{applications, "FormTracer"}]]};
                DeleteDirectory[applications, DeleteContents -> True];
                result
            ];

        AppendTo[tests, VerificationTest[
            installOver /@ {None, "2.3.7", "2.3.8", "2.3.10", "99.0.0"},
            {{0, "2.3.8"}, {0, "2.3.8"}, {0, "2.3.8"}, {0, "2.3.10"}, {0, "99.0.0"}},
            TestID -> "FormTracer version: install.sh replaces only versions that are too old"
        ]];
    ];
];
