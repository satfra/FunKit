(**********************************************************************************
    FormTracerVersion.m -- Minimum version of FormTracer

    Internal:
      versionAtLeastQ            -- Compares two version strings "x.y.z"
      checkFormTracerVersion     -- Stops loading if FormTracer is too old
                                    (in a notebook, offers to update it)

    Variables:
      $requiredFormTracerVersion -- Oldest supported version; keep in step with
                                    dependencies/install.sh and install.bat
**********************************************************************************)

(* Older versions abort when tracing some well-formed diagrams, e.g. in the flow of the
   ghost-gluon vertex (see tests/CrossTests/GhostGluonFormTests.m). *)

$requiredFormTracerVersion = "2.3.8";

FunKit::formTracerVersion = "FunKit requires FormTracer `1` or newer, but version `2` is installed. Older versions abort when tracing some diagrams, e.g. in the flow of the ghost-gluon vertex. To update, evaluate Import[\"`3`\"] in a notebook or re-run dependencies/install.sh.";

$formTracerInstaller = "https://raw.githubusercontent.com/FormTracer/FormTracer/master/src/FormTracerInstaller.m";

versionAtLeastQ[version_String, required_String] :=
    OrderedQ[PadRight[ToExpression[StringCases[#, DigitCharacter..]], 3]& /@ {required, version}];

checkFormTracerVersion[] :=
    checkFormTracerVersion[FormTracer`$FormTracerVersionNumber];

checkFormTracerVersion[version_String] :=
    If[!versionAtLeastQ[version, $requiredFormTracerVersion],
        If[!TrueQ[$Notebooks],
            Message[FunKit::formTracerVersion, $requiredFormTracerVersion, version, $formTracerInstaller];
            Abort[]
        ];
        If[ChoiceDialog["FunKit requires FormTracer version " <> $requiredFormTracerVersion <> " or newer. The installed FormTracer is version " <> version <> ". Do you want to update now?", WindowTitle -> "Update FormTracer", WindowSize -> {Medium, All}],
            Import[$formTracerInstaller];
            Print["Please restart the kernel and load FunKit again to use the new FormTracer."]
            ,
            Print["FunKit requires FormTracer version " <> $requiredFormTracerVersion <> " or newer."]
        ];
        Abort[]
    ];

checkFormTracerVersion[_] :=
    checkFormTracerVersion["0.0.0"];
