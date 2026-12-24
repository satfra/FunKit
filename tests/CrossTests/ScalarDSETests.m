(* Cross-validation of the DSEs of a scalar theory: FunKit vs QMeS vs DoFun *)

tests = {};

Import[$FunKitDirectory <> "/tests/boilerplate/setups.m"];

scalarFunKitSetup = GetFunKitSetupScalar[];

scalarQMeSSetup = GetQMeSDSESetupScalar[];

scalarDoFunSetup = GetDoFunSetupScalar[];

FSetGlobalSetup[scalarFunKitSetup];

(* The n-point DSE follows from the DSE of the first field by n-1 further derivatives.

   QMeS starts from the DSE of the last field in its derivative list, DoFun from the first one.

   DoFun is given the classical action as "ansatz", which restricts the dressed vertices to at most
   four legs, as in the FunKit truncation. Without it, DoFun keeps higher vertices. It also returns
   only one representative of diagrams related by an exchange of external legs, so this
   comparison needs the exchange symmetry. The one with QMeS does not. *)

Do[
    scalarLegs = Take[{Phi[i1], Phi[i2], Phi[i3], Phi[i4]}, legCount];

    scalarName = legCount /. {2 -> "Propagator", 3 -> "Three-point function", 4 -> "Four-point function"};

    FunKitResScalar = FTakeDerivatives[scalarFunKitSetup, FMakeDSE[scalarFunKitSetup, First[scalarLegs]], Rest[scalarLegs]] // FTruncate // FSimplify;

    If[TrueQ[$QMeSAvailable],
        QMeSResScalar = FunKitForm[scalarFunKitSetup, DeriveFunctionalEquation[scalarQMeSSetup, RotateLeft[scalarLegs], "OutputLevel" -> "SuperindexDiagrams"]];

        resultScalarQF = FEx[FunKitResScalar, FTerm[-1, QMeSResScalar]] // FSimplify;

        AppendTo[tests, VerificationTest[resultScalarQF, FEx[], TestID -> "Verify scalar DSE (QMeS): " <> scalarName]];
    ];

    DoFunResScalar = FunKitForm[scalarFunKitSetup, wrapDoFun[scalarDoFunSetup <> "doDSE[actionONSymbolic,{" <> StringRiffle[Table["Phi", legCount], ","] <> "}, ansatz->actionONSymbolic]"]];

    resultScalarDF = FSimplify[FEx[FunKitResScalar, FTerm[-1, DoFunResScalar]], "Symmetries" -> FMakeSymmetryList[scalarFunKitSetup, scalarLegs]];

    AppendTo[tests, VerificationTest[resultScalarDF, FEx[], TestID -> "Verify scalar DSE (DoFun): " <> scalarName]];
    ,
    {legCount, 2, 4}
];
