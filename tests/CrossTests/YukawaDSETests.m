(* Cross-validation of the DSEs of a Yukawa theory: FunKit vs QMeS vs DoFun *)

tests = {};

Import[$FunKitDirectory <> "/tests/boilerplate/setups.m"];

yukawaFunKitSetup = GetFunKitSetupYukawaDSE[];

yukawaQMeSSetup = GetQMeSDSESetupYukawa[];

yukawaDoFunSetup = GetDoFunSetupYukawa[];

FSetGlobalSetup[yukawaFunKitSetup];

(* {name, legs, legs in DoFun syntax, sign relative to DoFun}

   All three packages start from the DSE of the first leg. FunKit and QMeS then act on it with the
   remaining derivatives from the left, i.e. they return S_{Psi Phi Psibar} for {Psibar, Psi, Phi}.
   DoFun returns S_{Psibar Psi Phi}. Moving Psibar to the front gives a sign, as it passes Psi. *)

yukawaCases = {
    {"Scalar propagator", {Phi[i1], Phi[i2]}, "{Phi,Phi}", 1},
    {"Fermion propagator", {Psibar[i1], Psi[i2]}, "{Psibar,Psi}", -1},
    {"Yukawa vertex, fermion DSE", {Psibar[i1], Psi[i2], Phi[i3]}, "{Psibar,Psi,Phi}", -1},
    {"Yukawa vertex, scalar DSE", {Phi[i1], Psibar[i2], Psi[i3]}, "{Phi,Psibar,Psi}", 1}
};

Do[
    {yukawaName, yukawaLegs, yukawaDoFunLegs, yukawaSign} = yukawaCase;

    FunKitResYukawa = FTakeDerivatives[yukawaFunKitSetup, FMakeDSE[yukawaFunKitSetup, First[yukawaLegs]], Rest[yukawaLegs]] // FTruncate // FSimplify;

    If[TrueQ[$QMeSAvailable],
        QMeSResYukawa = FunKitForm[yukawaFunKitSetup, DeriveFunctionalEquation[yukawaQMeSSetup, RotateLeft[yukawaLegs], "OutputLevel" -> "SuperindexDiagrams"]];

        resultYukawaQF = FEx[FunKitResYukawa, FTerm[-1, QMeSResYukawa]] // FSimplify;

        AppendTo[tests, VerificationTest[resultYukawaQF, FEx[], TestID -> "Verify Yukawa DSE (QMeS): " <> yukawaName]];
    ];

    (* The ansatz restricts the dressed vertices to those of the FunKit truncation. *)
    DoFunResYukawa = FunKitForm[yukawaFunKitSetup, wrapDoFun[yukawaDoFunSetup <> "doDSE[actionYukawaSymbolic," <> yukawaDoFunLegs <> ", ansatz->actionYukawaSymbolic]"]];

    resultYukawaDF = FEx[FunKitResYukawa, FTerm[-yukawaSign, DoFunResYukawa]] // FSimplify;

    AppendTo[tests, VerificationTest[resultYukawaDF, FEx[], TestID -> "Verify Yukawa DSE (DoFun): " <> yukawaName]];
    ,
    {yukawaCase, yukawaCases}
];
