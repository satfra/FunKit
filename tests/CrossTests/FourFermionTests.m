(* Cross-validation of flows with a four-fermion vertex, FunKit vs QMeS vs DoFun:
   an NJL-type model, and a Yukawa theory with a four-fermion interaction *)

tests = {};

Import[$FunKitDirectory <> "/tests/boilerplate/setups.m"];

fermionLegs = {Psibar[i1], Psibar[i2], Psi[i3], Psi[i4]};

scalarLegs = {Phi[i1], Phi[i2], Phi[i3], Phi[i4]};

(* {name, FunKit setup, QMeS setup, DoFun setup, DoFun action, legs, legs in DoFun syntax} *)

fourFermionCases = {
    {"NJL: Fermion propagator", GetFunKitSetupFourFermion[], GetQMeSWetterichSetupFourFermion[], GetDoFunSetupFourFermion[], "actionFourFermionSymbolic", {Psibar[i1], Psi[i2]}, "{Psibar,Psi}"},
    {"NJL: Four-fermion vertex", GetFunKitSetupFourFermion[], GetQMeSWetterichSetupFourFermion[], GetDoFunSetupFourFermion[], "actionFourFermionSymbolic", fermionLegs, "{Psibar,Psibar,Psi,Psi}"},
    {"Yukawa: Four-scalar vertex", GetFunKitSetupYukawaExtended[], GetQMeSWetterichSetupYukawaExtended[], GetDoFunSetupYukawaExtended[], "actionYukawaExtSymbolic", scalarLegs, "{Phi,Phi,Phi,Phi}"},
    {"Yukawa: Four-fermion vertex", GetFunKitSetupYukawaExtended[], GetQMeSWetterichSetupYukawaExtended[], GetDoFunSetupYukawaExtended[], "actionYukawaExtSymbolic", fermionLegs, "{Psibar,Psibar,Psi,Psi}"}
};

Do[
    {fourFermionName, fourFermionFunKitSetup, fourFermionQMeSSetup, fourFermionDoFunSetup, fourFermionDoFunAction, fourFermionLegs, fourFermionDoFunLegs} = fourFermionCase;

    FSetGlobalSetup[fourFermionFunKitSetup];

    FunKitResFourFermion = FTakeDerivatives[fourFermionFunKitSetup, WetterichEquation, fourFermionLegs] // FTruncate // FSimplify;

    If[TrueQ[$QMeSAvailable],
        QMeSResFourFermion = FunKitForm[fourFermionFunKitSetup, DeriveFunctionalEquation[fourFermionQMeSSetup, fourFermionLegs, "OutputLevel" -> "SuperindexDiagrams"]];

        resultFourFermionQF = FEx[FunKitResFourFermion, FTerm[-1, QMeSResFourFermion]] // FSimplify;

        AppendTo[tests, VerificationTest[resultFourFermionQF, FEx[], TestID -> "Verify four-fermion flow (QMeS), " <> fourFermionName]];
    ];

    (* DoFun returns one representative of diagrams related by an exchange of external legs, so the
       exchange (anti-)symmetry is needed here. *)
    DoFunResFourFermion = FunKitForm[fourFermionFunKitSetup, wrapDoFun[fourFermionDoFunSetup <> "doRGE[" <> fourFermionDoFunAction <> "," <> fourFermionDoFunLegs <> "]"]];

    resultFourFermionDF = FSimplify[FEx[FunKitResFourFermion, FTerm[-1, DoFunResFourFermion]], "Symmetries" -> FMakeSymmetryList[fourFermionFunKitSetup, fourFermionLegs]];

    AppendTo[tests, VerificationTest[resultFourFermionDF, FEx[], TestID -> "Verify four-fermion flow (DoFun), " <> fourFermionName]];
    ,
    {fourFermionCase, fourFermionCases}
];
