tests = {};

Import[$FunKitDirectory <> "/tests/boilerplate/setups.m"];

(**********************************************************************************
    AnSEL: Global setup fallback tests (C4)
    When $GlobalSetup is not set, convenience wrappers should abort.
**********************************************************************************)

FunKit`FSetGlobalSetup[];

AppendTo[tests, VerificationTest[
    CheckAbort[FunKit`FRoute[FEx[FTerm[1]]], "AbortTriggered"],
    "AbortTriggered",
    {FunKit`FunKit::noGlobalSetup},
    TestID -> "C4: FRoute FEx without global setup should abort"
]];

AppendTo[tests, VerificationTest[
    CheckAbort[FunKit`FRoute[FTerm[1]], "AbortTriggered"],
    "AbortTriggered",
    {FunKit`FunKit::noGlobalSetup},
    TestID -> "C4: FRoute FTerm without global setup should abort"
]];

AppendTo[tests, VerificationTest[
    CheckAbort[FunKit`FUnroute[FEx[FTerm[1]]], "AbortTriggered"],
    "AbortTriggered",
    {FunKit`FunKit::noGlobalSetup},
    TestID -> "C4: FUnroute FEx without global setup should abort"
]];

AppendTo[tests, VerificationTest[
    CheckAbort[FunKit`FUnroute[FTerm[1]], "AbortTriggered"],
    "AbortTriggered",
    {FunKit`FunKit::noGlobalSetup},
    TestID -> "C4: FUnroute FTerm without global setup should abort"
]];

AppendTo[tests, VerificationTest[
    CheckAbort[FunKit`FSimplify[FEx[FTerm[1]]], "AbortTriggered"],
    "AbortTriggered",
    {FunKit`FunKit::noGlobalSetup},
    TestID -> "C4: FSimplify FEx without global setup should abort"
]];

AppendTo[tests, VerificationTest[
    CheckAbort[FunKit`FSimplify[FTerm[1]], "AbortTriggered"],
    "AbortTriggered",
    {FunKit`FunKit::noGlobalSetup},
    TestID -> "C4: FSimplify FTerm without global setup should abort"
]];

AppendTo[tests, VerificationTest[
    CheckAbort[FunKit`FMakeSymmetryList[{Phi}], "AbortTriggered"],
    "AbortTriggered",
    {FunKit`FunKit::noGlobalSetup},
    TestID -> "C4: FMakeSymmetryList without global setup should abort"
]];

(**********************************************************************************
    AnSEL: Catch-all tests (E1, E2)
**********************************************************************************)

testSetup = GetFunKitSetupScalar[];

AppendTo[tests, VerificationTest[
    CheckAbort[FunKit`FRoute[testSetup, "not valid"], "AbortTriggered"],
    "AbortTriggered",
    {FunKit`FunKit::invalidArguments},
    TestID -> "E1: FRoute with wrong expr type should abort"
]];

AppendTo[tests, VerificationTest[
    CheckAbort[FunKit`FRoute[42, FEx[FTerm[1]]], "AbortTriggered"],
    "AbortTriggered",
    {FunKit`Private`FSetupQ::association},
    TestID -> "D1: FRoute with non-Association setup should abort"
]];

AppendTo[tests, VerificationTest[
    CheckAbort[FunKit`FUnroute[testSetup, "not valid"], "AbortTriggered"],
    "AbortTriggered",
    {FunKit`FunKit::invalidArguments},
    TestID -> "E2: FUnroute with wrong expr type should abort"
]];

AppendTo[tests, VerificationTest[
    CheckAbort[FunKit`FUnroute[42, FEx[FTerm[1]]], "AbortTriggered"],
    "AbortTriggered",
    {FunKit`Private`FSetupQ::association},
    TestID -> "D1: FUnroute with non-Association setup should abort"
]];

(**********************************************************************************
    AnSEL: AssertFSetup tests (D1)
**********************************************************************************)

AppendTo[tests, VerificationTest[
    CheckAbort[FunKit`FSimplify[42, FEx[FTerm[1]]], "AbortTriggered"],
    "AbortTriggered",
    {FunKit`Private`FSetupQ::association},
    TestID -> "D1: FSimplify with non-Association setup should abort"
]];

AppendTo[tests, VerificationTest[
    CheckAbort[FunKit`FSimplify["not a setup", FEx[FTerm[1]]], "AbortTriggered"],
    "AbortTriggered",
    {FunKit`Private`FSetupQ::association},
    TestID -> "D1: FSimplify with string setup should abort"
]];

(**********************************************************************************
    AnSEL: FMakeSymmetryList validation (B1, C1, F1)
**********************************************************************************)

AppendTo[tests, VerificationTest[
    CheckAbort[FunKit`FMakeSymmetryList[testSetup, "not a list"], "AbortTriggered"],
    "AbortTriggered",
    {FunKit`FunKit::invalidArguments},
    TestID -> "C1: FMakeSymmetryList with non-list fields should abort"
]];

AppendTo[tests, VerificationTest[
    CheckAbort[FunKit`FMakeSymmetryList[42, {Phi}], "AbortTriggered"],
    "AbortTriggered",
    {FunKit`Private`FSetupQ::association},
    TestID -> "D1: FMakeSymmetryList with non-Association setup should abort"
]];

(**********************************************************************************
    AnSEL: FSetLoopMomentumName catch-all
**********************************************************************************)

AppendTo[tests, VerificationTest[
    CheckAbort[FunKit`FSetLoopMomentumName[42], "AbortTriggered"],
    "AbortTriggered",
    {FunKit`FunKit::invalidArguments},
    TestID -> "FSetLoopMomentumName with non-string should abort"
]];

AppendTo[tests, VerificationTest[
    CheckAbort[FunKit`FSetLoopMomentumName[], "AbortTriggered"],
    "AbortTriggered",
    {FunKit`FunKit::invalidArguments},
    TestID -> "FSetLoopMomentumName with no args should abort"
]];

(**********************************************************************************
    AnSEL: parallel maps under the caller's $Assumptions
**********************************************************************************)

(* 40 items take PMap's parallel branch whenever subkernels run *)
AppendTo[tests, VerificationTest[
    Block[{$Assumptions = pAssumed > 0},
        FunKit`Private`PMap[Simplify, Table[Sqrt[pAssumed^2] + j, {j, 40}]]
    ],
    Table[pAssumed + j, {j, 40}],
    TestID -> "PMap simplifies under the caller's $Assumptions"
]];
