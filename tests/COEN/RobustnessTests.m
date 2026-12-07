tests = {};

Import[$FunKitDirectory <> "/tests/boilerplate/setups.m"];

(**********************************************************************************
    COEN: FSetRegisterSize catch-all (E10)
**********************************************************************************)

AppendTo[tests, VerificationTest[
    CheckAbort[FunKit`FSetRegisterSize["not a number"], "AbortTriggered"],
    "AbortTriggered",
    {FunKit`FunKit::invalidArguments},
    TestID -> "E10: FSetRegisterSize with non-integer should abort"
]];

(* Test that valid integer works *)
AppendTo[tests, VerificationTest[
    (FunKit`FSetRegisterSize[64]; True),
    True,
    TestID -> "FSetRegisterSize with valid integer should succeed"
]];

(* Reset to default *)
AppendTo[tests, VerificationTest[
    (FunKit`FSetRegisterSize[32]; True),
    True,
    TestID -> "FSetRegisterSize reset to default should succeed"
]];

(**********************************************************************************
    COEN: FormatCppCode catch-all (E11)
**********************************************************************************)

AppendTo[tests, VerificationTest[
    CheckAbort[FunKit`FormatCppCode[42], "AbortTriggered"],
    "AbortTriggered",
    {FunKit`FunKit::invalidArguments},
    TestID -> "E11: FormatCppCode with non-string should abort"
]];

(**********************************************************************************
    COEN: MakeCppClass catch-all (E12)
**********************************************************************************)

AppendTo[tests, VerificationTest[
    CheckAbort[FunKit`MakeCppClass[42, 42], "AbortTriggered"],
    "AbortTriggered",
    {FunKit`FunKit::invalidArguments},
    TestID -> "E12: MakeCppClass with positional args should abort"
]];

(**********************************************************************************
    COEN: MakeCppHeader catch-all (E13)
**********************************************************************************)

AppendTo[tests, VerificationTest[
    CheckAbort[FunKit`MakeCppHeader[42, 42], "AbortTriggered"],
    "AbortTriggered",
    {FunKit`FunKit::invalidArguments},
    TestID -> "E13: MakeCppHeader with positional args should abort"
]];

(**********************************************************************************
    COEN: prepParam catch-all (F2)
**********************************************************************************)

AppendTo[tests, VerificationTest[
    CheckAbort[FunKit`Private`prepParam[42], "AbortTriggered"],
    "AbortTriggered",
    {FunKit`Private`prepParam::invalid},
    TestID -> "F2: prepParam with integer should abort"
]];

AppendTo[tests, VerificationTest[
    CheckAbort[FunKit`Private`prepParam[{1, 2}], "AbortTriggered"],
    "AbortTriggered",
    {FunKit`Private`prepParam::invalid},
    TestID -> "F2: prepParam with list should abort"
]];

(* Test that valid inputs work *)
AppendTo[tests, VerificationTest[
    Head[FunKit`Private`prepParam["x"]],
    Association,
    TestID -> "prepParam with string should return Association"
]];

AppendTo[tests, VerificationTest[
    Head[FunKit`Private`prepParam[<|"Name" -> "x", "Type" -> "double"|>]],
    Association,
    TestID -> "prepParam with Association should return Association"
]];

(**********************************************************************************
    COEN: FSetCodeOptimization validation
**********************************************************************************)

AppendTo[tests, VerificationTest[
    CheckAbort[FunKit`FSetCodeOptimization["not a boolean"], "AbortTriggered"],
    "AbortTriggered",
    {FunKit`FunKit::invalidArguments},
    TestID -> "FSetCodeOptimization with non-boolean should abort"
]];

AppendTo[tests, VerificationTest[
    CheckAbort[FunKit`FSetCodeOptimization[42], "AbortTriggered"],
    "AbortTriggered",
    {FunKit`FunKit::invalidArguments},
    TestID -> "FSetCodeOptimization with integer should abort"
]];

AppendTo[tests, VerificationTest[
    (FunKit`FSetCodeOptimization[True]; True),
    True,
    TestID -> "FSetCodeOptimization with True should succeed"
]];

AppendTo[tests, VerificationTest[
    (FunKit`FSetCodeOptimization[False]; True),
    True,
    TestID -> "FSetCodeOptimization with False should succeed"
]];

(* Reset to default *)
FunKit`FSetCodeOptimization[True];

(**********************************************************************************
    COEN: FSetFastMath validation
**********************************************************************************)

AppendTo[tests, VerificationTest[
    CheckAbort[FunKit`FSetFastMath[42], "AbortTriggered"],
    "AbortTriggered",
    {FunKit`FunKit::invalidArguments},
    TestID -> "FSetFastMath with integer should abort"
]];

AppendTo[tests, VerificationTest[
    CheckAbort[FunKit`FSetFastMath["yes"], "AbortTriggered"],
    "AbortTriggered",
    {FunKit`FunKit::invalidArguments},
    TestID -> "FSetFastMath with string should abort"
]];

AppendTo[tests, VerificationTest[
    (FunKit`FSetFastMath[True]; True),
    True,
    TestID -> "FSetFastMath with True should succeed"
]];

FunKit`FSetFastMath[False];

(**********************************************************************************
    COEN: FSetMaxKernelTerms validation
**********************************************************************************)

AppendTo[tests, VerificationTest[
    CheckAbort[FunKit`FSetMaxKernelTerms[-1], "AbortTriggered"],
    "AbortTriggered",
    {FunKit`FunKit::invalidArguments},
    TestID -> "FSetMaxKernelTerms with negative value should abort"
]];

AppendTo[tests, VerificationTest[
    CheckAbort[FunKit`FSetMaxKernelTerms["not a number"], "AbortTriggered"],
    "AbortTriggered",
    {FunKit`FunKit::invalidArguments},
    TestID -> "FSetMaxKernelTerms with string should abort"
]];

AppendTo[tests, VerificationTest[
    (FunKit`FSetMaxKernelTerms[200]; True),
    True,
    TestID -> "FSetMaxKernelTerms with valid integer should succeed"
]];

FunKit`FSetMaxKernelTerms[500];

(**********************************************************************************
    COEN: FSetCodePrecision validation
**********************************************************************************)

AppendTo[tests, VerificationTest[
    CheckAbort[FunKit`FSetCodePrecision["invalid"], "AbortTriggered"],
    "AbortTriggered",
    {FunKit`FunKit::invalidArguments},
    TestID -> "FSetCodePrecision with invalid string should abort"
]];

AppendTo[tests, VerificationTest[
    CheckAbort[FunKit`FSetCodePrecision[42], "AbortTriggered"],
    "AbortTriggered",
    {FunKit`FunKit::invalidArguments},
    TestID -> "FSetCodePrecision with integer should abort"
]];

AppendTo[tests, VerificationTest[
    (FunKit`FSetCodePrecision["single"]; True),
    True,
    TestID -> "FSetCodePrecision with single should succeed"
]];

AppendTo[tests, VerificationTest[
    (FunKit`FSetCodePrecision["double"]; True),
    True,
    TestID -> "FSetCodePrecision with double should succeed"
]];

(**********************************************************************************
    COEN: CppForm basic test
**********************************************************************************)

AppendTo[tests, VerificationTest[
    Head[FunKit`CppForm[x + y]],
    String,
    TestID -> "CppForm should return a string"
]];

(**********************************************************************************
    COEN: Simplification bounds

    Every hoisted definition is simplified before it is printed, bounded in wall time
    (FSetSimplifyTimeLimit) and size (FSetSimplifyMaxLeafCount), with the unsimplified
    expression as the fallback. Four definitions take the parallel branch of
    parallelSimplify whenever subkernels are running, which checks that the bounds reach
    the subkernels.
**********************************************************************************)

AppendTo[tests, VerificationTest[
    CheckAbort[FunKit`FSetSimplifyTimeLimit[-1], "AbortTriggered"],
    "AbortTriggered",
    {FunKit`FunKit::invalidArguments},
    TestID -> "FSetSimplifyTimeLimit with negative value should abort"
]];

AppendTo[tests, VerificationTest[
    CheckAbort[FunKit`FSetSimplifyMaxLeafCount[2.5], "AbortTriggered"],
    "AbortTriggered",
    {FunKit`FunKit::invalidArguments},
    TestID -> "FSetSimplifyMaxLeafCount with non-integer should abort"
]];

AppendTo[tests, VerificationTest[
    (FunKit`FSetSimplifyTimeLimit[Infinity]; FunKit`FSetSimplifyMaxLeafCount[Infinity]; FunKit`FSetSimplifyTimeLimit[0.5]; True),
    True,
    TestID -> "Simplification bound setters accept valid values"
]];

FunKit`FSetSimplifyTimeLimit[10];

FunKit`FSetSimplifyMaxLeafCount[10000];

boundTestHeads = {fBound1, fBound2, fBound3, fBound4};

(* (zeta + j)^2 - zeta^2 - 2 j zeta simplifies to j^2 *)
boundTestExpr = Sum[boundTestHeads[[j]][(zeta + j)^2 - zeta^2 - 2 j zeta] y^j, {j, 1, 4}];

AppendTo[tests, VerificationTest[
    StringContainsQ[FunKit`CppCode[boundTestExpr], "zeta"],
    False,
    TestID -> "Definitions are simplified below the leaf ceiling"
]];

AppendTo[tests, VerificationTest[
    Module[{code},
        FunKit`FSetSimplifyMaxLeafCount[5];
        code = FunKit`CppCode[boundTestExpr];
        FunKit`FSetSimplifyMaxLeafCount[10000];
        StringCount[code, "zeta"] >= 4
    ],
    True,
    {FunKit`FunKit::unsimplified},
    TestID -> "Definitions above the leaf ceiling are emitted unsimplified"
]];

(* Nested radicals of branch energies over near-cancelling differences of squares, ~2500
   leaves each. Unbounded, Simplify takes more than a minute on expressions of this kind. *)
branchEnergy[i_, s_] := Sqrt[(q + s i k)^2 + Symbol["mass" <> ToString[i]]^2 + T^2 (2 i + 1)^2];

pathologicalSum[seed_] :=
    BlockRandom[
        Sum[
            RandomInteger[{1, 9}] / RandomInteger[{1, 9}] *
            (Sqrt[branchEnergy[i, 1] + branchEnergy[j, -1]] - Sqrt[branchEnergy[j, 1] + branchEnergy[i, -1]]) /
            ((branchEnergy[i, 1]^2 - branchEnergy[j, -1]^2) (branchEnergy[i, 1] + branchEnergy[j, 1] - Sqrt[branchEnergy[i, -1]^2 + branchEnergy[j, -1]^2])),
            {i, 1, 4}, {j, 1, 4}
        ],
        RandomSeeding -> seed
    ];

AppendTo[tests, VerificationTest[
    Module[{code},
        FunKit`FSetSimplifyTimeLimit[1];
        code = TimeConstrained[FunKit`CppCode[Sum[boundTestHeads[[j]][pathologicalSum[j]], {j, 1, 4}]], 60, $TimedOut];
        FunKit`FSetSimplifyTimeLimit[10];
        {code === $TimedOut, StringQ[code] && StringCount[code, "fBound"] >= 4}
    ],
    {False, True},
    {FunKit`FunKit::unsimplified},
    TestID -> "Simplification of pathological definitions is bounded in time"
]];

(* Subkernels simplify under the caller's $Assumptions; four expressions take the parallel
   branch whenever subkernels run. *)
AppendTo[tests, VerificationTest[
    Block[{$Assumptions = pAssumed > 0},
        FunKit`Private`parallelSimplify[{Sqrt[pAssumed^2], Sqrt[pAssumed^2] + 1, 2 Sqrt[pAssumed^2], Sqrt[pAssumed^2]^3}]
    ],
    {pAssumed, 1 + pAssumed, 2 pAssumed, pAssumed^3},
    TestID -> "parallelSimplify simplifies under the caller's $Assumptions"
]];

(**********************************************************************************
    COEN: kernel splitting through additive heads
**********************************************************************************)

AppendTo[tests, VerificationTest[
    FunKit`Private`extractSummationCore[Re[a + b + c]],
    {1, {Re[a], Re[b], Re[c]}},
    TestID -> "extractSummationCore splits a sum inside Re"
]];

AppendTo[tests, VerificationTest[
    FunKit`Private`extractSummationCore[2 x Conjugate[a + b]],
    {2 x, {Conjugate[a], Conjugate[b]}},
    TestID -> "extractSummationCore splits prefactor * Conjugate[sum]"
]];

AppendTo[tests, VerificationTest[
    FunKit`Private`extractSummationCore[g[a + b]],
    {1, {g[a + b]}},
    TestID -> "extractSummationCore does not split inside an unregistered head"
]];

AppendTo[tests, VerificationTest[
    Module[{res},
        FunKit`FSetAdditiveHeads[{Re, Im, Conjugate, g}];
        res = FunKit`Private`extractSummationCore[g[a + b]];
        FunKit`FSetAdditiveHeads[{Re, Im, Conjugate}];
        res
    ],
    {1, {g[a], g[b]}},
    TestID -> "FSetAdditiveHeads registers an inert additive head"
]];

AppendTo[tests, VerificationTest[
    CheckAbort[FunKit`FSetAdditiveHeads["Re"], "AbortTriggered"],
    "AbortTriggered",
    {FunKit`FunKit::invalidArguments},
    TestID -> "FSetAdditiveHeads with a non-list should abort"
]];

AppendTo[tests, VerificationTest[
    Block[{FunKit`Private`$codeMaxKernelTerms = 3},
        FunKit`Private`earlySplit[{}, g[a + b + c + d]]["Split"]
    ],
    False,
    {FunKit`FunKit::wrappedSum},
    TestID -> "earlySplit reports a large sum it cannot split"
]];
