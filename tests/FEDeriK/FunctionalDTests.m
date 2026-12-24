tests = {};

Import[$FunKitDirectory <> "/tests/boilerplate/setups.m"];

(**********************************************************************************
    FunctionalD Basic Tests
**********************************************************************************)

(* Test basic functional derivative rules *)

testSetup = GetFunKitSetupScalar[];

(* Basic field derivative *)

AppendTo[tests, VerificationTest[FunKit`Private`FunctionalD[testSetup, Phi[i], Phi[j]], \[Gamma][{Phi, Phi}, {-j, i}], TestID -> "Basic functional derivative"]];

(* AnyField derivative *)

AppendTo[tests, VerificationTest[FunKit`Private`FunctionalD[testSetup, AnyField[i], Phi[j]], \[Gamma][{Phi, AnyField}, {-j, i}], TestID -> "AnyField functional derivative"]];

(* Derivative of field without indices (should be zero) *)

AppendTo[tests, VerificationTest[FunKit`Private`FunctionalD[testSetup, Phi, Phi[j]], 0, TestID -> "Derivative of field without indices"]];

(**********************************************************************************
    Correlation Function Derivatives  
**********************************************************************************)

(* GammaN derivative *)

AppendTo[tests, VerificationTest[FunKit`Private`FunctionalD[testSetup, GammaN[{a, b}, {i, j}], Phi[k]], GammaN[{Phi, a, b}, {-k, i, j}], TestID -> "GammaN derivative"]];

(**********************************************************************************
    Chain Rule Tests
**********************************************************************************)

(* Division rule *)

(* Times rule with multiple factors *)

(**********************************************************************************
    Power Rule Tests
**********************************************************************************)

(* Power of FTerm *)

(* Power with FTerm exponent *)

(**********************************************************************************
    FEx Derivative Error Tests
**********************************************************************************)

(* Test that FunctionalD fails appropriately for FEx *)

AppendTo[tests, VerificationTest[CheckAbort[FunKit`Private`FunctionalD[testSetup, FEx[a], Phi[i]], "AbortTriggered"], "AbortTriggered", {FunKit`Private`FunctionalD::malformed}, TestID -> "FunctionalD of FEx should abort"]];

(**********************************************************************************
    User-Defined Rules Tests
**********************************************************************************)

(* Each test starts without rules and leaves none behind. *)

SetAttributes[withFDRules, HoldAll];

withFDRules[rules_, expr_] :=
    Module[{result},
        FClearFDRules[];
        rules;
        result = expr;
        FClearFDRules[];
        result
    ];

resolveDerivative[term___] :=
    Quiet[FResolveDerivatives[testSetup, FEx[FTerm[term]]], FunKit::cppFallback];

AppendTo[tests, VerificationTest[
    withFDRules[
        FAddFDRule[customFunc[x_], Phi[y_], customResult[y, x]],
        {
            FunKit`Private`FunctionalD[testSetup, customFunc[i], Phi[j]],
            resolveDerivative[FDOp[Phi[j]], customFunc[i]]
        }
    ],
    {customResult[j, i], FEx[FTerm[customResult[j, i]]]},
    TestID -> "Custom derivative rule: field appears only as head"
]];

AppendTo[tests, VerificationTest[
    withFDRules[
        FAddFDRule[myObj[{Phi, Phi}, {i_, j_}], Phi[k_], customResult[{k, i, j}]],
        resolveDerivative[FDOp[Phi[c]], myObj[{Phi, Phi}, {a, b}]]
    ],
    FEx[FTerm[customResult[{c, a, b}]]],
    TestID -> "Custom derivative rule: object with field indices"
]];

AppendTo[tests, VerificationTest[
    withFDRules[
        FAddFDRule[customSymbol, Phi[y_], customResult[y]],
        resolveDerivative[FDOp[Phi[j]], customSymbol]
    ],
    FEx[FTerm[customResult[j]]],
    TestID -> "Custom derivative rule: object without arguments"
]];

AppendTo[tests, VerificationTest[
    withFDRules[
        FAddFDRule[GammaN[{Phi, Phi}, {i_, j_}], Phi[k_], customResult[k, i, j]],
        {
            resolveDerivative[FDOp[Phi[c]], GammaN[{Phi, Phi}, {a, b}]],
            FreeQ[resolveDerivative[FDOp[Phi[d]], GammaN[{Phi, Phi, Phi}, {a, b, c}]], customResult]
        }
    ],
    {FEx[FTerm[customResult[c, a, b]]], True},
    TestID -> "Custom derivative rule: takes precedence over the built-in rule"
]];

AppendTo[tests, VerificationTest[
    withFDRules[
        FAddFDRule[customFunc[Phi], Psi[y_], customResult[y]],
        {resolveDerivative[FDOp[Phi[j]], Phi[i]], resolveDerivative[FDOp[Psi[j]], customFunc[Phi]]}
    ],
    {resolveDerivative[FDOp[Phi[j]], Phi[i]], FEx[FTerm[customResult[j]]]},
    TestID -> "Custom derivative rule: only used for the field it was defined for"
]];

(**********************************************************************************
    SymmetricDerivative Tests
**********************************************************************************)

(* Test symmetric derivative with matching field counts *)

AppendTo[tests, VerificationTest[Head[FunKit`Private`SymmetricDerivative[{Phi, Psi}, {i, j}, {Phi, Psi}, {k, l}]], Times, TestID -> "SymmetricDerivative with matching fields"]];

(* Test that SymmetricDerivative fails with mismatched field counts *)

AppendTo[tests, VerificationTest[CheckAbort[FunKit`Private`SymmetricDerivative[{Phi}, {i}, {Phi, Psi}, {j, k}], "AbortTriggered"], "AbortTriggered", {FunKit`Private`SymmetricDerivative::malformed}, TestID -> "SymmetricDerivative with mismatched fields should abort"]];

(* Every permutation of the legs carries the sign of reordering them: for three identical Grassmann legs the sum is the
   determinant of the single-leg metrics, for three bosonic legs it is the permanent. *)

symmetricDerivativeOf[f_, commuteSign_] :=
    FunKit`Private`SymmetricDerivative[{f, f, f}, {i1, i2, i3}, {f, f, f}, {j1, j2, j3}] /.
        {_FMinus -> commuteSign, _SymmetryFactor -> 1, \[Gamma][_, {i_, -j_}] :> delta[i, j]};

deltaMatrix = Outer[delta, {i1, i2, i3}, {j1, j2, j3}];

AppendTo[tests, VerificationTest[Expand[symmetricDerivativeOf[Psi, -1] - Det[deltaMatrix]], 0, TestID -> "SymmetricDerivative: antisymmetric in Grassmann legs"]];

AppendTo[tests, VerificationTest[Expand[symmetricDerivativeOf[Phi, 1] - Permanent[deltaMatrix]], 0, TestID -> "SymmetricDerivative: symmetric in bosonic legs"]];

(**********************************************************************************
    Multi-Index Functional Derivatives
**********************************************************************************)

yukawaSetup = GetFunKitSetupYukawa[];

(* Test derivative with list indices *)

multiIndexResult = FunKit`Private`FunctionalD[yukawaSetup, GammaN[{Phi, Psi}, {i, j}], GammaN[{Phi, Psibar}, {k, l}]];

AppendTo[tests, VerificationTest[Head[multiIndexResult], Times, TestID -> "Multi-index functional derivative"]];

(**********************************************************************************
    Multi-Index Cross-Correlation Derivatives (regression: G appearing as a field)
**********************************************************************************)

FAddCorrelationFunction[G];

(* Cross-correlation derivatives: different correlation functions are independent in nPI *)

AppendTo[tests, VerificationTest[FunKit`Private`FunctionalD[testSetup, GammaN[{Phi, Phi}, {i, j}], G[{Phi, Phi}, {g, h}]], 0, TestID -> "FunctionalD multi-index: D[GammaN, G] is zero"]];

AppendTo[tests, VerificationTest[FunKit`Private`FunctionalD[testSetup, S[{Phi, Phi}, {i, j}], G[{Phi, Phi}, {g, h}]], 0, TestID -> "FunctionalD multi-index: D[S, G] is zero"]];

AppendTo[tests, VerificationTest[FunKit`Private`FunctionalD[testSetup, Phi[k], G[{Phi, Phi}, {g, h}]], 0, TestID -> "FunctionalD multi-index: D[Phi[k], G] is zero"]];

(* Same-head shape check: catches the bug regression directly *)

AppendTo[tests, VerificationTest[
    Module[{r = FunKit`Private`FunctionalD[testSetup, G[{Phi, Phi}, {i, j}], G[{Phi, Phi}, {g, h}]]},
        FreeQ[r, G[{___, G, ___}, _], Infinity] && FreeQ[r, _[_, {___, _List, ___}], Infinity]
    ],
    True,
    TestID -> "FunctionalD multi-index: D[G,G] result is well-formed"
]];

(* Cleanup: keep file idempotent *)

$userCorrelationFunctions = DeleteCases[$userCorrelationFunctions, G];
$CorrelationFunctions    = Join[{Propagator, GammaN}, $userCorrelationFunctions];

(**********************************************************************************
    Nested Function Tests
**********************************************************************************)

(* Test derivative of function applied to FTerm *)

AppendTo[tests, VerificationTest[
    MatchQ[
        resolveDerivative[FDOp[Phi[i]], f[FTerm[Phi[a], Phi[-a]]]],
        FEx[FTerm[2 f'[FTerm[Phi[b_], Phi[-b_]]], Phi[-i]]] /; b =!= i
    ],
    True,
    TestID -> "Derivative of function applied to FTerm"
]];

(* Several objects in one factor. The order of commuting factors depends on the backend. *)

AppendTo[tests, VerificationTest[
    Map[Sort, {resolveDerivative[FDOp[Phi[k]], m Phi[i] Phi[j]], resolveDerivative[FDOp[Phi[k]], Phi[i] / m]}, {2}],
    Map[
        Sort,
        {
            FEx[FTerm[m, \[Gamma][{Phi, Phi}, {-k, i}], Phi[j]], FTerm[m, \[Gamma][{Phi, Phi}, {-k, j}], Phi[i]]],
            FEx[FTerm[1 / m, \[Gamma][{Phi, Phi}, {-k, i}]]]
        },
        {2}
    ],
    TestID -> "Derivative of a factor with several objects"
]];

(* A derivative w.r.t. a Grassmann field changes its sign at Psi, also if Psi is multiplied with a constant. *)

AppendTo[tests, VerificationTest[
    FResolveDerivatives[GetFunKitSetupYukawa[], FEx[FTerm[FDOp[Psibar[k]], m Psi[i], Psibar[j]]], "Backend" -> "Mathematica"],
    FEx[FTerm[-1, m Psi[i], \[Gamma][{Psibar, Psibar}, {-k, j}]]],
    TestID -> "Grassmann sign at a factor with a constant"
]];

(* Test derivative with respect to multiple fields *)

multiFieldResult = FunKit`Private`FunctionalD[testSetup, Phi[i] * Phi[j], Phi[k], Phi[l]];

AppendTo[tests, VerificationTest[multiFieldResult =!= Undefined, True, TestID -> "Multi-field functional derivative"]];

(**********************************************************************************
    Source fields in functional derivatives
**********************************************************************************)

srcSetup = GetFunKitSetupWithSources[];

(* Taking a functional derivative w.r.t. a source field should work *)

AppendTo[tests, VerificationTest[FunKit`Private`FunctionalD[srcSetup, J[i1], J[i2]], \[Gamma][{J, J}, {-i2, i1}], TestID -> "FunctionalD source: derivative of J w.r.t. J"]];

AppendTo[tests, VerificationTest[FunKit`Private`FunctionalD[srcSetup, AnyField[i1], J[i2]], \[Gamma][{J, AnyField}, {-i2, i1}], TestID -> "FunctionalD source: derivative of AnyField w.r.t. J"]];

(**********************************************************************************
    Edge Cases and Error Handling
**********************************************************************************)

(* Test with empty arguments *)

AppendTo[tests, VerificationTest[FunKit`Private`FunctionalD[testSetup, 1, Phi[i]], 0, TestID -> "Derivative of constant"]];

(* Test linearity *)

linearResult1 = FunKit`Private`FunctionalD[testSetup, a * Phi[i] + b * Phi[j], Phi[k]];

linearResult2 = a * FunKit`Private`FunctionalD[testSetup, Phi[i], Phi[k]] + b * FunKit`Private`FunctionalD[testSetup, Phi[j], Phi[k]];

AppendTo[tests, VerificationTest[linearResult1, linearResult2, TestID -> "Functional derivative linearity"]];
