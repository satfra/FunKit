tests = {};

Import[$FunKitDirectory <> "/tests/boilerplate/setups.m"];

scalarSetup = GetFunKitSetupScalar[];
yukawaSetup = GetFunKitSetupYukawa[];

(**********************************************************************************
    FResolveFDOp tests
**********************************************************************************)

(* When the term contains no FDOp, FResolveFDOp wraps it in an FEx and returns. *)

AppendTo[
    tests
    ,
    VerificationTest[
        Module[{res = FResolveFDOp[scalarSetup, FTerm[GammaN[{Phi, Phi}, {i1, i2}]]]},
            Head[res] === FEx && FreeQ[res, FDOp, Infinity]
        ]
        ,
        True
        ,
        TestID -> "FResolveFDOp: no FDOp returns FEx unchanged"
    ]
];

(* A trailing FDOp (acting on nothing to its right) gives zero. *)

AppendTo[
    tests
    ,
    VerificationTest[
        FResolveFDOp[scalarSetup, FTerm[GammaN[{Phi}, {-i1}], FDOp[Phi[i2]]]]
        ,
        FEx[]
        ,
        TestID -> "FResolveFDOp: trailing FDOp gives zero"
    ]
];

(* Product rule: derivative acting on a product of two factors produces two terms. *)

AppendTo[
    tests
    ,
    VerificationTest[
        Module[{res = FResolveFDOp[scalarSetup, FTerm[FDOp[Phi[k]], GammaN[{Phi}, {-i1}], GammaN[{Phi}, {-i2}]]]},
            FreeQ[res, FDOp, Infinity] && Length[res] === 2
        ]
        ,
        True
        ,
        TestID -> "FResolveFDOp: product rule gives two terms"
    ]
];

(* A Yukawa mixed vertex differentiated w.r.t. a bosonic field yields a 4-legged vertex.
   Field ordering is not checked — just confirm a GammaN with 4 fields appears. *)

AppendTo[
    tests
    ,
    VerificationTest[
        Module[{res = FEvaluate[FTakeDerivatives[yukawaSetup, FEx[FTerm[GammaN[{Psi, Psibar, Phi}, {i1, i2, i3}]]], {Phi[k]}]]},
            Head[res] === FEx && Not @ FreeQ[res, GammaN[{_, _, _, _}, _], Infinity]
        ]
        ,
        True
        ,
        TestID -> "FTakeDerivatives: Yukawa 3-point gives 4-point after bosonic derivative"
    ]
];

(* Passing a non-FTerm/FEx argument hits the fallback rule and aborts. *)

AppendTo[
    tests
    ,
    VerificationTest[
        CheckAbort[FResolveFDOp[scalarSetup, 42], "AbortTriggered"]
        ,
        "AbortTriggered"
        ,
        {FunKit`FunKit::invalidArguments}
        ,
        TestID -> "FResolveFDOp: invalid input type aborts"
    ]
];

(**********************************************************************************
    FResolveDerivatives tests
**********************************************************************************)

(* An expression already free of FDOp is returned as-is (wrapped in FEx). *)

AppendTo[
    tests
    ,
    VerificationTest[
        Module[{res = FResolveDerivatives[scalarSetup, FEx[FTerm[GammaN[{Phi, Phi}, {i1, i2}]]]]},
            Head[res] === FEx && FreeQ[res, FDOp, Infinity]
        ]
        ,
        True
        ,
        TestID -> "FResolveDerivatives: no FDOp passes through"
    ]
];

(* Passing a non-FTerm/FEx argument hits the fallback rule and aborts. *)

AppendTo[
    tests
    ,
    VerificationTest[
        CheckAbort[FResolveDerivatives[scalarSetup, 42], "AbortTriggered"]
        ,
        "AbortTriggered"
        ,
        {FunKit`FResolveDerivatives::argument}
        ,
        TestID -> "FResolveDerivatives: invalid argument aborts"
    ]
];

(**********************************************************************************
    FTakeDerivatives tests
**********************************************************************************)

(* A single derivative of a 2-point function produces a 3-point function. *)

AppendTo[
    tests
    ,
    VerificationTest[
        Module[{res = FEvaluate[FTakeDerivatives[scalarSetup, FEx[FTerm[GammaN[{Phi, Phi}, {i1, i2}]]], {Phi[k]}]]},
            Head[res] === FEx && Not @ FreeQ[res, GammaN[{Phi, Phi, Phi}, _], Infinity]
        ]
        ,
        True
        ,
        TestID -> "FTakeDerivatives: single derivative gives 3-point vertex"
    ]
];

(* Two derivatives of a 3-point function produce a 5-point function (each derivative adds one leg). *)

AppendTo[
    tests
    ,
    VerificationTest[
        Module[{res = FEvaluate[FTakeDerivatives[scalarSetup, FEx[FTerm[GammaN[{Phi, Phi, Phi}, {i1, i2, i3}]]], {Phi[k], Phi[l]}]]},
            Head[res] === FEx && Not @ FreeQ[res, GammaN[{Phi, Phi, Phi, Phi, Phi}, _], Infinity]
        ]
        ,
        True
        ,
        TestID -> "FTakeDerivatives: two derivatives give 5-point vertex"
    ]
];

(* A single derivative of a 1-point function produces a 2-point function. *)

AppendTo[
    tests
    ,
    VerificationTest[
        Module[{res = FEvaluate[FTakeDerivatives[scalarSetup, FEx[FTerm[GammaN[{Phi}, {-i1}]]], {Phi[k]}]]},
            Head[res] === FEx && Not @ FreeQ[res, GammaN[{Phi, Phi}, _], Infinity]
        ]
        ,
        True
        ,
        TestID -> "FTakeDerivatives: derivative of 1-point gives 2-point vertex"
    ]
];

(* After taking derivatives the result must never contain unresolved FDOp. *)

AppendTo[
    tests
    ,
    VerificationTest[
        Module[{res = FEvaluate[FTakeDerivatives[scalarSetup, FEx[FTerm[GammaN[{Phi, Phi, Phi, Phi}, {i1, i2, i3, i4}]]], {Phi[k], Phi[l], Phi[m]}]]},
            FreeQ[res, FDOp, Infinity]
        ]
        ,
        True
        ,
        TestID -> "FTakeDerivatives: result has no unresolved FDOp"
    ]
];

(**********************************************************************************
    Multi-index FDOp (user-registered correlation function — nPI scenario)
    Regression: G appearing as a field, nested-list indices.
**********************************************************************************)

FAddCorrelationFunction[G];

(* Differentiating S[{Phi,Phi},{i,j}] G[{Phi,Phi},{-i,-j}] w.r.t. G[{Phi,Phi},{g,h}].
   Result must be a well-formed FEx with no FDOp left, no G-as-field,
   no nested-list indices. *)

AppendTo[
    tests
    ,
    VerificationTest[
        Module[{res = FResolveFDOp[scalarSetup, FTerm[FDOp[G[{Phi, Phi}, {g, h}]], S[{Phi, Phi}, {i, j}], G[{Phi, Phi}, {-i, -j}]]]},
            Head[res] === FEx
                && FreeQ[res, FDOp, Infinity]
                && FreeQ[res, G[{___, G, ___}, _], Infinity]
                && FreeQ[res, _[_, {___, _List, ___}], Infinity]
                && FreeQ[res, FunKit`Private`ReduceGamma, Infinity]
                && FreeQ[res, FunKit`Private`ReduceIndices, Infinity]
                && FreeQ[res, FunKit`Private`ReduceIndicesBatch, Infinity]
        ]
        ,
        True
        ,
        TestID -> "FResolveFDOp nPI: derivative w.r.t. G is well-formed"
    ]
];

(* The gap equation of examples/ScalarTheory.nb. In the symmetric phase, the 2PI effective
   action is, up to two loops,
     Gamma = -1/2 Tr ln G + 1/2 S_ij G^ij + 1/8 S_ijkl G^ij G^kl ,
   so that dGamma/dG = 0 gives G^-1_gh = S_gh + 1/2 S_ghkl G^kl.
   The C++ engine does not support user-defined rules, so FunKit falls back to Mathematica. *)

AppendTo[
    tests
    ,
    VerificationTest[
        Module[{action, gapEquation},
            FAddCorrelationFunction[Ginv];
            FClearFDRules[];
            FAddFDRule[TrLog[G], G[{f1_, f2_}, {i1_, i2_}], Ginv[{f2, f1}, {-i2, -i1}]];
            action = FEx[
                FTerm[-1/2, TrLog[G]],
                FTerm[1/2, S[{Phi, Phi}, {-i, -j}], G[{Phi, Phi}, {i, j}]],
                FTerm[1/8, S[{Phi, Phi, Phi, Phi}, {-i, -j, -k, -l}], G[{Phi, Phi}, {i, j}], G[{Phi, Phi}, {k, l}]]
            ];
            gapEquation = Quiet[FResolveDerivatives[scalarSetup, FEx[FTerm[FDOp[G[{Phi, Phi}, {g, h}]]]] ** action], FunKit::cppFallback];
            FClearFDRules[];
            Total[List @@ gapEquation /. {
                FTerm[c_, Ginv[{Phi, Phi}, {-g, -h} | {-h, -g}]] :> c inverse,
                FTerm[c_, S[{Phi, Phi}, {-g, -h} | {-h, -g}]] :> c twoPoint,
                FTerm[c_, S[{Phi, Phi, Phi, Phi}, legs_], G[{Phi, Phi}, {a_, b_}]] /; Sort[legs] === Sort[{-g, -h, -a, -b}] :> c tadpole
            }]
        ]
        ,
        -inverse/2 + twoPoint/2 + tadpole/4
        ,
        TestID -> "FResolveDerivatives 2PI: gap equation of the scalar theory"
    ]
];

(**********************************************************************************
    Derivatives of functions of contracted terms, e.g. Log[FTerm[Phi[i], Phi[-i]]].
    The results are evaluated for a field with two components and a symmetric 2x2 matrix G,
    and compared to ordinary partial derivatives. Every FTerm, also a nested one, sums over
    its own closed indices.
**********************************************************************************)

fieldValues = {2, 3};
matrixValues = {{5, 7}, {7, 11}};

componentValue[expr_FEx, externals_] :=
    Total[Map[componentValue[#, externals]&, List @@ expr]];

componentValue[term_FTerm, externals_] :=
    Module[{factors, indices},
        factors = (List @@ term /. nested : (_FTerm | _FEx) :> componentValue[nested, externals]) /. externals;
        indices = DeleteCases[DeleteDuplicates @ Cases[Cases[factors, _Phi | _G | _\[Gamma], Infinity], _Symbol, Infinity], Phi];
        Total @ Map[
            Times @@ (factors /. Thread[indices -> #] /. {
                Phi[a_] :> fieldValues[[Abs[a]]],
                G[_, {a_, b_}] :> matrixValues[[Abs[a], Abs[b]]],
                \[Gamma][_, {a_, b_}] :> KroneckerDelta[Abs[a], Abs[b]]
            })&,
            Tuples[{1, 2}, Length[indices]]
        ]
    ];

(* The derivative for all values of the external indices, with and without simplification after each step. *)

resolvedComponents[operators_, term_, externals_] :=
    Module[{resolved},
        Table[
            FSetAutoSimplify[simplify];
            resolved = Quiet[FResolveDerivatives[scalarSetup, FEx[Join[operators, term]]], FunKit::cppFallback];
            FSetAutoSimplify[True];
            Map[componentValue[resolved, Thread[externals -> #]]&, Tuples[{1, 2}, Length[externals]]]
            ,
            {simplify, {True, False}}
        ]
    ];

fieldDerivatives[function_, order_] :=
    Map[D[function[x[1]^2 + x[2]^2], Sequence @@ x /@ #]&, Tuples[{1, 2}, order]] /. x[a_] :> fieldValues[[a]];

(* G is symmetric: the derivative w.r.t. G_gh is the average over both orders of its legs. *)

matrixDerivatives[function_, order_] :=
    Map[
        Mean[Map[D[function[m[1, 1] + m[2, 2]], Sequence @@ m @@@ #]&, Tuples[{#, Reverse[#]}& /@ Partition[#, 2]]]]&,
        Tuples[{1, 2}, 2 order]
    ] /. m[a_, b_] :> matrixValues[[a, b]];

fieldSquared[i_] := FTerm[Phi[i], Phi[-i]];
traceG[i_] := FTerm[G[{Phi, Phi}, {i, -i}]];
dPhi[g_] := FDOp[Phi[g]];
dG[g_, h_] := FDOp[G[{Phi, Phi}, {g, h}]];

Scan[
    Function[case,
        AppendTo[
            tests
            ,
            VerificationTest[
                FullSimplify[resolvedComponents[case[[2]], case[[3]], case[[4]]] - {case[[5]], case[[5]]}] // Flatten // DeleteDuplicates
                ,
                {0}
                ,
                TestID -> "Nested function: " <> case[[1]]
            ]
        ]
    ]
    ,
    {
        {"Log of phi^2, one derivative", FTerm[dPhi[g]], FTerm[Log[fieldSquared[i]]], {g}, fieldDerivatives[Log, 1]},
        {"Log of phi^2, two derivatives", FTerm[dPhi[g], dPhi[h]], FTerm[Log[fieldSquared[i]]], {g, h}, fieldDerivatives[Log, 2]},
        {"Log of phi^2, three derivatives", FTerm[dPhi[g], dPhi[h], dPhi[k]], FTerm[Log[fieldSquared[i]]], {g, h, k}, fieldDerivatives[Log, 3]},
        {"power of phi^2", FTerm[dPhi[g], dPhi[h]], FTerm[fieldSquared[i]^3], {g, h}, fieldDerivatives[#^3&, 2]},
        {"exponential of phi^2", FTerm[dPhi[g], dPhi[h]], FTerm[Exp[fieldSquared[i]]], {g, h}, fieldDerivatives[Exp, 2]},
        {"function followed by fields", FTerm[dPhi[g]], FTerm[Sin[fieldSquared[i]], Phi[j], Phi[-j]], {g}, fieldDerivatives[Sin[#] #&, 1]},
        {"index name used inside and outside", FTerm[dPhi[g]], FTerm[Sin[fieldSquared[i]], Phi[i], Phi[-i]], {g}, fieldDerivatives[Sin[#] #&, 1]},
        {"product of functions as one factor", FTerm[dPhi[g], dPhi[h]], FTerm[Log[fieldSquared[i]] Sin[fieldSquared[j]] Exp[fieldSquared[k]]], {g, h}, fieldDerivatives[Log[#] Sin[#] Exp[#]&, 2]},
        {"phi^2 in basis and exponent", FTerm[dPhi[g], dPhi[h]], FTerm[fieldSquared[i]^fieldSquared[j]], {g, h}, fieldDerivatives[#^#&, 2]},
        {"Log of a sum", FTerm[dPhi[g], dPhi[h]], FTerm[Log[FEx[FTerm[3], fieldSquared[i], FTerm[2, Phi[i], Phi[-i], Phi[j], Phi[-j]]]]], {g, h}, fieldDerivatives[Log[3 + # + 2 #^2]&, 2]},
        {"function of a function", FTerm[dPhi[g], dPhi[h]], FTerm[Log[Sin[fieldSquared[i]]]^2], {g, h}, fieldDerivatives[Log[Sin[#]]^2&, 2]},
        {"Log of Tr G, one derivative", FTerm[dG[g, h]], FTerm[-1/2, Log[traceG[i]]], {g, h}, matrixDerivatives[-Log[#]/2&, 1]},
        {"Log of Tr G, two derivatives", FTerm[dG[g, h], dG[k, l]], FTerm[Log[traceG[i]]], {g, h, k, l}, matrixDerivatives[Log, 2]},
        {"product of functions of Tr G", FTerm[dG[g, h]], FTerm[Log[traceG[i]], Log[traceG[j]]], {g, h}, matrixDerivatives[Log[#]^2&, 1]}
    }
];

(* Every summed index appears exactly twice in the result of a single step, also counting the nested FTerms. *)

Scan[
    Function[term,
        AppendTo[
            tests
            ,
            VerificationTest[
                Map[
                    Counts[Cases[Cases[List @@ #, _Phi | _G | _\[Gamma], Infinity], _Symbol, Infinity]]&,
                    List @@ FResolveFDOp[scalarSetup, term]
                ] // Map[Union @* Values @* KeyDrop[{Phi, g, h}]] // Flatten // DeleteDuplicates
                ,
                {2}
                ,
                TestID -> "Nested function: unique index names in the derivative of " <> ToString[Last[term], InputForm]
            ]
        ]
    ]
    ,
    {
        FTerm[dG[g, h], Log[traceG[i]]],
        FTerm[dPhi[g], Log[fieldSquared[i]]],
        FTerm[dPhi[g], Log[fieldSquared[i]]^2],
        FTerm[dPhi[g], fieldSquared[i]^fieldSquared[j]]
    }
];

(* Signs for Grassmann fields: (Psibar Psi)^2 Psi_k as separate factors, as one factor, and written out. *)

AppendTo[
    tests
    ,
    VerificationTest[
        Module[{derivative, writtenOut},
            derivative[term_] := Quiet[
                FResolveDerivatives[yukawaSetup, FEx[Join[FTerm[FDOp[Psi[g]], FDOp[Psibar[h]]], term]]],
                FunKit::cppFallback
            ];
            writtenOut = derivative[FTerm[Psibar[i], Psi[-i], Psibar[j], Psi[-j], Psi[k]]];
            Map[
                FSimplify[yukawaSetup, FEx[derivative[#], FTerm[-1] ** writtenOut]]&,
                {FTerm[FTerm[Psibar[i], Psi[-i]]^2, Psi[k]], FTerm[FTerm[Psibar[i], Psi[-i]]^2 Psi[k]]}
            ]
        ]
        ,
        {FEx[], FEx[]}
        ,
        TestID -> "Nested function: power of a Grassmann bilinear"
    ]
];

(* The same for B^2 Psi_k with B = S_ij Psibar^i Psi^j, as separate factors, as one factor, and written out. *)

AppendTo[
    tests
    ,
    VerificationTest[
        Module[{bilinear, derivative, writtenOut},
            bilinear[i_, j_] := FTerm[S[{Psibar, Psi}, {-i, -j}], Psibar[i], Psi[j]];
            derivative[term_] := Quiet[
                FResolveDerivatives[yukawaSetup, FEx[Join[FTerm[FDOp[Psi[g]], FDOp[Psibar[h]]], term]]],
                FunKit::cppFallback
            ];
            writtenOut = derivative[Join[bilinear[i, j], bilinear[k, l], FTerm[Psi[m]]]];
            {
                Length[writtenOut] > 0,
                FSimplify[yukawaSetup, FEx[derivative[FTerm[bilinear[i, j]^2, Psi[m]]], FTerm[-1] ** writtenOut]],
                FSimplify[yukawaSetup, FEx[derivative[FTerm[bilinear[i, j]^2 Psi[m]]], FTerm[-1] ** writtenOut]]
            }
        ]
        ,
        {True, FEx[], FEx[]}
        ,
        TestID -> "Nested function: power of a Grassmann bilinear with a tensor"
    ]
];

(**********************************************************************************
    Multi-leg dF parity (Yukawa + G) — regression for malformed FMinus
    factors emitted by the product-rule loop in FResolveFDOpInternal.

    For dF = head[{f_1,..,f_n},{i_1,..,i_n}] commuted past an object with
    leg (f_p, i_p), the sign is (-1)^(parity(dF)*parity(f_p))
    = Product_l CommuteSign(f_l, f_p). The fix emits one FMinus per
    (leg-of-dF, pair) combination; for single-leg dF this reduces to the
    pre-existing single-FMinus-per-pair behaviour.
**********************************************************************************)

(* (a) Well-formedness for mixed-leg G in Yukawa setup. *)

AppendTo[
    tests
    ,
    VerificationTest[
        Module[{res = FResolveFDOp[yukawaSetup, FTerm[FDOp[G[{Phi, Psi}, {g, h}]], Psi[k], G[{Phi, Psi}, {i, j}]]]},
            Head[res] === FEx
                && FreeQ[res, FDOp, Infinity]
                && FreeQ[res, FMinus[{_List, _}, _], Infinity]
                && FreeQ[res, FMinus[{_, _List}, _], Infinity]
                && FreeQ[res, _[_, {___, _List, ___}], Infinity]
                && FreeQ[res, FMinus, Infinity]
        ]
        ,
        True
        ,
        TestID -> "FResolveFDOp Yukawa G: mixed-leg G is well-formed, no leftover FMinus"
    ]
];

(* (b) Single-leg G written in multi-leg form: dF = G[{Psi},{g}] is
   Grassmann-odd. Commuting past Psi[k] picks up CommuteSign(Psi,Psi) = -1. *)

AppendTo[
    tests
    ,
    VerificationTest[
        Module[{res = FResolveFDOp[yukawaSetup, FTerm[FDOp[G[{Psi}, {g}]], Psi[k], G[{Psi}, {i}]]]},
            Not @ FreeQ[res, FTerm[___, -1, ___], Infinity] || Not @ FreeQ[res, -1 * _FTerm, Infinity]
        ]
        ,
        True
        ,
        TestID -> "FResolveFDOp Yukawa G: single-leg G[{Psi},{g}] past Psi gives -1"
    ]
];

(* (c) Bosonic 2-leg G[{Phi,Phi},...] is Grassmann-even (0+0=0).
   Commuting past Psi[k] gives +1 — no spurious -1 factor. *)

AppendTo[
    tests
    ,
    VerificationTest[
        Module[{res = FResolveFDOp[yukawaSetup, FTerm[FDOp[G[{Phi, Phi}, {g, h}]], Psi[k], G[{Phi, Phi}, {i, j}]]]},
            Head[res] === FEx
                && FreeQ[res, FDOp, Infinity]
                && FreeQ[res, FMinus, Infinity]
                && FreeQ[res, FTerm[___, -1, ___], Infinity]
        ]
        ,
        True
        ,
        TestID -> "FResolveFDOp Yukawa G: bosonic 2-leg G past Psi gives +1 (no -1 factor)"
    ]
];

(* (d) Mixed-leg G[{Phi,Psi},...] is Grassmann-odd (0+1=1).
   Commuting past Psi[k] gives (+1)*(-1) = -1. *)

AppendTo[
    tests
    ,
    VerificationTest[
        Module[{res = FResolveFDOp[yukawaSetup, FTerm[FDOp[G[{Phi, Psi}, {g, h}]], Psi[k], G[{Phi, Psi}, {i, j}]]]},
            Not @ FreeQ[res, FTerm[___, -1, ___], Infinity] || Not @ FreeQ[res, -1 * _FTerm, Infinity]
        ]
        ,
        True
        ,
        TestID -> "FResolveFDOp Yukawa G: mixed-leg G past Psi gives -1"
    ]
];

(* (e) Both-Grassmann 2-leg G[{Psi,Psibar},...] is Grassmann-even (1+1=0).
   Commuting past Psi[k] gives (-1)*(-1) = +1.
   Pre-fix: malformed FMinus survives, FreeQ[res, FMinus, Infinity] FAILs.
   Post-fix: two well-formed factors whose product reduces to +1.
   The term with exchanged legs has a -1, but its metrics are zero. *)

AppendTo[
    tests
    ,
    VerificationTest[
        Module[{res = FResolveFDOp[yukawaSetup, FTerm[FDOp[G[{Psi, Psibar}, {g, h}]], Psi[k], G[{Psi, Psibar}, {i, j}]]]},
            Head[res] === FEx
                && FreeQ[res, FDOp, Infinity]
                && FreeQ[res, FMinus, Infinity]
                && MemberQ[res, FTerm[Psi[k], \[Gamma][{Psi, Psi}, _] \[Gamma][{Psibar, Psibar}, _]]]
        ]
        ,
        True
        ,
        TestID -> "FResolveFDOp Yukawa G: both-Grassmann 2-leg G past Psi gives +1"
    ]
];

(**********************************************************************************
    Derivatives w.r.t. two-point objects with Grassmann legs. With R_{ba} = (-1)^{ab} R_{ab},
    the derivative of 1/2 G^{ab} R_{ab} w.r.t. R_{ab} is Sym_{ab} G^{ab}, and w.r.t. G^{ab} it is Sym_{ab} R_{ab}.
**********************************************************************************)

regulatorSetup = MapAt[Append[#, R -> {{Phi, Phi}, {Psi, Psibar}}]&, yukawaSetup, Key["Truncation"]];

regulatorTrace = FTerm[1/2, Propagator[{AnyField, AnyField}, {a, b}], R[{AnyField, AnyField}, {-a, -b}]];

(* The embedded multi-leg FDOp runs through the Mathematica implementation under either backend, see above. *)

differenceFrom[expected_, dF_] :=
    Quiet[
        FSimplify[regulatorSetup,
            FEx[FTruncate[regulatorSetup, FResolveDerivatives[regulatorSetup, FTerm[FDOp[dF]] ** regulatorTrace]], FTerm[-1] ** expected]
        ],
        FunKit::cppFallback
    ];

AppendTo[
    tests
    ,
    VerificationTest[
        differenceFrom[FTerm[1/2, Propagator[{Phi, Phi}, {i1, i2}]], R[{Phi, Phi}, {-i1, -i2}]]
        ,
        FEx[]
        ,
        TestID -> "Derivative w.r.t. R: two bosonic legs"
    ]
];

AppendTo[
    tests
    ,
    VerificationTest[
        differenceFrom[FTerm[Propagator[{Psi, Psibar}, {i1, i2}]], R[{Psi, Psibar}, {-i1, -i2}]]
        ,
        FEx[]
        ,
        TestID -> "Derivative w.r.t. R: legs {Psi, Psibar}"
    ]
];

AppendTo[
    tests
    ,
    VerificationTest[
        differenceFrom[FTerm[Propagator[{Psibar, Psi}, {i1, i2}]], R[{Psibar, Psi}, {-i1, -i2}]]
        ,
        FEx[]
        ,
        TestID -> "Derivative w.r.t. R: legs {Psibar, Psi}"
    ]
];

AppendTo[
    tests
    ,
    VerificationTest[
        differenceFrom[FTerm[R[{Psi, Psibar}, {-i1, -i2}]], Propagator[{Psi, Psibar}, {i1, i2}]]
        ,
        FEx[]
        ,
        TestID -> "Derivative w.r.t. G: legs {Psi, Psibar}"
    ]
];

$userCorrelationFunctions = DeleteCases[$userCorrelationFunctions, G];
$CorrelationFunctions    = Join[{Propagator, GammaN}, $userCorrelationFunctions];
