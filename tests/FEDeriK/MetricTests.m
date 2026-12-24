tests = {};

Import[$FunKitDirectory <> "/tests/boilerplate/setups.m"];

(**********************************************************************************
    FMinus Tests
**********************************************************************************)

AppendTo[
    tests
    ,
    VerificationTest[
        Module[{ySet = GetFunKitSetupYukawa[]},
            FunKit`Private`ReduceIndices[ySet, FTerm[FMinus[{Phi, Psi}, {i1, i2}]]]
        ]
        ,
        FTerm[]
        ,
        TestID -> "FMinus basic test 1"
    ]
];

AppendTo[
    tests
    ,
    VerificationTest[
        Module[{ySet = GetFunKitSetupYukawa[]},
            FunKit`Private`ReduceIndices[ySet, FTerm[FMinus[{Phi, Phi}, {i1, i2}]]]
        ]
        ,
        FTerm[] (* = 1*)
        ,
        TestID -> "FMinus basic test 2"
    ]
];

AppendTo[
    tests
    ,
    VerificationTest[
        Module[{ySet = GetFunKitSetupYukawa[]},
            FunKit`Private`ReduceIndices[ySet, FTerm[FMinus[{Psi, Psibar}, {i1, i2}]]]
        ]
        ,
        FTerm[-1]
        ,
        TestID -> "FMinus basic test 3"
    ]
];

AppendTo[
    tests
    ,
    VerificationTest[
        Module[{ySet = GetFunKitSetupYukawa[]},
            FunKit`Private`ReduceIndices[ySet, FTerm[FMinus[{Psi, Psi}, {i1, i2}]]]
        ]
        ,
        FTerm[-1]
        ,
        TestID -> "FMinus basic test 4"
    ]
];

(**********************************************************************************
    Metric Tests

    Convention: \[Gamma]^{Psibar Psi} = \[Gamma]_{Psibar Psi} = +1 (antifield first),
    cf. GrassOrder in FEDeriK/Metric.m.
**********************************************************************************)

AppendTo[
    tests
    ,
    VerificationTest[
        Module[{ySet = GetFunKitSetupYukawa[]},
            FunKit`Private`ReduceIndices[ySet, FTerm[AnyField[-i1], \[Gamma][{Psi, Psi}, {i1, i2}], AnyField[-i2]]]
        ]
        ,
        FTerm[0]
        ,
        TestID -> "Metric test {Psi, Psi}"
    ]
];

AppendTo[
    tests
    ,
    VerificationTest[
        Module[{ySet = GetFunKitSetupYukawa[]},
            FunKit`Private`ReduceIndices[ySet, FTerm[AnyField[-i1], \[Gamma][{Psi, Psibar}, {i1, i2}], AnyField[-i2]]]
        ]
        ,
        FTerm[-1, AnyField[i2], AnyField[-i2]]
        ,
        TestID -> "Metric test {Psi, Psibar}"
    ]
];

AppendTo[
    tests
    ,
    VerificationTest[
        Module[{ySet = GetFunKitSetupYukawa[]},
            FunKit`Private`ReduceIndices[ySet, FTerm[AnyField[-i1], \[Gamma][{Psibar, Psibar}, {i1, i2}], AnyField[-i2]]]
        ]
        ,
        FTerm[0]
        ,
        TestID -> "Metric test {Psibar, Psibar}"
    ]
];

AppendTo[
    tests
    ,
    VerificationTest[
        Module[{ySet = GetFunKitSetupYukawa[]},
            FunKit`Private`ReduceIndices[ySet, FTerm[AnyField[-i1], \[Gamma][{Psibar, Psi}, {i1, i2}], AnyField[-i2]]]
        ]
        ,
        FTerm[AnyField[i2], AnyField[-i2]]
        ,
        TestID -> "Metric test {Psibar, Psi}"
    ]
];

(**********************************************************************************
    Products of metrics
**********************************************************************************)

AppendTo[
    tests
    ,
    VerificationTest[
        Module[{setup = GetFunKitSetupScalar[], g},
            g[i_, j_] := \[Gamma][{Phi, Phi}, {i, j}];
            Map[
                FunKit`Private`ReduceIndices[setup, #]&,
                {
                    FTerm[Phi[i1], g[-i1, -i2], g[-i3, i2]],
                    FTerm[g[-i3, i2], g[-i1, -i2], Phi[i1]],
                    FTerm[Phi[i1], g[-i1, i2], g[-i2, -i3], g[i3, i4]],
                    FTerm[S[{Phi, Phi}, {i1, i2}], g[-i1, -i3], g[i3, i5], g[-i2, i4], g[-i4, i6]]
                }
            ]
        ]
        ,
        {FTerm[Phi[-i3]], FTerm[Phi[-i3]], FTerm[Phi[i4]], FTerm[S[{Phi, Phi}, {i5, i6}]]}
        ,
        TestID -> "Chain of metrics keeps the open index"
    ]
];

AppendTo[
    tests
    ,
    VerificationTest[
        FunKit`Private`ReduceIndices[
            GetFunKitSetupScalar[],
            FTerm[\[Gamma][{Phi, Phi}, {-i1, -i2}], \[Gamma][{Phi, Phi}, {-i3, i4}], S[{Phi, Phi}, {i3, i5}]]
        ]
        ,
        FTerm[\[Gamma][{Phi, Phi}, {-i1, -i2}], S[{Phi, Phi}, {i4, i5}]]
        ,
        TestID -> "Metric with two open indices next to a contracted one"
    ]
];

(* gamma(f1, f) gamma(f, f2), summed over the index of f: all fields, index positions and leg orders. *)

AppendTo[
    tests
    ,
    VerificationTest[
        Module[{setup = GetFunKitSetupYukawa[], value, products},
            value[\[Gamma][{f1_, f2_}, {i_, j_}]] :=
                FunKit`Private`metric[setup, If[FunKit`Private`isNeg[i], -f1, f1], If[FunKit`Private`isNeg[j], -f2, f2]];
            products =
                Flatten[
                    Table[
                        {order1 @ \[Gamma][{f1, f}, {s1 i1, s i2}], order2 @ \[Gamma][{f, f2}, {-s i2, s2 i3}]},
                        {f1, {Phi, Psi, Psibar}}, {f, {Phi, Psi, Psibar}}, {f2, {Phi, Psi, Psibar}}, {s1, {1, -1}}, {s, {1, -1}}, {s2, {1, -1}},
                        {order1, {Identity, Map[Reverse, #]&}}, {order2, {Identity, Map[Reverse, #]&}}
                    ],
                    7
                ];
            products = Partition[Flatten[products], 2];
            {
                Length[products],
                Count[Times @@@ Map[value, products, {2}], Except[0]] > 0,
                Select[
                    products,
                    Function[pair,
                        Times @@ (List @@ FunKit`Private`ReduceIndices[setup, FTerm @@ pair] /. g_\[Gamma] :> value[g]) =!= Times @@ (value /@ pair)
                    ]
                ]
            }
        ]
        ,
        {864, True, {}}
        ,
        TestID -> "Product of two metrics: components"
    ]
];
