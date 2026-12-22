tests = {};

Import[$FunKitDirectory <> "/tests/boilerplate/setups.m"];

(**********************************************************************************
    c>ag>g
**********************************************************************************)

AppendTo[
    tests
    ,
    VerificationTest[
        Module[{yFunKitSetup},
            FSetCanonicalOrdering["c>ag>g"];
            yFunKitSetup = GetFunKitSetupYukawa[];
            FunKit`Private`GetOrder[yFunKitSetup, {Psi, Psibar}]
        ]
        ,
        {-1, {2, 1}}
        ,
        TestID -> "GetOrder {Psi, Psibar}"
    ]
];

AppendTo[
    tests
    ,
    VerificationTest[
        Module[{yFunKitSetup},
            FSetCanonicalOrdering["c>ag>g"];
            yFunKitSetup = GetFunKitSetupYukawa[];
            FunKit`Private`GetOrder[yFunKitSetup, {Psibar, Psi}]
        ]
        ,
        {1, {1, 2}}
        ,
        TestID -> "GetOrder {Psibar, Psi}"
    ]
];

AppendTo[
    tests
    ,
    VerificationTest[
        Module[{yFunKitSetup},
            FSetCanonicalOrdering["c>ag>g"];
            yFunKitSetup = GetFunKitSetupYukawa[];
            FunKit`Private`GetOrder[yFunKitSetup, {Psi, Psibar, Phi}]
        ]
        ,
        {-1, {3, 2, 1}}
        ,
        TestID -> "GetOrder {Psi, Psibar, Phi}"
    ]
];

AppendTo[
    tests
    ,
    VerificationTest[
        Module[{yFunKitSetup},
            FSetCanonicalOrdering["c>ag>g"];
            yFunKitSetup = GetFunKitSetupYukawa[];
            FunKit`Private`GetOrder[yFunKitSetup, {Psi, Psibar, Psi, Psibar, Phi}]
        ]
        ,
        {-1, {5, 2, 4, 1, 3}}
        ,
        TestID -> "GetOrder {Psi, Psibar, Psi, Psibar, Phi}"
    ]
];

AppendTo[
    tests
    ,
    VerificationTest[
        Module[{yFunKitSetup},
            FSetCanonicalOrdering["c>ag>g"];
            yFunKitSetup = GetFunKitSetupYukawa[];
            FunKit`Private`OrderObject[yFunKitSetup, GammaN[{Psibar, Psi}, {i1, i2}]]
        ]
        ,
        GammaN[{Psibar, Psi}, {i1, i2}]
        ,
        TestID -> "OrderObject Gamma[{Psibar, Psi}, {i1, i2}]"
    ]
];

AppendTo[
    tests
    ,
    VerificationTest[
        Module[{yFunKitSetup},
            FSetCanonicalOrdering["c>ag>g"];
            yFunKitSetup = GetFunKitSetupYukawa[];
            FunKit`Private`OrderObject[yFunKitSetup, GammaN[{Psi, Psibar}, {i1, i2}]]
        ]
        ,
        -GammaN[{Psibar, Psi}, {i2, i1}]
        ,
        TestID -> "OrderObject Gamma[{Psi, Psibar}, {i1, i2}]"
    ]
];

AppendTo[
    tests
    ,
    VerificationTest[
        Module[{yFunKitSetup},
            FSetCanonicalOrdering["c>ag>g"];
            yFunKitSetup = GetFunKitSetupYukawa[];
            FunKit`Private`OrderObject[yFunKitSetup, GammaN[{Psi, Psibar, Psi, Psibar, Phi}, {i1, i2, i3, i4, i5}]]
        ]
        ,
        -GammaN[{Phi, Psibar, Psibar, Psi, Psi}, {i5, i4, i2, i3, i1}]
        ,
        TestID -> "OrderObject Gamma[{Psi, Psibar, Psi, Psibar, Phi}, {i1, i2, i3, i4, i5}]"
    ]
];

(**********************************************************************************
    Propagators with equal fields: ordered by index, idempotently
**********************************************************************************)

AppendTo[
    tests
    ,
    VerificationTest[
        Module[{yFunKitSetup},
            FSetCanonicalOrdering["c>ag>g"];
            yFunKitSetup = GetFunKitSetupYukawa[];
            FunKit`Private`OrderObject[yFunKitSetup, #]& /@ {Propagator[{Phi, Phi}, {i1, i2}], Propagator[{Phi, Phi}, {i2, i1}]}
        ]
        ,
        {Propagator[{Phi, Phi}, {i1, i2}], Propagator[{Phi, Phi}, {i1, i2}]}
        ,
        TestID -> "OrderObject Propagator[{Phi, Phi}, ...] orders by index"
    ]
];

AppendTo[
    tests
    ,
    VerificationTest[
        Module[{yFunKitSetup},
            FSetCanonicalOrdering["c>ag>g"];
            yFunKitSetup = GetFunKitSetupYukawa[];
            FunKit`Private`OrderObject[yFunKitSetup, #]& /@ {Propagator[{Psi, Psi}, {i1, i2}], Propagator[{Psi, Psi}, {i2, i1}]}
        ]
        ,
        {Propagator[{Psi, Psi}, {i1, i2}], -Propagator[{Psi, Psi}, {i1, i2}]}
        ,
        TestID -> "OrderObject Propagator[{Psi, Psi}, ...] orders by index, with the Grassmann sign"
    ]
];

AppendTo[
    tests
    ,
    VerificationTest[
        Module[{yFunKitSetup, once},
            FSetCanonicalOrdering["c>ag>g"];
            yFunKitSetup = GetFunKitSetupYukawa[];
            once = FunKit`Private`OrderFields[yFunKitSetup, FTerm[Propagator[{Phi, Phi}, {ci2, ci1}], Propagator[{Psi, Psibar}, {ci3, ci4}], GammaN[{Phi, Phi, Psibar, Psi}, {-ci1, -ci2, -ci4, -ci3}]]];
            FunKit`Private`OrderFields[yFunKitSetup, once] === once
        ]
        ,
        True
        ,
        TestID -> "OrderFields is idempotent"
    ]
];

AppendTo[
    tests
    ,
    VerificationTest[
        Module[{yFunKitSetup},
            FSetCanonicalOrdering["c>ag>g"];
            yFunKitSetup = GetFunKitSetupYukawa[];
            FunKit`Private`GetOrder[yFunKitSetup, #, True]& /@ {{Phi, Phi}, {Psi, Psi}}
        ]
        ,
        {{1, {1, 2}}, {1, {1, 2}}}
        ,
        TestID -> "GetOrder for a propagator leaves equal fields in place"
    ]
];
