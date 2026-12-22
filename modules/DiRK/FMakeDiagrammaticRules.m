(**********************************************************************************
    FMakeDiagrammaticRules.m -- Generates diagrammatic Feynman rules from setup

    Public API:
      FMakeDiagrammaticRules     -- Converts Feynman rules in setup to diagrammatic
                                    replacement rules with tensor bases and dressings
**********************************************************************************)

Options[FMakeDiagrammaticRules] = {"DerivePropagators" -> True};

FMakeDiagrammaticRules::noFeynmanRules = "The setup does not contain a \"FeynmanRules\" key.";

FMakeDiagrammaticRules[setup_, OptionsPattern[]] :=
    Module[{ruleList, truncationList, idx, jdx, kdx, minusRule, object, fieldContent, rule, dress, minusBasis, subset = All, orderOrig, orderBasis, basisFields, newBasisName, propMom, annotations, indSyms},
        AssertFSetup[setup];
        If[Not @ KeyExistsQ[setup, "FeynmanRules"],
            Message[FMakeDiagrammaticRules::noFeynmanRules];
            Abort[]
        ];
        ruleList = {};
        truncationList = Normal[setup["FeynmanRules"]];
        For[idx = 1, idx <= Length[truncationList], idx++,
            object = truncationList[[idx, 1]];
            FunKitDebug[1, "Creating diagrammatic rule for ", object];
            For[jdx = 1, jdx <= Length[truncationList[[idx, 2]]], jdx++,
                rule = Values[truncationList[[idx, 2, jdx]]];
                FunKitDebug[1, "  Creating diagrammatic rule for ", rule];
                (*Check what the subset of the original basis is*)
                If[Head[rule] === List,
                    annotations = Select[rule, Head[#] === Rule&];
                    rule = Select[rule, Head[#] =!= Rule&];
                    If[Length[rule] < 2,
                        subset = Range[TensorBases`TBGetBasisSize[makePosIdx[rule[[1]]]]];
                        ,
                        subset = Flatten[{rule[[2 ;; ]]}];
                    ];
                    rule = rule[[1]];
                    ,
                    annotations = {};
                    subset = Range[TensorBases`TBGetBasisSize[makePosIdx[rule]]];
                ];
                minusRule =
                    If[isNeg[rule],
                        -1
                        ,
                        1
                    ];
                rule *= minusRule;
                (*The rule replaces the object in FunKit's canonical field order; the order the key is written in
                  does not matter.*)
                orderOrig = Last @ GetOrder[setup, Keys @ truncationList[[idx, 2, jdx]], object === Propagator];
                fieldContent = (Keys @ truncationList[[idx, 2, jdx]])[[orderOrig]];
                basisFields = TensorBases`TBGetBasisFields[rule] /. annotations;
                (*minusBasis is the sign of reordering the object into the basis' field order, and basis leg r takes
                  the object's leg orderBasis[[r]].*)
                {minusBasis, orderBasis} =
                    If[OptionValue["DerivePropagators"] && object === Propagator,
                        (*G^{bc} Gamma_{ca} = gamma^b_a: G's leg 2 is contracted with Gamma's leg 1, so G with its
                          legs reversed is matched to the basis of Gamma. The inverse P (P Gamma = 1) has at basis
                          leg r the leg of G at Gamma's leg 3 - r, and gamma^b_a = (-1)^b delta^b_a makes G = -P if
                          the field b at basis leg 1 is Grassmann.*)
                        Module[{sign, order},
                            {sign, order} = GetOrder[setup, Reverse @ fieldContent, basisFields];
                            order = Reverse[3 - order];
                            {If[IsGrassmann[setup, fieldContent[[order[[1]]]]], -sign, sign], order}
                        ]
                        ,
                        GetOrder[setup, fieldContent, basisFields]
                    ];
                dress =
                    If[OptionValue["DerivePropagators"] && object === Propagator,
                        FunKitDebug[2, "    Creating propagator rule"];
                        newBasisName = rule <> "_restrict_" <> StringReplace[ToString[subset], {" " -> "", "," -> "_", "{" -> "", "}" -> ""}];
                        FunKitDebug[2, "      Creating restricted basis for propagator inversion ", newBasisName, " with rule ", rule, ", subset ", subset];
                        If[Not @ TensorBases`TBBasisExists[newBasisName],
                            TensorBases`TBRestrictBasis[rule, newBasisName, subset];
                        ];
                        TensorBases`TBMakePropagator[newBasisName, Table[dressing[InverseProp, Reverse @ fieldContent, subset[[kdx]], $mom], {kdx, 1, Length[subset]}], propMom]
                        ,
                        FunKitDebug[2, "Creating nPoint rule"];
                        (Table[dressing[object, fieldContent, subset[[kdx]], $mom], {kdx, 1, Length[subset]}])
                    ];
                rule = minusRule * minusBasis * dress . (Table[$tens[rule, subset[[kdx]], $ind], {kdx, 1, Length[subset]}]);
                indSyms = Table[Unique["idx"], {Length[fieldContent]}];
                With[{
                    lhs = makeObj[object, fieldContent, Pattern[#, Blank[]] & /@ indSyms],
                    indList = indSyms
                },
                    AppendTo[ruleList,
                        lhs :> (Evaluate @ rule)
                            /. $tens -> TensorBases`TBGetVertex
                            /. $mom :> indList[[All, 1]]
                            /. {$ind :> Flatten /@ indList[[$order]], propMom :> indList[[$order[[1]], 1]]}
                            /. $order -> (Evaluate @ orderBasis)
                    ];
                ];
            ];
        ];
        Return[ruleList];
    ];

FMakeDiagrammaticRules[___] :=
    (
        Message[FunKit::invalidArguments, FMakeDiagrammaticRules];
        Abort[]
    );
