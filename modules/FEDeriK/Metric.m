(**********************************************************************************
    Metric.m -- Field-space metric, index reduction, and commutation signs

    Public API:
      ReduceIndices              -- Resolves all metric/FMinus/SymmetryFactor in FTerm/FEx
      ReduceGamma                -- Resolves only metric factors in FTerm (used by ReduceIndices)
      ReduceIndicesBatch         -- Batched version of ReduceIndices for Lists of FTerms (used in Truncation)

    Internal:
      GrassOrder                 -- Computes Grassmann ordering sign for a field pair
                                    (used by metric)
      metric                     -- Evaluates the field-space metric for two fields
                                    (used by ReduceIndices)
      metricValue                -- metric for the fields and index positions of a \[Gamma]
      findMetricContraction,
      contractMetrics            -- Product of two metrics with a common index (used by ReduceGamma)
      SymmetryFactorFromList     -- Computes symmetry factor from field repetitions
                                    (used by ReduceIndices)
**********************************************************************************)

(*AntiGrassmannField-GrassmannField gives 1, otherwise -1. Keyed off f2 so that an
unpaired Grassmann field (its own partner) also gives 1.*)

GrassOrder[setup_, f1_, f2_, sign_] :=
    GrassOrder[setup, f1, f2, sign] =
        Module[{},
            (2 * Boole[IsGrassmannField[setup, f2]] - 1) ^ Boole[!(sign === 1)]
        ];

(*Return 
Subscript[\[Gamma], ab] = \[Gamma]^ab = (0 -1
                                         1  0) and ordering (\[Psi], Overscript[\[Psi], _])*)

metric[setup_, a_, b_] :=
    metric[setup, a, b] =
        Module[{f1 = makePosIdx[a], f2 = makePosIdx[b], f2p, lower, sign},
            f2p = GetPartnerField[setup, f2];
            If[(f1 =!= f2p && f1 =!= f2),
                Return[0]
            ];
            (*Subscript[\[Gamma], a]^b = Subscript[\[Delta], a]^b*)
            lower = Map[isNeg, {a, b}];
            If[f1 === f2 && lower[[1]] && Not[lower[[2]]],
                Return[1]
            ];
            (*Subscript[\[Gamma]^a, b] = (-1)^abSubscript[\[Delta]^a, b]*)
            sign = CommuteSign[setup, f1, f2];
            If[f1 === f2 && Not[lower[[1]]] && lower[[2]],
                Return[sign]
            ];
            (*Subscript[\[Gamma], ab]=\[Gamma]^ab and fields fit with partners*)
            If[f1 === f2p && Not[Xor @@ lower],
                Return @ GrassOrder[setup, f1, f2, sign]
            ];
            (*Otherwise, 0*)
            Return[0]
        ];

SymmetryFactorFromList[ex_List] :=
    Module[{ret},
        ret = Gather[ex];
        ret = 1 / Factorial[Length[#]]& /@ ret;
        Times @@ ret
    ];

(**********************************************************************************
    Reduce all metric and FMinus factors in FTerm or FEx expressions
**********************************************************************************)

ReduceIndices::FTermFEx = "The given expression is neither an FTerm nor an FEx:
`1`";

ReduceIndices[setup_, term_] :=
    (
        Message[ReduceIndices::FTermFEx, term];
        Abort[]
    );

ReduceIndices[setup_, {}] :=
    {};

ReduceIndices[setup_, 0] :=
    0;

(*An FEx may slip into ReduceIndicesBatch's term list when a derivative
  produces a Plus that gets wrapped as FEx (Derivatives.m product-rule
  branch) and the surrounding FTerm distributes it via Notation.m:289.
  Dispatch through to per-term reduction.*)

ReduceGamma[setup_, eq_FEx] :=
    FEx @@ Map[ReduceGamma[setup, #]&, List @@ eq];

ReduceGamma[setup_, term_FTerm] :=
    Module[{contraction, closedSIndices, closed, i, both, result = term, casesGamma, t0 = AbsoluteTime[]},
        closedSIndices = GetClosedSuperIndices[setup, term];
        (*Contract metrics with each other first: every remaining index is then replaced only once*)
        While[(contraction = findMetricContraction[Cases[result, _\[Gamma], Infinity], closedSIndices]) =!= None,
            result = result /. contractMetrics[setup, Sequence @@ contraction]
        ];
        (*Pick out all metric factors*)
        casesGamma = Cases[result, \[Gamma][__], Infinity];
        (*..which do not contain undetermined fields...*)
        casesGamma = Select[casesGamma, FreeQ[getFields[#], AnyField]&];
        (*Raising or lowering the index of a field with a partner exchanges the two, but the field keeps its name.
          The next derivative needs the correct name, so these metrics stay until all derivatives are done.*)
        If[!FreeQ[term, _FDOp],
            casesGamma = Select[casesGamma, metricValue[setup, #] === 0 || Xor @@ Map[isNeg, getIndices[#]] || !HasPartnerField[setup, getField[#, 1]]&]
        ];
        (*Now, make a truth array indicating which of the remaining gammas are closed in which index*)
        closed = Map[MemberQ[closedSIndices, makePosIdx[#]]&, getIndices /@ casesGamma, {2}];
        (*Finally, remove all elements from casesGamma with only open indices*)
        casesGamma = Pick[casesGamma, Map[#[[1]] || #[[2]]&, closed]];
        closed = Select[closed, #[[1]] || #[[2]]&];
        (*Next do the thing: replace the terms in question by the evaluated metric factors*)
        FunKitDebug[5, "Found Gamma factors in FTerm: ", casesGamma];
        FunKitDebug[5, "Closed indices: ", closed];
        result = result /. Map[# :> metric[setup, getIdxSign[#, 1] getField[#, 1], getIdxSign[#, 2] getField[#, 2]]&, casesGamma];
        (*replace the remaining indices. If both are up or both or down, the remaining indices change signs.*)
        If[Length[casesGamma] > 0,
            result =
                result /.
                    Table[
                        both =
                            If[!Xor[isNeg[getIndex[casesGamma[[i]], 1]], isNeg[getIndex[casesGamma[[i]], 2]]],
                                -1
                                ,
                                1
                            ];
                        If[closed[[i, 1]],
                            makePosIdx[getIndex[casesGamma[[i]], 1]] -> both * makePosIdx[getIndex[casesGamma[[i]], 2]]
                            ,
                            makePosIdx[getIndex[casesGamma[[i]], 2]] -> both * makePosIdx[getIndex[casesGamma[[i]], 1]]
                        ]
                        ,
                        {i, 1, Length[casesGamma]}
                    ];
        ];
        If[ValueQ[$ReduceIndicesTime],
            $ReduceIndicesTime += AbsoluteTime[] - t0;
            $ReduceIndicesCount++
        ];
        Return[result];
    ];

metricValue[setup_, g_\[Gamma]] :=
    metric[setup, getIdxSign[g, 1] getField[g, 1], getIdxSign[g, 2] getField[g, 2]];

(*Two metrics {g, other} with a common closed index, or None. The fields of g are known, those of other may be AnyField.*)

findMetricContraction[metrics_List, closedSIndices_List] :=
    Module[{contractedQ, concreteQ, pair},
        concreteQ[g_] := FreeQ[getFields[g], AnyField];
        contractedQ[{g1_, g2_}] :=
            (concreteQ[g1] || concreteQ[g2]) && DuplicateFreeQ[makePosIdx /@ getIndices[g1]] && DuplicateFreeQ[makePosIdx /@ getIndices[g2]] &&
                IntersectingQ[Intersection[makePosIdx /@ getIndices[g1], makePosIdx /@ getIndices[g2]], closedSIndices];
        pair = SelectFirst[Subsets[metrics, {2}], contractedQ, None];
        If[pair =!= None && concreteQ[pair[[2]]],
            Reverse[pair]
            ,
            pair
        ]
    ];

(*Rules which contract the metric g into the metric other: the closed leg of other becomes the open leg of g.
  Raising with \[Gamma]^{ab} X_b and lowering with X^b \[Gamma]_{ba} give no sign. For the opposite order of the legs of g,
  there is a factor (-1)^{aa}. If g has one upper and one lower index, the factor is its value.*)

contractMetrics[setup_, g_, other_] :=
    Module[{index, closed, open, leg, value, fields = getFields[other], indices = getIndices[other]},
        index = First @ Intersection[makePosIdx /@ getIndices[g], makePosIdx /@ indices];
        closed = First @ FirstPosition[makePosIdx /@ getIndices[g], index];
        open = 3 - closed;
        leg = First @ FirstPosition[makePosIdx /@ indices, index];
        value = metricValue[setup, g];
        If[value =!= 0 && Equal @@ Map[isNeg, getIndices[g]],
            value = If[isNeg[getIndex[g, 1]] === (closed === 1), 1, CommuteSign[setup, getField[g, 1], getField[g, 2]]]
        ];
        fields[[leg]] = getField[g, open];
        indices[[leg]] = getIndex[g, open];
        {g -> value, other -> \[Gamma][fields, indices]}
    ];

ReduceIndices[setup_, term_FTerm] :=
    First @ ReduceIndicesBatch[setup, {term}];

(* Batched ReduceIndices: processes a List of FTerms with shared FMinus/SymmetryFactor resolution.
   Collects all unique FMinus/SymmetryFactor across all terms, builds rules once, applies in one /. pass.
   Terms with γ are handled individually (γ resolution involves per-term closed-index analysis). *)

ReduceIndicesBatch[setup_, terms_List] :=
    Module[
        {allFMinus, allSymF, batchRules, result = terms, t0 = AbsoluteTime[]}
        ,
        (*Batch FMinus + SymmetryFactor: collect unique instances, build rules, apply once*)
        allFMinus = DeleteDuplicates @ Cases[result, fm_FMinus /; FreeQ[getFields[fm], AnyField], Infinity];
        allSymF = DeleteDuplicates @ Cases[result, sf_SymmetryFactor /; FreeQ[getFields[sf], AnyField], Infinity];
        batchRules = Join[Map[# -> CommuteSign[setup, getField[#, 1], getField[#, 2]]&, allFMinus], Map[# -> SymmetryFactorFromList[getFields[#]]&, allSymF]];
        If[Length[batchRules] > 0,
            result = result /. Dispatch[batchRules]
        ];
        (*Per-term γ resolution — only for terms that actually contain γ*)
        result =
            Map[
                If[!FreeQ[#, \[Gamma]],
                    ReduceGamma[setup, #]
                    ,
                    #
                ]&
                ,
                result
            ];
        If[ValueQ[$ReduceIndicesTime],
            $ReduceIndicesTime += AbsoluteTime[] - t0;
            $ReduceIndicesCount += Length[terms]
        ];
        result
    ];

ReduceIndices[setup_, eq_FEx] :=
    Module[{},
        FEx @@ ReduceIndicesBatch[setup, List @@ eq]
    ];
