(**********************************************************************************
    FunctionalD.m -- Core functional derivative engine

    Public API:
      FunctionalD                -- Takes functional derivatives of expressions
      FAddFDRule                 -- Adds a user-defined functional derivative rule
      FClearFDRules              -- Clears all user-defined derivative rules

    Internal:
      hasUserRuleQ               -- Tests if a user-defined rule applies to a derivative
      SymmetricDerivative        -- Computes symmetric derivative with metric factors
                                    (used by FunctionalD with explicit indices)

    Variables:
      $userRules                 -- List of user-defined derivative rules
**********************************************************************************)

$userRules = {};

FAddFDRule::invalidArgs = "FAddFDRule requires exactly 3 arguments: FAddFDRule[object, withRespectTo, result]. Got `1` argument(s).";

FAddFDRule[obj_, wrt_, res_] :=
    Module[{},
        AppendTo[$userRules, {obj, wrt, res}];
    ];

FAddFDRule[args___] :=
    (
        Message[FAddFDRule::invalidArgs, Length[{args}]];
        Abort[]
    );

SetAttributes[FAddFDRule, HoldAll];

FClearFDRules[] :=
    Module[{},
        $userRules = {};
    ];

(*Is there a user-defined rule for the derivative of obj w.r.t. wrt?*)

hasUserRuleQ[obj_, wrt_] :=
    AnyTrue[$userRules, MatchQ[{obj, wrt}, #[[{1, 2}]]]&];

FunctionalD::malformed = "Cannot take a derivative of `1`. Expression is either malformed or this is a bug.";

SymmetricDerivative::malformed = "Cannot take symmetric derivative with given arguments: number of fields do not match.";

(*Derivative of obj[fields1, ind1] w.r.t. obj[fields2, ind2]: a sum over all ways to match the legs. Each one carries
  the sign of reordering the legs of obj, i.e. one FMinus for every pair of legs that ends up in reverse order.*)
SymmetricDerivative[fields1_, ind1_, fields2_, ind2_] :=
    Module[
        {perms, reorderingSign, metrics}
        ,
        If[Length[fields1] =!= Length[fields2],
            Message[SymmetricDerivative::malformed];
            Abort[];
        ];
        perms = Permutations[Range[Length[fields2]]];
        reorderingSign[perm_] := Times @@ Map[makeObj[FMinus, fields2[[#]], ind2[[#]]]&, Select[Subsets[perm, {2}], Greater @@ #&]];
        metrics[perm_] := Times @@ Table[makeObj[\[Gamma], {fields1[[idx]], fields2[[perm[[idx]]]]}, {ind1[[idx]], -ind2[[perm[[idx]]]]}], {idx, Length[perm]}];
        Return[SymmetryFactor[fields2, ind2] * Total[Map[reorderingSign[#] * metrics[#]&, perms]]];
    ];

(**********************************************************************************
    Direct implementation through D and adding Upvalues for the derivative rules. 
    This is not the most efficient way to take functional derivatives, but it is straightforward 
    and flexible, allowing user-defined rules to be easily added.
    FunKit uses now the functionalDeriv (see below) for a more efficient implementation, 
    but falls back to this for user-defined rules and exotic expressions.
**********************************************************************************)

FunctionalD[setup_, expr_, v : (f_[_] | {f_[_], _Integer}).., OptionsPattern[]] :=
    Internal`InheritedBlock[
        {f, nonConst, rule, i}
        ,
        FunKitDebug[3, "Taking functional derivative of ", expr, " w.r.t. ", {v}];
        Unprotect[f];
        nonConst = DeleteDuplicates @ Sort @ Join[{f, Power, AnyField}, $CorrelationFunctions];
        (*First, do apply all user-defined rules, these take precedence*)
        Do[
            If[MatchQ[rule[[2]], _f],
                f /: D[rule[[1]], rule[[2]], NonConstants -> nonConst] := Evaluate[rule[[3]]]
            ]
            ,
            {rule, $userRules}
        ];
        (*Rule for normal functional derivatives*)
        f /: D[f[x_], f[y_], NonConstants -> nonConst] := makeObj[\[Gamma], {f, f}, {-y, x}];
        (*Rule for normal functional derivatives, but AnyField*)
        f /: D[AnyField[x_], f[y_], NonConstants -> nonConst] := makeObj[\[Gamma], {f, AnyField}, {-y, x}];
        (*Rule for taking derivatives with AnyField*)
        If[f === AnyField,
            Map[(f /: D[#[x_], f[y_], NonConstants -> nonConst] := makeObj[\[Gamma], {f, #}, {-y, x}])&, GetAllFields[setup]];
        ];
        (*Ignore fields without indices. These are usually tags*)
        Map[
            (
                With[{h = #},
                    f /: D[h, f[y_], NonConstants -> nonConst] := 0;
                ]
            )&
            ,
            DeleteDuplicates @ {f, AnyField}
        ];
        (*Then, the derivative rules for Correlation functions*)
        Map[
            (
                With[{h = #},
                    f /: D[obj_h, f[if_], NonConstants -> nonConst] := makeObj[h, Prepend[getFields[obj], f], Prepend[getIndices[obj], -if]]
                ]
            )&
            ,
            $CorrelationFunctions
        ];
        (*The special derivative rule for the Propagator*)
        With[{propPat = PrototypeObjectPattern[Propagator]},
            f /: D[prop:propPat, f[if_], NonConstants -> nonConst] :=
                Module[{b, a, ib, ia, ic, id, ie, ig},
                    b = getField[prop, 1];
                    a = getField[prop, 2];
                    ib = getIndex[prop, 1];
                    ia = getIndex[prop, 2];
                    ic = Symbol @ SymbolName @ Unique["i"];
                    id = Symbol @ SymbolName @ Unique["i"];
                    ie = Symbol @ SymbolName @ Unique["i"];
                    ig = Symbol @ SymbolName @ Unique["i"];
                    FTerm[((-1) makeObj[FMinus, {a, a}, {id, id}] makeObj[FMinus, {f, b}, {if, ib}]), makeObj[Propagator, {b, AnyField}, {ib, ic}], makeObj[GammaN, {AnyField, f, AnyField}, {-ic, -if, -id}], makeObj[Propagator, {AnyField, a}, {id, ia}]]
                ]
        ];
(*No derivatives taken here of FTerm, FEx. 
First case, just add an FDOp in that FTerm and have it recursively resolved. 
Second case, we don't touch it at all*)
        f /: D[FTerm[a___], f[y_], NonConstants -> nonConst] := FTerm[FDOp[f[y]], a];
        f /: D[FEx[a___], f[y_], NonConstants -> nonConst] :=
            (
                Message[FunctionalD::malformed, FEx[a]];
                Abort[]
            );
        (*Chain rules*)
        f /: D[Divide[a_, b_], f[y_], NonConstants -> nonConst] :=
            Module[{da, db},
                FunKitDebug[6, "NestRule: Divide"];
                da = D[a, f[y], NonConstants -> nonConst];
                db = D[b, f[y], NonConstants -> nonConst];
                FEx[FTerm[da, b] / b^2, FTerm[-1, a, db] / b^2]
            ];
        f /: D[Times[any__], f[y_], NonConstants -> nonConst] /; Length[{any}] > 2 :=
            Module[{aa},
                aa = {any};
                aa =
                    Flatten @
                        Map[
                            If[Head[#] === Times,
                                List @@ #
                                ,
                                #
                            ]&
                            ,
                            aa
                        ];
                FunKitDebug[6, "NestRule: ", Times];
                FEx @@ Table[FTerm[Sequence @@ ReplacePart[aa, i -> D[{aa[[i]]}, f[y], NonConstants -> nonConst]]], {i, 1, Length[aa]}]
            ];
        f /: D[g_[FTerm[a___]], f[y_], NonConstants -> nonConst] :=
            (
                FunKitDebug[6, "NestRule: ", g];
                FTerm[g'[FTerm[a]], FDOp[f[y]], a]
            );
        f /: D[Power[FTerm[a___], b_], f[y_], NonConstants -> nonConst] :=
            (
                FunKitDebug[6, "NestRule: Power"];
                FTerm[b, Power[FTerm[a], b - 1], FDOp[f[y]], a]
            );
        f /: D[Power[a_, FTerm[b___]], f[y_], NonConstants -> nonConst] :=
            (
                FunKitDebug[6, "NestRule: Power base"];
                FTerm[Log[a], Power[a, FTerm[b]], FDOp[f[y]], b]
            );
        Protect[f];
        D[expr, v, NonConstants -> nonConst]
    ];

(*Same function as above, but this time for objects with more than one index*)

FunctionalD[setup_, expr_, v : (f_[_, __] | {f_[_, __], _Integer}).., OptionsPattern[]] :=
    Internal`InheritedBlock[
        {f, nonConst, rule}
        ,
        Unprotect[f];
        nonConst = DeleteDuplicates @ Sort @ ({f, Power} \[Union] $CorrelationFunctions);
        (*Apply user-defined rules*)
        Do[
            If[MatchQ[rule[[2]], _f],
                f /: D[rule[[1]], rule[[2]], NonConstants -> nonConst] := Evaluate[rule[[3]]]
            ]
            ,
            {rule, $userRules}
        ];
        (*Rule for normal functional derivatives*)
        f /: D[f[{f1__}, {i1__}], f[{f2__}, {i2__}], NonConstants -> nonConst] := SymmetricDerivative[{f1}, {i1}, {f2}, {i2}];
        (*Cross-correlation: derivative of a different correlation function w.r.t. f -> 0*)
        Map[
            (
                With[{h = #},
                    f /: D[obj_h, f[{f2__}, {i2__}], NonConstants -> nonConst] := 0;
                ]
            )&
            ,
            DeleteCases[$CorrelationFunctions, f]
        ];
        (*Bare field applications and AnyField w.r.t. multi-index f -> 0*)
        Map[
            (
                With[{h = #},
                    f /: D[h[_], f[{f2__}, {i2__}], NonConstants -> nonConst] := 0;
                ]
            )&
            ,
            DeleteDuplicates @ Join[GetAllFields[setup], {AnyField}]
        ];
        (*Rule for normal functional derivatives, but AnyField*)
        (*No derivatives of FTerm, FEx*)
        f /: D[FTerm[a___], f[y__], NonConstants -> nonConst] := FTerm[FDOp[f[y]], a];
        f /: D[FEx[a___], f[y__], NonConstants -> nonConst] :=
            (
                Message[FunctionalD::malformed, FEx[a]];
                Abort[]
            );
        (*Chain rules*)
        f /: D[Divide[a_, b_], f[y__], NonConstants -> nonConst] :=
            Module[{da, db},
                FunKitDebug[6, "NestRule: Divide"];
                da = D[a, f[y], NonConstants -> nonConst];
                db = D[b, f[y], NonConstants -> nonConst];
                FEx[FTerm[da, b] / b^2, FTerm[-1, a, db] / b^2]
            ];
        f /: D[Times[any__], f[y__], NonConstants -> nonConst] /; Length[{any}] > 2 :=
            Module[{aa},
                aa = {any};
                aa =
                    Flatten @
                        Map[
                            If[Head[#] === Times,
                                List @@ #
                                ,
                                #
                            ]&
                            ,
                            aa
                        ];
                FunKitDebug[6, "NestRule: ", Times];
                FEx @@ Table[FTerm[Sequence @@ ReplacePart[aa, i -> D[{aa[[i]]}, f[y], NonConstants -> nonConst]]], {i, 1, Length[aa]}]
            ];
        f /: D[g_[FTerm[a___]], f[y__], NonConstants -> nonConst] :=
            (
                FunKitDebug[6, "NestRule: ", g];
                FTerm[g'[FTerm[a]], FDOp[f[y]], a]
            );
        f /: D[Power[FTerm[a___], b_], f[y__], NonConstants -> nonConst] :=
            (
                FunKitDebug[6, "NestRule: Power"];
                FTerm[b, Power[FTerm[a], b - 1], FDOp[f[y]], a]
            );
        f /: D[Power[a_, FTerm[b___]], f[y__], NonConstants -> nonConst] :=
            (
                FunKitDebug[6, "NestRule: Power base"];
                FTerm[Log[a], Power[a, FTerm[b]], FDOp[f[y]], b]
            );
        Protect[f];
        D[expr, v, NonConstants -> nonConst]
    ];

FunctionalD::badArgumentFTerm = "Cannot take derivative of an FTerm. Use TakeDerivatives instead.";

FunctionalD[setup_, FTerm[expr_], v : (f_[__] | {f_[__], _Integer}).., OptionsPattern[]] :=
    (
        Message[FunctionalD::badArgumentFTerm];
        Abort[]
    );

FunctionalD::badArgumentFEx = "Cannot take derivative of an FEx. Use TakeDerivatives instead.";

FunctionalD[setup_, FEx[___], v : (f_[__] | {f_[__], _Integer}).., OptionsPattern[]] :=
    (
        Message[FunctionalD::badArgumentFEx];
        Abort[]
    );

(**********************************************************************************
   Direct functional derivative of a single factor w.r.t. field dF = f[idx].
   Replaces FunctionalD + InheritedBlock + D[...] for the common cases.
   Falls back to FunctionalD for user rules or exotic expressions.
**********************************************************************************)

(*User-defined rules take precedence: Fall back to FunctionalD*)

functionalDeriv[setup_, factor_, dF_] /; hasUserRuleQ[factor, dF] :=
    FunctionalD[setup, factor, dF];

(*functional derivative w.r.t. multi-index field: Fall back to FunctionalD*)

functionalDeriv[setup_, factor_, dF_[a_, b__]] :=
    Return[FunctionalD[setup, factor, dF[a, b]]];

functionalDeriv[setup_, factor_, dF_] :=
    Module[{f = Head[dF], idx = dF[[1]], h = Head[factor]},
        Which[
            h === Propagator(*Propagator: special expansion P → -FMinus * P * GammaN * P *),
                Module[{b, a, ib, ia, ic, id},
                    b = getField[factor, 1];
                    a = getField[factor, 2];
                    ib = getIndex[factor, 1];
                    ia = getIndex[factor, 2];
                    ic = Symbol @ SymbolName @ Unique["i"];
                    id = Symbol @ SymbolName @ Unique["i"];
                    FTerm[
                        (-1) makeObj[FMinus, {a, a}, {id, id}] makeObj[FMinus, {f, b}, {idx, ib}]
                        , (**)
                        makeObj[Propagator, {b, AnyField}, {ib, ic}]
                        ,
                        makeObj[GammaN, {AnyField, f, AnyField}, {-ic, -idx, -id}]
                        ,
                        makeObj[Propagator, {AnyField, a}, {id, ia}]
                    ]
                ]
            ,
            MemberQ[$CorrelationFunctions, h](*Correlation functions (GammaN, S, etc.): prepend field and index*),
                makeObj[h, Prepend[getFields[factor], f], Prepend[getIndices[factor], -idx]]
            ,
            f === AnyField && MemberQ[GetAllFields[setup], h] && MatchQ[factor, _[_]](*AnyField as derivative variable: any field → γ metric*),
                makeObj[\[Gamma], {f, h}, {-idx, factor[[1]]}]
            ,
            h === f && MatchQ[factor, _[_]](*Same field f[x] → metric*),
                makeObj[\[Gamma], {f, f}, {-idx, factor[[1]]}]
            ,
            h === AnyField && MatchQ[factor, _[_]](*AnyField[x] → γ metric with AnyField*),
                makeObj[\[Gamma], {f, AnyField}, {-idx, factor[[1]]}]
            ,
            h =!= f && h =!= AnyField && MemberQ[GetAllFields[setup], h](*Derivative of other field → must be zero*),
                0
            ,
            NumericQ[factor] || MemberQ[$ConstantObjects, h] || !MatchQ[factor, _[__]](*Any other symbols: Numerics, FMinus, SymmetryFactor, bare field symbols → 0*),
                0
            ,
            h === Times(*Times products (e.g. FMinus * FMinus): product rule or 0 if all constant*),
                Module[{aa = List @@ factor},
                    FunKitDebug[1, "No direct derivative rule for ", factor, " w.r.t. ", dF, ". Falling back to full FunctionalD."];
                    If[AllTrue[aa, (NumericQ[#] || MemberQ[$ConstantObjects, Head[#]])&],
                        0
                        ,
                        (*Non-trivial Times: fall back to FunctionalD*)
                        FunctionalD[setup, factor, dF]
                    ]
                ]
            ,
            h === FTerm(*Nested FTerm → insert FDOp*),
                FTerm[FDOp[dF], Sequence @@ factor]
            ,
            FunKitDebug[1, "No direct derivative rule for ", factor, " w.r.t. ", dF, ". Falling back to full FunctionalD."];
                True(*Fallback: use the full FunctionalD*),
                FunctionalD[setup, factor, dF]
        ]
    ];
