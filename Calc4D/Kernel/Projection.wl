(* ::Package:: *)

Begin["`Private`"];

(* -- Rotation & Projection Matrices -- *)

$rotationPlanes = {
  {{1, 0, 0, 0}, {0, 1, 0, 0}},
  {{1, 0, 0, 0}, {0, 0, 1, 0}},
  {{1, 0, 0, 0}, {0, 0, 0, 1}},
  {{0, 1, 0, 0}, {0, 0, 1, 0}},
  {{0, 1, 0, 0}, {0, 0, 0, 1}},
  {{0, 0, 1, 0}, {0, 0, 0, 1}}
};

$axonometricMatrix = {{-1, -1, -1} / Sqrt[3], {1, 0, 0}, {0, 1, 0}, {0, 0, 1}};
$tetrahedralMatrix = {{1, 1, 1}, {1, -1, -1}, {-1, 1, -1}, {-1, -1, 1}} / Sqrt[3];
$orthographicMatrix = {{1, 0, 0}, {0, 1, 0}, {0, 0, 1}, {0, 0, 0}};

$stringOptionNames = {
  "ShowAxes",
  "AxesLength",
  "RotationAngles",
  "ProjectionMethod",
  "IncludeInteriorFaces"
};

RotationMatrix4D::badangles =
  "Expected a list of 6 rotation angles, got `1`.";

Project4D::badmethod =
  "Unknown projection method `1`. Expected \"Axonometric\", \"Tetrahedral\", \"Orthographic\", or a 4\[Times]3 numeric matrix.";

Project4D::badpts =
  "Expected a 4D real vector, a 2-element complex pair, or an array whose innermost dimension is 4.";

Axes4D::badorigin =
  "Expected AxesOrigin to be a 4-element real vector or a 2-element complex pair, got `1`.";

normalizeOptions[opts_List] := Map[
  Function[rule,
    Replace[rule, {
      (h : (Rule | RuleDelayed))[sym_Symbol, val_] /; MemberQ[$stringOptionNames, SymbolName[sym]] :>
        h[SymbolName[sym], val]
    }]
  ],
  opts
];

projectionMatrix[Automatic] := $axonometricMatrix;
projectionMatrix["Axonometric"] := $axonometricMatrix;
projectionMatrix["Tetrahedral"] := $tetrahedralMatrix;
projectionMatrix["Orthographic"] := $orthographicMatrix;
projectionMatrix[mat_?MatrixQ] /; Dimensions[mat] === {4, 3} && MatrixQ[mat, NumericQ] := mat;
projectionMatrix[other_] := (Message[Project4D::badmethod, other]; $Failed);

RotationMatrix4D[angles_List] /; Length[angles] === 6 :=
  Fold[Dot, IdentityMatrix[4], MapThread[RotationMatrix[#1, #2] &, {angles, $rotationPlanes}]];

RotationMatrix4D[t1_, t2_, t3_, t4_, t5_, t6_] :=
  RotationMatrix4D[{t1, t2, t3, t4, t5, t6}];

RotationMatrix4D[other_] := (Message[RotationMatrix4D::badangles, other]; $Failed);

realFinite3DQ[pt_] :=
  VectorQ[pt, Internal`RealValuedNumericQ];

realFinite4DQ[pt_] :=
  Length[pt] === 4 && VectorQ[pt, Internal`RealValuedNumericQ];

toPoint4D[p_List] /; Length[p] === 4 := p;
toPoint4D[p_List] /; Length[p] === 2 && !ListQ[p[[1]]] && !ListQ[p[[2]]] :=
  Flatten[ReIm[p]];
toPoint4D[other_] := other;

toOrigin4D[ao_List] /; Length[ao] === 4 && VectorQ[ao, NumericQ] && FreeQ[ao, _Complex] := ao;
toOrigin4D[ao_List] /; Length[ao] === 2 && VectorQ[ao, NumericQ] := Flatten[ReIm[ao]];
toOrigin4D[ao_] := (Message[Axes4D::badorigin, ao]; $Failed);

Project4D[pts_List, method_ : Automatic] := Module[{pMat, dims, useMat},
  pMat = projectionMatrix[method];
  If[pMat === $Failed, Return[$Failed]];
  dims = Dimensions[pts];
  Which[
    dims === {4},
      useMat = If[MemberQ[pts, _Real, {1}], N[pMat], pMat];
      pts . useMat,
    dims === {2} && !ListQ[pts[[1]]] && !ListQ[pts[[2]]],
      With[{p4 = Flatten[ReIm[pts]]},
        useMat = If[MemberQ[p4, _Real, {1}], N[pMat], pMat];
        p4 . useMat
      ],
    Length[dims] >= 2 && Last[dims] === 4,
      useMat = If[FreeQ[pts, _Real], pMat, N[pMat]];
      pts . useMat,
    True,
      Message[Project4D::badpts];
      $Failed
  ]
];

Project4D[_, _ : Automatic] := (Message[Project4D::badpts]; $Failed);

(* -- Shared Style & Angle Helpers -- *)

normalizePlotStyles[styleOpt_, n_Integer] := Module[{defaultColors, raw},
  defaultColors = Table[ColorData[97][i], {i, n}];
  Which[
    n <= 0,
      {},
    styleOpt === Automatic,
      defaultColors,
    !ListQ[styleOpt],
      ConstantArray[styleOpt, n],
    styleOpt === {},
      defaultColors,
    n === 1,
      If[Length[styleOpt] === 1,
        {First[styleOpt] /. Automatic :> First[defaultColors]},
        {Directive @@ (styleOpt /. Automatic -> Sequence[])}
      ],
    True,
      raw = PadRight[styleOpt, n, styleOpt];
      MapThread[Replace[#1, Automatic :> #2] &, {raw, defaultColors}]
  ]
];

rotationAngles6Q[val_] :=
  ListQ[val] && Length[val] === 6 && VectorQ[val, Internal`RealValuedNumericQ];

parseAnglesOption[angles_] := Which[
  angles === Automatic, Automatic,
  rotationAngles6Q[angles], N[angles],
  True, Null
];

(* -- Axes4D -- *)

Options[Axes4D] = {
  AxesLabel -> {"x", "y", "z", "\[Xi]"},
  AxesStyle -> Directive[Black],
  LabelStyle -> Directive[14, Italic, FontFamily -> "Times"],
  AxesOrigin -> {0, 0, 0, 0},
  "ProjectionMethod" -> "Axonometric"
};

SyntaxInformation[Axes4D] = {
  "ArgumentsPattern" -> {_, _., OptionsPattern[]}
};

Axes4D[len : (_?NumericQ | {_?NumericQ, _?NumericQ, _?NumericQ, _?NumericQ}), opts : OptionsPattern[]] :=
  Axes4D[len, IdentityMatrix[4], opts];

Axes4D[len_?NumericQ, rMat_?MatrixQ /; Dimensions[rMat] === {4, 4}, opts : OptionsPattern[]] :=
  Axes4D[{len, len, len, len}, rMat, opts];

Axes4D[{a1_?NumericQ, a2_?NumericQ, a3_?NumericQ, a4_?NumericQ}, rMat_?MatrixQ /; Dimensions[rMat] === {4, 4}, opts : OptionsPattern[]] :=
  Module[{normOpts, al, as, ls, ao, method, ao4D, pMat, origin3D, dirs3D, lengths, labels, labelPrims, linePrims},
    normOpts = normalizeOptions[{opts}];
    al = OptionValue[Axes4D, normOpts, AxesLabel];
    as = OptionValue[Axes4D, normOpts, AxesStyle];
    ls = OptionValue[Axes4D, normOpts, LabelStyle];
    ao = OptionValue[Axes4D, normOpts, AxesOrigin];
    method = OptionValue[Axes4D, normOpts, "ProjectionMethod"];
    ao4D = toOrigin4D[ao];
    If[ao4D === $Failed, Return[{}]];
    pMat = projectionMatrix[method];
    If[pMat === $Failed, Return[{}]];
    origin3D = N[ao4D . rMat . pMat];
    dirs3D = N[rMat . pMat];
    lengths = N[{a1, a2, a3, a4}];
    labels = Which[
      al === False || al === None, {"", "", "", ""},
      ListQ[al] && Length[al] === 4, al,
      True, {"x", "y", "z", "\[Xi]"}
    ];
    linePrims = {
      Directive[as],
      MapThread[Line[{origin3D, origin3D + #1 * #2}] &, {lengths, dirs3D}]
    };
    labelPrims = If[al === False || al === None,
      {},
      MapThread[
        Text[Style[#1, ls], origin3D + 1.08 * #2 * #3] &,
        {labels, lengths, dirs3D}
      ]
    ];
    {linePrims, labelPrims}
  ];

End[];
