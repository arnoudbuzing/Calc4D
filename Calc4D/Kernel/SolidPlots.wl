(* ::Package:: *)

Begin["`Private`"];

(* -- Solid Plot Options & Helpers -- *)

Options[SolidPlot3D] = {
  PlotPoints -> {10, 10, 10},
  PlotStyle -> Automatic,
  "IncludeInteriorFaces" -> False,
  Lighting -> "Neutral"
};

Options[SolidPlot4D] = {
  PlotPoints -> {10, 10, 10},
  PlotStyle -> Automatic,
  "IncludeInteriorFaces" -> False,
  "ShowAxes" -> False,
  "AxesLength" -> 1,
  AxesOrigin -> {0, 0, 0, 0},
  AxesLabel -> {"x", "y", "z", "\[Xi]"},
  AxesStyle -> Directive[Black],
  LabelStyle -> Directive[14, Italic, FontFamily -> "Times"],
  "RotationAngles" -> Automatic,
  "ProjectionMethod" -> "Axonometric",
  PlotRange -> All,
  Lighting -> "Neutral",
  Boxed -> False,
  Axes -> False
};

SetAttributes[SolidPlot3D, HoldAll];
SetAttributes[SolidPlot4D, HoldAll];

SyntaxInformation[SolidPlot3D] = {
  "ArgumentsPattern" -> {_, {_, _, _}, {_, _, _}, {_, _, _}, OptionsPattern[]},
  "LocalVariables" -> {"Plot", {2, 4}}
};

SyntaxInformation[SolidPlot4D] = {
  "ArgumentsPattern" -> {_, {_, _, _}, {_, _, _}, {_, _, _}, OptionsPattern[]},
  "LocalVariables" -> {"Plot", {2, 4}}
};

SolidPlot3D::badpp =
  "Invalid PlotPoints specification `1`. Expected an integer >= 2, a triple {d1, d2, d3}, or a list of triples.";
SolidPlot4D::badpp = SolidPlot3D::badpp;
SolidPlot4D::badang =
  "Invalid \"RotationAngles\" specification `1`. Expected Automatic or a list of 6 real numbers.";

parseSolidPlotPoints[n_Integer, count_Integer, _Symbol] /; n >= 2 :=
  ConstantArray[{n, n, n}, count];

parseSolidPlotPoints[{d1_Integer, d2_Integer, d3_Integer}, count_Integer, _Symbol] /; d1 >= 2 && d2 >= 2 && d3 >= 2 :=
  ConstantArray[{d1, d2, d3}, count];

parseSolidPlotPoints[list_List, count_Integer, _Symbol] /; Length[list] >= 1 && MatchQ[list, {{_Integer, _Integer, _Integer} ..}] && Min[list] >= 2 :=
  PadRight[list, count, list];

parseSolidPlotPoints[other_, _, headSym_Symbol] := (Message[headSym::badpp, other]; $Failed);

safeEvalVec[expr_, dim_Integer] := Module[{val},
  val = Quiet[N[expr], {Power::infy, Infinity::indet, N::meprec}];
  If[Length[val] === dim && VectorQ[val, Internal`RealValuedNumericQ],
    val,
    ConstantArray[Indeterminate, dim]
  ]
];

sampleSolidGrid[expr_, {uSym_, u0_, u1_}, {vSym_, v0_, v1_}, {wSym_, w0_, w1_}, {d1_, d2_, d3_}, dim_Integer] :=
  Module[{us, vs, ws, fn},
    us = Subdivide[N[u0], N[u1], d1 - 1];
    vs = Subdivide[N[v0], N[v1], d2 - 1];
    ws = Subdivide[N[w0], N[w1], d3 - 1];
    fn = Function[{uVal, vVal, wVal},
      safeEvalVec[expr /. {uSym -> uVal, vSym -> vVal, wSym -> wVal}, dim]
    ];
    Outer[fn, us, vs, ws]
  ];

(* -- SolidPlot3D -- *)

SolidPlot3D[
  flisti_,
  {u_Symbol, u0_, u1_},
  {v_Symbol, v0_, v1_},
  {w_Symbol, w0_, w1_},
  opts : OptionsPattern[{SolidPlot3D, Graphics3D}]
] := Module[
  {normOpts, bounds, su, sv, sw, evalList, flist, n, pointsList, styles, includeInterior, lightingOpt, g3dOpts, prims},
  normOpts = normalizeOptions[{opts}];
  bounds = {u0, u1, v0, v1, w0, w1};
  evalList = ReleaseHold[
    HoldComplete[flisti] /. {HoldPattern[u] -> su, HoldPattern[v] -> sv, HoldPattern[w] -> sw}
  ];
  flist = If[MatchQ[evalList, {{_, _, _} ..}], evalList, {evalList}];
  n = Length[flist];
  pointsList = parseSolidPlotPoints[OptionValue[{SolidPlot3D, Graphics3D}, normOpts, PlotPoints], n, SolidPlot3D];
  If[pointsList === $Failed, Return[$Failed]];
  styles = normalizePlotStyles[OptionValue[{SolidPlot3D, Graphics3D}, normOpts, PlotStyle], n];
  includeInterior = OptionValue[{SolidPlot3D, Graphics3D}, normOpts, "IncludeInteriorFaces"];
  lightingOpt = OptionValue[{SolidPlot3D, Graphics3D}, normOpts, Lighting];
  g3dOpts = FilterRules[normOpts, DeleteCases[First /@ Options[Graphics3D], Lighting]];
  prims = MapThread[
    Function[{expr, pp, sty},
      Module[{grid},
        grid = sampleSolidGrid[
          expr,
          {su, bounds[[1]], bounds[[2]]},
          {sv, bounds[[3]], bounds[[4]]},
          {sw, bounds[[5]], bounds[[6]]},
          pp,
          3
        ];
        {sty, MakePolyhedrons[grid, "IncludeInteriorFaces" -> includeInterior]}
      ]
    ],
    {flist, pointsList, styles}
  ];
  Graphics3D[prims, Lighting -> lightingOpt, Sequence @@ g3dOpts]
];

(* -- SolidPlot4D -- *)

SolidPlot4D[
  flisti_,
  {u_Symbol, u0_, u1_},
  {v_Symbol, v0_, v1_},
  {w_Symbol, w0_, w1_},
  opts : OptionsPattern[{SolidPlot4D, Graphics3D}]
] := Module[
  {
    normOpts, bounds, su, sv, sw, evalList, flist, n, pointsList, styles, includeInterior,
    showAxes, axesLen, axesOrig, axesLbl, axesSty, lblSty, rotAnglesOpt, angles,
    projMethod, pMat, lightingOpt, g3dOpts, prepared
  },
  normOpts = normalizeOptions[{opts}];
  bounds = {u0, u1, v0, v1, w0, w1};
  evalList = ReleaseHold[
    HoldComplete[flisti] /. {HoldPattern[u] -> su, HoldPattern[v] -> sv, HoldPattern[w] -> sw}
  ];
  flist = If[MatchQ[evalList, {{_, _, _, _} ..}], evalList, {evalList}];
  n = Length[flist];
  pointsList = parseSolidPlotPoints[OptionValue[{SolidPlot4D, Graphics3D}, normOpts, PlotPoints], n, SolidPlot4D];
  If[pointsList === $Failed, Return[$Failed]];
  styles = normalizePlotStyles[OptionValue[{SolidPlot4D, Graphics3D}, normOpts, PlotStyle], n];
  includeInterior = OptionValue[{SolidPlot4D, Graphics3D}, normOpts, "IncludeInteriorFaces"];
  showAxes = TrueQ[OptionValue[{SolidPlot4D, Graphics3D}, normOpts, "ShowAxes"]];
  axesLen = OptionValue[{SolidPlot4D, Graphics3D}, normOpts, "AxesLength"];
  axesOrig = OptionValue[{SolidPlot4D, Graphics3D}, normOpts, AxesOrigin];
  axesLbl = OptionValue[{SolidPlot4D, Graphics3D}, normOpts, AxesLabel];
  axesSty = OptionValue[{SolidPlot4D, Graphics3D}, normOpts, AxesStyle];
  lblSty = OptionValue[{SolidPlot4D, Graphics3D}, normOpts, LabelStyle];
  rotAnglesOpt = OptionValue[{SolidPlot4D, Graphics3D}, normOpts, "RotationAngles"];
  angles = parseAnglesOption[rotAnglesOpt];
  If[angles === Null,
    Message[SolidPlot4D::badang, rotAnglesOpt];
    Return[$Failed]
  ];
  projMethod = OptionValue[{SolidPlot4D, Graphics3D}, normOpts, "ProjectionMethod"];
  pMat = projectionMatrix[projMethod];
  If[pMat === $Failed, Return[$Failed]];
  lightingOpt = OptionValue[{SolidPlot4D, Graphics3D}, normOpts, Lighting];
  g3dOpts = Join[
    FilterRules[normOpts, DeleteCases[First /@ Options[Graphics3D], Lighting | AxesLabel | AxesStyle | LabelStyle | AxesOrigin]],
    {
      Boxed -> OptionValue[{SolidPlot4D, Graphics3D}, normOpts, Boxed],
      Axes -> OptionValue[{SolidPlot4D, Graphics3D}, normOpts, Axes],
      PlotRange -> OptionValue[{SolidPlot4D, Graphics3D}, normOpts, PlotRange]
    }
  ];
  prepared = MapThread[
    Function[{expr, pp},
      Module[{grid, flatPts, faces},
        grid = sampleSolidGrid[
          expr,
          {su, bounds[[1]], bounds[[2]]},
          {sv, bounds[[3]], bounds[[4]]},
          {sw, bounds[[5]], bounds[[6]]},
          pp,
          4
        ];
        flatPts = Flatten[grid, 2];
        faces = solidFaceIndices[pp, includeInterior];
        filterValidFaces[flatPts, faces, realFinite4DQ]
      ]
    ],
    {flist, pointsList}
  ];
  If[angles === Automatic,
    With[
      {
        prepData = prepared,
        styData = styles,
        sa = showAxes,
        al = axesLen,
        ao = axesOrig,
        alb = axesLbl,
        ast = axesSty,
        lst = lblSty,
        pm = N[pMat],
        lgt = lightingOpt,
        go = g3dOpts
      },
      Manipulate[
        With[{rMat = N[RotationMatrix4D[{t1, t2, t3, t4, t5, t6}]]},
          With[{rm = rMat . pm},
            Graphics3D[
              {
                If[sa,
                  Axes4D[
                    al,
                    rMat,
                    AxesOrigin -> ao,
                    AxesLabel -> alb,
                    AxesStyle -> ast,
                    LabelStyle -> lst,
                    "ProjectionMethod" -> pm
                  ],
                  Nothing
                ],
                MapThread[
                  Function[{pair, sty},
                    {sty, GraphicsComplex[pair[[1]] . rm, Polygon[pair[[2]]]]}
                  ],
                  {prepData, styData}
                ]
              },
              Lighting -> lgt,
              Sequence @@ go
            ]
          ]
        ],
        {{t1, 0., "xy"}, 0., 2. * Pi, ImageSize -> Tiny},
        {{t2, 0., "xz"}, 0., 2. * Pi, ImageSize -> Tiny},
        {{t3, 0., "xw"}, 0., 2. * Pi, ImageSize -> Tiny},
        {{t4, 0., "yz"}, 0., 2. * Pi, ImageSize -> Tiny},
        {{t5, 0., "yw"}, 0., 2. * Pi, ImageSize -> Tiny},
        {{t6, 0., "zw"}, 0., 2. * Pi, ImageSize -> Tiny},
        TrackedSymbols :> {t1, t2, t3, t4, t5, t6}
      ]
    ],
    Module[{rMat = N[RotationMatrix4D[angles]], rm, axesPrims, solidPrims},
      rm = N[rMat . pMat];
      axesPrims = If[showAxes,
        Axes4D[
          axesLen,
          rMat,
          AxesOrigin -> axesOrig,
          AxesLabel -> axesLbl,
          AxesStyle -> axesSty,
          LabelStyle -> lblSty,
          "ProjectionMethod" -> pMat
        ],
        {}
      ];
      solidPrims = MapThread[
        Function[{pair, sty},
          {sty, GraphicsComplex[pair[[1]] . rm, Polygon[pair[[2]]]]}
        ],
        {prepared, styles}
      ];
      Graphics3D[{axesPrims, solidPrims}, Lighting -> lightingOpt, Sequence @@ g3dOpts]
    ]
  ]
];

End[];
