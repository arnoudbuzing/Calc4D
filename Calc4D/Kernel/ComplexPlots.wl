(* ::Package:: *)

Begin["`Private`"];

(* -- Complex Plot Option & Argument Helpers -- *)

$complexPlotOptions = {
  PlotPoints -> {15, 15},
  PlotStyle -> Automatic,
  Mesh -> All,
  MeshStyle -> Gray,
  "ShowAxes" -> False,
  "AxesLength" -> 1,
  AxesOrigin -> {0, 0},
  AxesLabel -> {"Re(z)", "Im(z)", "Re(w)", "Im(w)"},
  AxesStyle -> Directive[Black],
  LabelStyle -> Directive[14, Italic, FontFamily -> "Times"],
  "RotationAngles" -> Automatic,
  "ProjectionMethod" -> "Axonometric",
  Epilog -> None,
  PlotRange -> All,
  Lighting -> "Neutral",
  Boxed -> False,
  Axes -> False
};

Options[ComplexFunctionPlot] = $complexPlotOptions;
Options[ComplexParametricFunctionPlot] = $complexPlotOptions;

SetAttributes[ComplexFunctionPlot, HoldAll];
SetAttributes[ComplexParametricFunctionPlot, HoldAll];

SyntaxInformation[ComplexFunctionPlot] = {
  "ArgumentsPattern" -> {_, {_, _, _}, OptionsPattern[]},
  "LocalVariables" -> {"Plot", {2, 2}}
};

SyntaxInformation[ComplexParametricFunctionPlot] = {
  "ArgumentsPattern" -> {_, {_, _, _}, OptionsPattern[]},
  "LocalVariables" -> {"Plot", {2, 2}}
};

ComplexFunctionPlot::badpp =
  "Invalid PlotPoints specification `1`. Expected an integer, {nx, ny}, or complex number nx + I ny.";
ComplexFunctionPlot::badang =
  "Invalid \"RotationAngles\" specification `1`. Expected Automatic or a list of 6 real numbers.";
ComplexParametricFunctionPlot::badpp = ComplexFunctionPlot::badpp;
ComplexParametricFunctionPlot::badang = ComplexFunctionPlot::badang;

parseComplexPlotPoints[n_Integer, _Symbol] /; n >= 1 := {n, n};
parseComplexPlotPoints[{nx_Integer, ny_Integer}, _Symbol] /; nx >= 1 && ny >= 1 := {nx, ny};
parseComplexPlotPoints[c_Complex, _Symbol] /; IntegerQ[Re[c]] && IntegerQ[Im[c]] && Re[c] >= 1 && Im[c] >= 1 :=
  {Re[c], Im[c]};
parseComplexPlotPoints[{c_Complex}, headSym_Symbol] := parseComplexPlotPoints[c, headSym];
parseComplexPlotPoints[{r_Integer}, _Symbol] /; r >= 1 := {r, r};
parseComplexPlotPoints[other_, headSym_Symbol] := (Message[headSym::badpp, other]; $Failed);

safeEval4D[expr_] := Module[{val},
  val = Quiet[N[expr], {Power::infy, Infinity::indet, N::meprec}];
  If[realFinite4DQ[val], val, {Indeterminate, Indeterminate, Indeterminate, Indeterminate}]
];

(* -- Epilog Transformation (4D -> 3D) -- *)

projectEpilogPoint[p_List, rm_?MatrixQ] := Module[{p4 = toPoint4D[p]},
  If[realFinite4DQ[p4], N[p4] . rm, p]
];

projectEpilogPoint[other_, _] := other;

transformEpilog[None, _, _] := {};
transformEpilog[{}, _, _] := {};

transformEpilog[epilogExpr_, rMat_?MatrixQ, pMat_?MatrixQ] :=
  Module[{rm = N[rMat . pMat], rawList, converted, loosePrims, graphicsItems},
    rawList = If[ListQ[epilogExpr], epilogExpr, {epilogExpr}];
    converted = Map[
      Function[item,
        Replace[item, {
          Curve4D[expr_, dom_List, cOpts___] :>
            With[{projExpr = Quiet[toPoint4D[expr] . rm]},
              ParametricPlot3D[projExpr, dom, cOpts, MaxRecursion -> 1]
            ],
          RuledSurface4D[expr_, dom1_List, dom2_List, rOpts___] :>
            With[{projExpr = Quiet[toPoint4D[expr] . rm]},
              ParametricPlot3D[projExpr, dom1, dom2, rOpts, MaxRecursion -> 1, PlotStyle -> Opacity[0.5], Mesh -> None]
            ],
          (h_Symbol /; h === Graphics3D || SymbolName[h] === "Primitive")[body_, gOpts___] :>
            Graphics3D[
              body /. {
                Point[pts : {__List}, pRest___] :>
                  Point[Map[projectEpilogPoint[#, rm] &, pts], pRest],
                Point[p_List, pRest___] :>
                  Point[projectEpilogPoint[p, rm], pRest],
                Arrow[pts : {__List}, aRest___] :>
                  Arrow[Map[projectEpilogPoint[#, rm] &, pts], aRest],
                Line[pts : {__List}, lRest___] /; VectorQ[First[pts], NumericQ] :>
                  Line[Map[projectEpilogPoint[#, rm] &, pts], lRest],
                Line[multi : {{__List} ..}, lRest___] :>
                  Line[Map[Function[poly, Map[Function[pt, projectEpilogPoint[pt, rm]], poly]], multi], lRest]
              },
              gOpts
            ],
          Point[pts : {__List}, pRest___] :>
            Point[Map[projectEpilogPoint[#, rm] &, pts], pRest],
          Point[p_List, pRest___] :>
            Point[projectEpilogPoint[p, rm], pRest],
          Arrow[pts : {__List}, aRest___] :>
            Arrow[Map[projectEpilogPoint[#, rm] &, pts], aRest],
          Line[pts : {__List}, lRest___] /; VectorQ[First[pts], NumericQ] :>
            Line[Map[projectEpilogPoint[#, rm] &, pts], lRest],
          Line[multi : {{__List} ..}, lRest___] :>
            Line[Map[Function[poly, Map[Function[pt, projectEpilogPoint[pt, rm]], poly]], multi], lRest]
        }]
      ],
      rawList
    ];
    graphicsItems = Cases[converted, _Graphics3D];
    loosePrims = DeleteCases[converted, _Graphics3D];
    If[loosePrims === {},
      graphicsItems,
      Append[graphicsItems, Graphics3D[loosePrims]]
    ]
  ];

(* -- Shared Rendering Core -- *)

buildComplexPlot[
  headSym_Symbol,
  pts4DLists_List,
  gridDims_List,
  normOpts_List
] := Module[
  {
    styles, meshOpt, meshStyle, edgeDir, showAxes, axesLen, axesOrig,
    axesLbl, axesSty, lblSty, rotAnglesOpt, angles, projMethod, pMat,
    epilogExpr, lightingOpt, g3dOpts, baseFaces, prepared, renderFrame
  },
  styles = normalizePlotStyles[OptionValue[{headSym, Graphics3D}, normOpts, PlotStyle], Length[pts4DLists]];
  meshOpt = OptionValue[{headSym, Graphics3D}, normOpts, Mesh];
  meshStyle = OptionValue[{headSym, Graphics3D}, normOpts, MeshStyle];
  edgeDir = If[meshOpt === None || meshOpt === False, EdgeForm[None], EdgeForm[meshStyle]];
  showAxes = TrueQ[OptionValue[{headSym, Graphics3D}, normOpts, "ShowAxes"]];
  axesLen = OptionValue[{headSym, Graphics3D}, normOpts, "AxesLength"];
  axesOrig = OptionValue[{headSym, Graphics3D}, normOpts, AxesOrigin];
  axesLbl = OptionValue[{headSym, Graphics3D}, normOpts, AxesLabel];
  axesSty = OptionValue[{headSym, Graphics3D}, normOpts, AxesStyle];
  lblSty = OptionValue[{headSym, Graphics3D}, normOpts, LabelStyle];
  rotAnglesOpt = OptionValue[{headSym, Graphics3D}, normOpts, "RotationAngles"];
  angles = parseAnglesOption[rotAnglesOpt];
  If[angles === Null,
    Message[headSym::badang, rotAnglesOpt];
    Return[$Failed]
  ];
  projMethod = OptionValue[{headSym, Graphics3D}, normOpts, "ProjectionMethod"];
  pMat = projectionMatrix[projMethod];
  If[pMat === $Failed, Return[$Failed]];
  epilogExpr = OptionValue[{headSym, Graphics3D}, normOpts, Epilog];
  lightingOpt = OptionValue[{headSym, Graphics3D}, normOpts, Lighting];
  g3dOpts = Join[
    FilterRules[normOpts, DeleteCases[First /@ Options[Graphics3D], Epilog | Lighting | AxesLabel | AxesStyle | LabelStyle | AxesOrigin]],
    {
      Boxed -> OptionValue[{headSym, Graphics3D}, normOpts, Boxed],
      Axes -> OptionValue[{headSym, Graphics3D}, normOpts, Axes],
      PlotRange -> OptionValue[{headSym, Graphics3D}, normOpts, PlotRange]
    }
  ];
  baseFaces = surfaceFaceIndices[gridDims];
  prepared = Map[
    filterValidFaces[#, baseFaces, realFinite4DQ] &,
    pts4DLists
  ];
  renderFrame = Function[thetaList,
    Module[{rMat, rm, surfacePrims, axesPrims, mainG3D, epilogItems},
      rMat = N[RotationMatrix4D[thetaList]];
      rm = N[rMat . pMat];
      surfacePrims = MapThread[
        Function[{pair, sty},
          {sty, edgeDir, GraphicsComplex[pair[[1]] . rm, Polygon[pair[[2]]]]}
        ],
        {prepared, styles}
      ];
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
      mainG3D = Graphics3D[{axesPrims, surfacePrims}, Lighting -> lightingOpt];
      epilogItems = transformEpilog[epilogExpr, rMat, pMat];
      Show[Sequence @@ Prepend[epilogItems, mainG3D], Sequence @@ g3dOpts]
    ]
  ];
  If[angles === Automatic,
    With[
      {
        prepData = prepared,
        styData = styles,
        ed = edgeDir,
        sa = showAxes,
        al = axesLen,
        ao = axesOrig,
        alb = axesLbl,
        ast = axesSty,
        lst = lblSty,
        pm = N[pMat],
        epi = epilogExpr,
        lgt = lightingOpt,
        go = g3dOpts
      },
      Manipulate[
        With[{rMat = N[RotationMatrix4D[{t1, t2, t3, t4, t5, t6}]]},
          With[{rm = rMat . pm},
            Show[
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
                      {sty, ed, GraphicsComplex[pair[[1]] . rm, Polygon[pair[[2]]]]}
                    ],
                    {prepData, styData}
                  ]
                },
                Lighting -> lgt
              ],
              Sequence @@ transformEpilog[epi, rMat, pm],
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
    renderFrame[angles]
  ]
];

(* -- Public Functions -- *)

ComplexFunctionPlot[ff_, {z_Symbol, zmin_, zmax_}, opts : OptionsPattern[{ComplexFunctionPlot, Graphics3D}]] :=
  Module[{normOpts, z0, z1, x0, y0, x1, y1, pp, pp0, pp1, xs, ys, sym, evalF, functions, pts4DLists},
    normOpts = normalizeOptions[{opts}];
    {z0, z1} = {zmin, zmax};
    {x0, y0, x1, y1} = N[Flatten[ReIm[{z0, z1}]]];
    pp = parseComplexPlotPoints[OptionValue[{ComplexFunctionPlot, Graphics3D}, normOpts, PlotPoints], ComplexFunctionPlot];
    If[pp === $Failed, Return[$Failed]];
    {pp0, pp1} = pp;
    xs = Subdivide[x0, x1, pp0];
    ys = Subdivide[y0, y1, pp1];
    evalF = ReleaseHold[HoldComplete[ff] /. HoldPattern[z] -> sym];
    functions = If[ListQ[evalF], evalF, {evalF}];
    pts4DLists = Map[
      Function[expr,
        Flatten[
          Outer[
            Function[{xVal, yVal},
              With[{wVal = Quiet[N[expr /. sym -> (xVal + I * yVal)], {Power::infy, Infinity::indet, N::meprec}]},
                safeEval4D[{xVal, yVal, Re[wVal], Im[wVal]}]
              ]
            ],
            xs,
            ys
          ],
          1
        ]
      ],
      functions
    ];
    buildComplexPlot[ComplexFunctionPlot, pts4DLists, {pp0 + 1, pp1 + 1}, normOpts]
  ];

ComplexParametricFunctionPlot[ff_, {z_Symbol, zmin_, zmax_}, opts : OptionsPattern[{ComplexParametricFunctionPlot, Graphics3D}]] :=
  Module[{normOpts, z0, z1, x0, y0, x1, y1, pp, pp0, pp1, xs, ys, sym, evalF, functions, pts4DLists},
    normOpts = normalizeOptions[{opts}];
    {z0, z1} = {zmin, zmax};
    {x0, y0, x1, y1} = N[Flatten[ReIm[{z0, z1}]]];
    pp = parseComplexPlotPoints[OptionValue[{ComplexParametricFunctionPlot, Graphics3D}, normOpts, PlotPoints], ComplexParametricFunctionPlot];
    If[pp === $Failed, Return[$Failed]];
    {pp0, pp1} = pp;
    xs = Subdivide[x0, x1, pp0];
    ys = Subdivide[y0, y1, pp1];
    evalF = ReleaseHold[HoldComplete[ff] /. HoldPattern[z] -> sym];
    functions = If[MatchQ[evalF, {{_, _} ..}], evalF, {evalF}];
    pts4DLists = Map[
      Function[pair,
        Flatten[
          Outer[
            Function[{xVal, yVal},
              With[{sVal = xVal + I * yVal},
                With[{wPair = Quiet[N[pair /. sym -> sVal], {Power::infy, Infinity::indet, N::meprec}]},
                  safeEval4D[{Re[wPair[[1]]], Im[wPair[[1]]], Re[wPair[[2]]], Im[wPair[[2]]]}]
                ]
              ]
            ],
            xs,
            ys
          ],
          1
        ]
      ],
      functions
    ];
    buildComplexPlot[ComplexParametricFunctionPlot, pts4DLists, {pp0 + 1, pp1 + 1}, normOpts]
  ];

End[];
