(* Regression tests for SolidPlot3D and SolidPlot4D *)

VerificationTest[
  {Length[Options[SolidPlot3D]] > 0, Length[Options[SolidPlot4D]] > 0},
  {True, True},
  TestID -> "solid-plots-options-declared"
]

VerificationTest[
  Module[{g = SolidPlot3D[{u, v, w}, {u, -1, 1}, {v, -1, 1}, {w, -1, 1}, PlotPoints -> 4]},
    Head[g] === Graphics3D &&
      Length[First[Cases[g, GraphicsComplex[pts_, _] :> pts, Infinity]]] === 64 &&
      Length[Cases[g, GraphicsComplex[_, Polygon[f_]] :> f, Infinity][[1]]] === 54
  ],
  True,
  TestID -> "solid-plot-3d-scalar-plotpoints-exterior"
]

VerificationTest[
  Module[{g = SolidPlot3D[{u, v, w}, {u, -1, 1}, {v, -1, 1}, {w, -1, 1}, PlotPoints -> 4, "IncludeInteriorFaces" -> True]},
    Length[Cases[g, GraphicsComplex[_, Polygon[f_]] :> f, Infinity][[1]]] === 108
  ],
  True,
  TestID -> "solid-plot-3d-interior-faces"
]

VerificationTest[
  Module[{u = 99, g, pts},
    g = SolidPlot3D[{u, v, w}, {u, -1, 1}, {v, -1, 1}, {w, -1, 1}, PlotPoints -> 3];
    pts = First[Cases[g, GraphicsComplex[p_, _] :> p, Infinity]];
    Min[pts] < 0 && Max[pts] > 0
  ],
  True,
  TestID -> "solid-plot-3d-holdall-bound-var"
]

VerificationTest[
  Module[{g = SolidPlot3D[{{u, v, w}, {u + 2, v, w}}, {u, -1, 1}, {v, -1, 1}, {w, -1, 1}, PlotPoints -> {{3, 3, 3}, {4, 4, 4}}]},
    Count[g, _GraphicsComplex, Infinity] === 2
  ],
  True,
  TestID -> "solid-plot-3d-multiple-solids"
]

VerificationTest[
  Module[{g = SolidPlot4D[{u, v, w, u^2 + v^2 + w^2}, {u, -1, 1}, {v, -1, 1}, {w, -1, 1}, PlotPoints -> 3, "ShowAxes" -> True, AxesOrigin -> {0, 0, 0, 0}, "RotationAngles" -> {0.2, 0.3, 0.4, 0, 0, 0}]},
    Head[g] === Graphics3D &&
      FreeQ[g, HoldPattern[Graphics3D[{___, Lighting -> _, ___}]]] &&
      Count[g, _Text, Infinity] === 4 &&
      Count[g, _GraphicsComplex, Infinity] === 1
  ],
  True,
  TestID -> "solid-plot-4d-static-no-lighting-bug"
]

VerificationTest[
  Module[{m, leaked},
    Clear[Global`R];
    m = SolidPlot4D[{u, v, w, u^2}, {u, -1, 1}, {v, -1, 1}, {w, -1, 1}, PlotPoints -> 2];
    leaked = Cases[
      m,
      s_Symbol /; MemberQ[
        {"prepared", "styles", "pointsList", "pMat", "rMat", "flist"},
        First[StringSplit[SymbolName[Unevaluated[s]], "$"]]
      ] && StringMatchQ[SymbolName[Unevaluated[s]], "*$" ~~ DigitCharacter ..],
      Infinity
    ];
    Head[m] === Manipulate &&
      !ValueQ[Global`R] &&
      leaked === {} &&
      FreeQ[m, HoldPattern[Graphics3D[{___, Lighting -> _, ___}]]]
  ],
  True,
  TestID -> "solid-plot-4d-interactive-no-global-r-leak"
]

VerificationTest[
  Module[{g = SolidPlot4D[{u, v, w, u + v + w}, {u, -1, 1}, {v, -1, 1}, {w, -1, 1}, PlotPoints -> 3, PlotStyle -> {Red, Opacity[0.3]}, "RotationAngles" -> {0, 0, 0, 0, 0, 0}]},
    !FreeQ[g, Directive[Red, Opacity[0.3]]]
  ],
  True,
  TestID -> "solid-plot-4d-single-style-list"
]

VerificationTest[
  SolidPlot3D[{u, v, w}, {u, 0, 1}, {v, 0, 1}, {w, 0, 1}, PlotPoints -> 1],
  $Failed,
  {SolidPlot3D::badpp},
  TestID -> "solid-plot-3d-bad-plotpoints"
]

VerificationTest[
  SolidPlot4D[{u, v, w, u^2}, {u, 0, 1}, {v, 0, 1}, {w, 0, 1}, "RotationAngles" -> {1, 2}],
  $Failed,
  {SolidPlot4D::badang},
  TestID -> "solid-plot-4d-bad-rotation-angles"
]
