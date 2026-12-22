(* Regression tests for ComplexFunctionPlot, ComplexParametricFunctionPlot, Curve4D, and RuledSurface4D *)

VerificationTest[
  {Length[Options[ComplexFunctionPlot]] > 0, Length[Options[ComplexParametricFunctionPlot]] > 0},
  {True, True},
  TestID -> "complex-plots-options-declared"
]

VerificationTest[
  Module[{g = ComplexFunctionPlot[z^2, {z, -1 - I, 1 + I}, "RotationAngles" -> {0.2, 0.3, 0.4, 0, 0, 0}]},
    Head[g] === Graphics3D && !FreeQ[g, _GraphicsComplex]
  ],
  True,
  TestID -> "complex-function-plot-static"
]

VerificationTest[
  Module[{m = ComplexFunctionPlot[z^2, {z, -1 - I, 1 + I}, PlotPoints -> {4, 4}], leaked},
    leaked = Cases[
      m,
      s_Symbol /; MemberQ[
        {"prepared", "styles", "baseFaces", "pts4DLists", "pMat", "rMat", "epilogExpr"},
        First[StringSplit[SymbolName[Unevaluated[s]], "$"]]
      ] && StringMatchQ[SymbolName[Unevaluated[s]], "*$" ~~ DigitCharacter ..],
      Infinity
    ];
    Head[m] === Manipulate && leaked === {}
  ],
  True,
  TestID -> "complex-function-plot-interactive-no-leaked-temps"
]

VerificationTest[
  Module[{z = 5, g, pts},
    g = ComplexFunctionPlot[z^2, {z, -1 - I, 1 + I}, PlotPoints -> {2, 2}, "RotationAngles" -> {0, 0, 0, 0, 0, 0}];
    pts = First[Cases[g, GraphicsComplex[p_, _] :> p, Infinity]];
    (* If z=5 leaked, all points would be identical; with HoldAll z^2 varies over domain *)
    Length[DeleteDuplicates[Round[pts, 10^-6]]] > 4
  ],
  True,
  TestID -> "complex-function-plot-holdall-bound-var"
]

VerificationTest[
  {
    Head[ComplexFunctionPlot[z^2, {z, -1 - I, 1 + I}, PlotPoints -> 4, "RotationAngles" -> {0, 0, 0, 0, 0, 0}]],
    Head[ComplexFunctionPlot[z^2, {z, -1 - I, 1 + I}, PlotPoints -> {4, 6}, "RotationAngles" -> {0, 0, 0, 0, 0, 0}]],
    Head[ComplexFunctionPlot[z^2, {z, -1 - I, 1 + I}, PlotPoints -> 4 + 5 I, "RotationAngles" -> {0, 0, 0, 0, 0, 0}]],
    Head[ComplexFunctionPlot[z^2, {z, -1 - I, 1 + I}, PlotPoints -> {4 + 5 I}, "RotationAngles" -> {0, 0, 0, 0, 0, 0}]]
  },
  {Graphics3D, Graphics3D, Graphics3D, Graphics3D},
  TestID -> "complex-function-plot-plotpoints-formats"
]

VerificationTest[
  Module[{g = ComplexFunctionPlot[z^2, {z, -1 - I, 1 + I}, PlotPoints -> {3, 3}, PlotStyle -> {Red, Opacity[0.5]}, "RotationAngles" -> {0, 0, 0, 0, 0, 0}]},
    !FreeQ[g, Directive[Red, Opacity[0.5]]]
  ],
  True,
  TestID -> "complex-function-plot-single-style-list-preserved"
]

VerificationTest[
  Module[{g = ComplexFunctionPlot[{z^2, z^3, z}, {z, -1 - I, 1 + I}, PlotPoints -> {3, 3}, PlotStyle -> {Red, Blue}, "RotationAngles" -> {0, 0, 0, 0, 0, 0}]},
    Count[g, _GraphicsComplex, Infinity] === 3 && !FreeQ[g, Red] && !FreeQ[g, Blue]
  ],
  True,
  TestID -> "complex-function-plot-multi-style-cycling"
]

VerificationTest[
  Module[{g = ComplexFunctionPlot[1/z, {z, -1 - I, 1 + I}, PlotPoints -> {10, 10}, "RotationAngles" -> {0, 0, 0, 0, 0, 0}]},
    Head[g] === Graphics3D && FreeQ[g, ComplexInfinity | Indeterminate | DirectedInfinity]
  ],
  True,
  TestID -> "complex-function-plot-singularity-even-grid"
]

VerificationTest[
  Module[{g = ComplexFunctionPlot[z^2, {z, -1 - I, 1 + I}, PlotPoints -> {3, 3}, Mesh -> None, "RotationAngles" -> {0, 0, 0, 0, 0, 0}]},
    !FreeQ[g, EdgeForm[None]]
  ],
  True,
  TestID -> "complex-function-plot-mesh-none"
]

VerificationTest[
  Module[{g},
    g = ComplexFunctionPlot[
      z^2,
      {z, -1 - I, 1 + I},
      PlotPoints -> {3, 3},
      "RotationAngles" -> {0, 0, 0, 0, 0, 0},
      ShowAxes -> True,
      AxesLength -> 2
    ];
    Head[g] === Graphics3D && Count[g, _Text, Infinity] === 4
  ],
  True,
  TestID -> "complex-function-plot-legacy-symbol-options"
]

VerificationTest[
  Module[{g, ruledPart},
    g = ComplexFunctionPlot[
      z^2,
      {z, -1 - I, 1 + I},
      PlotPoints -> {3, 3},
      "RotationAngles" -> {0, 0, 0, 0, 0, 0},
      Epilog -> {
        Point[{0, 0}],
        Point[{{0, 0}, {1, 1 + I}}],
        Line[{{0, 0, 0, 0}, {1, 0, 0, 0}}],
        Arrow[{{0, 0}, {1, 1}}],
        Curve4D[{Exp[I t], Exp[2 I t]}, {t, 0, 2 Pi}, PlotStyle -> Blue],
        RuledSurface4D[(1 - s) * {t, 0} + s * {t, t^2}, {t, 0, 1}, {s, 0, 1}, PlotStyle -> Red, Mesh -> All]
      }
    ];
    Head[g] === Graphics3D && !FreeQ[g, Red | RGBColor[1, 0, 0]] && !FreeQ[g, Blue | RGBColor[0, 0, 1]] && Count[g, _Arrow, Infinity] >= 1
  ],
  True,
  TestID -> "complex-function-plot-epilog-and-opt-precedence"
]

VerificationTest[
  Module[{g},
    g = ComplexFunctionPlot[
      z^2,
      {z, -1 - I, 1 + I},
      PlotPoints -> {3, 3},
      "RotationAngles" -> {0, 0, 0, 0, 0, 0},
      Epilog -> {
        RuledSurface4D[{t + I s, t^2}, {t, 0, 1}, {s, 0, 1}, PlotStyle -> Green, Mesh -> 4]
      }
    ];
    !FreeQ[g, Green | RGBColor[0, 1, 0]] && Length[Cases[g, _Line, Infinity]] > 0
  ],
  True,
  TestID -> "ruled-surface-4d-user-options-override-defaults"
]

VerificationTest[
  Module[{g},
    g = ComplexParametricFunctionPlot[
      {Cos[z], Sin[z]},
      {z, -Pi - I, Pi + I},
      PlotPoints -> {6, 4},
      "RotationAngles" -> {0.1, 0.2, 0.3, 0, 0, 0},
      "ShowAxes" -> True
    ];
    Head[g] === Graphics3D && Count[g, _GraphicsComplex, Infinity] === 1
  ],
  True,
  TestID -> "complex-parametric-plot-static"
]

VerificationTest[
  Module[{g},
    g = ComplexParametricFunctionPlot[
      {{Cos[z], Sin[z]}, {z, z^2}},
      {z, -1 - I, 1 + I},
      PlotPoints -> {4, 4},
      "RotationAngles" -> {0, 0, 0, 0, 0, 0}
    ];
    Head[g] === Graphics3D && Count[g, _GraphicsComplex, Infinity] === 2
  ],
  True,
  TestID -> "complex-parametric-plot-multiple"
]

VerificationTest[
  Module[{z = 9, g, pts},
    g = ComplexParametricFunctionPlot[
      {z, z^2},
      {z, -1 - I, 1 + I},
      PlotPoints -> {2, 2},
      "RotationAngles" -> {0, 0, 0, 0, 0, 0}
    ];
    pts = First[Cases[g, GraphicsComplex[p_, _] :> p, Infinity]];
    Length[DeleteDuplicates[Round[pts, 10^-6]]] > 4
  ],
  True,
  TestID -> "complex-parametric-plot-holdall-bound-var"
]

VerificationTest[
  ComplexFunctionPlot[z^2, {z, -1 - I, 1 + I}, PlotPoints -> {0, 5}],
  $Failed,
  {ComplexFunctionPlot::badpp},
  TestID -> "complex-function-plot-bad-plotpoints"
]
