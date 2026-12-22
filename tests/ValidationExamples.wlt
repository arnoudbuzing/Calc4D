(* Numerical validation checks matching Validation.nb and key Calc4D.nb workflows *)

VerificationTest[
  Module[{x, y, t1 = -1/2, t2 = 1},
    x[t_] := t;
    y[t_] := t^2;
    Integrate[y[t] * x'[t], {t, t1, t2}]
  ],
  3/8,
  TestID -> "validation-area-under-curve"
]

VerificationTest[
  Module[{x, y, z},
    x[t_] := Cos[t];
    y[t_] := Sin[t];
    z[t_] := t;
    Integrate[Sqrt[x'[t]^2 + y'[t]^2 + z'[t]^2], {t, 0, 2 * Pi}]
  ],
  2 * Sqrt[2] * Pi,
  TestID -> "validation-helix-arc-length"
]

VerificationTest[
  Module[{phi0, phi},
    phi0[u_, v_] := {v * Cos[u], v * Sin[u], 0};
    phi[u_, v_] := {v * Cos[u], v * Sin[u], u};
    Integrate[
      Norm[Cross[phi[u, v] - phi0[u, v], Cross[D[s * phi0[u, v] + (1 - s) * phi[u, v], u], D[s * phi0[u, v] + (1 - s) * phi[u, v], v]]]],
      {u, 0, 2 * Pi}, {v, 0, 1}, {s, 0, 1}
    ]
  ],
  Pi^2,
  TestID -> "validation-helicoid-ruled-volume"
]

VerificationTest[
  Module[{phi, phiU, phiV, sArea},
    phi[u_, v_] := {v * Cos[u], v * Sin[u], u};
    phiU[u_, v_] := Derivative[1, 0][phi][u, v];
    phiV[u_, v_] := Derivative[0, 1][phi][u, v];
    sArea = Integrate[Norm[Cross[phiU[u, v], phiV[u, v]]], {u, 0, 2 * Pi}, {v, 0, 1}];
    Chop[N[sArea] - N[Pi * (Sqrt[2] + ArcSinh[1])]]
  ],
  0,
  TestID -> "validation-helicoid-surface-area"
]

VerificationTest[
  ContourIntegrate[1/z, z \[Element] Circle[]],
  2 * Pi * I,
  TestID -> "validation-contour-integral-1-over-z"
]

VerificationTest[
  Module[{g, f, z0},
    f[z_] := z^2;
    z0 = 0.5 - 0.5 I;
    g = ComplexFunctionPlot[
      {f[z], f[z0] + f'[z0] * (z - z0)},
      {z, -1 - I, 1 + I},
      PlotPoints -> {8, 8},
      "ShowAxes" -> True,
      "AxesLength" -> 2,
      "RotationAngles" -> {0.35, -0.25, 0.4, 0, 0, 0},
      Epilog -> {Point[{z0, f[z0]}]}
    ];
    Head[g] === Graphics3D && Count[g, _GraphicsComplex, Infinity] === 2
  ],
  True,
  TestID -> "workflow-complex-derivative-tangent-plane"
]

VerificationTest[
  Module[{g, alpha},
    alpha[z_] := {Cos[z], Sin[z]};
    g = ComplexParametricFunctionPlot[
      alpha[z],
      {z, -1 - I, 1 + I},
      PlotPoints -> {8, 8},
      "ShowAxes" -> True,
      "AxesLength" -> 2,
      "RotationAngles" -> {0.4, 0.2, 0.5, 0.1, 0, 0},
      Epilog -> {
        Point[alpha[0.5 - 0.5 I]],
        RuledSurface4D[alpha[0.5 - 0.5 I] + (t + I * s) * alpha'[0.5 - 0.5 I], {t, -1, 1}, {s, -1, 1}]
      }
    ];
    Head[g] === Graphics3D
  ],
  True,
  TestID -> "workflow-complex-parametric-tangent"
]

VerificationTest[
  Module[{g, curve, beta, colorFromSign},
    curve[t_] := {Exp[I * t], Exp[-I * t]};
    beta[t_] := {0, I};
    colorFromSign[t_] := If[Im[beta[t][[2]]] >= 0, Green, Red];
    g = ComplexFunctionPlot[
      1/z,
      {z, -1.5 - 1.5 I, 1.5 + 1.5 I},
      PlotPoints -> {12, 12},
      PlotRange -> {{-3, 3}, {-3, 3}, {-3, 3}},
      "ShowAxes" -> True,
      "AxesLength" -> 2,
      "RotationAngles" -> {0.3, 0.4, 0.2, 0, 0, 0},
      Epilog -> {
        Curve4D[curve[t], {t, 0, 2 * Pi}, PlotStyle -> Blue],
        Graphics3D[Table[{Arrowheads[0.03], colorFromSign[t], Arrow[{curve[t], curve[t] + 0.2 * beta[t]}]}, {t, 0, 2 * Pi, Pi/8}]]
      }
    ];
    Head[g] === Graphics3D && FreeQ[g, ComplexInfinity | Indeterminate]
  ],
  True,
  TestID -> "workflow-complex-contour-integral"
]
