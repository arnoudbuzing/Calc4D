(* Render visual previews for ArnoudBuzing/Calc4D into images/ *)

PacletDirectoryLoad[FileNameJoin[{Directory[], "Calc4D"}]];
Needs["ArnoudBuzing`Calc4D`"];

imgDir = FileNameJoin[{Directory[], "images"}];
If[!DirectoryQ[imgDir], CreateDirectory[imgDir, CreateIntermediateDirectories -> True]];

UsingFrontEnd[
  (* Helper to export clean PNGs *)
  exportPNG[name_String, expr_, size_ : {600, 460}] := Module[{path, img},
    path = FileNameJoin[{imgDir, name}];
    img = Rasterize[Show[expr, ImageSize -> size], ImageResolution -> 144];
    Export[path, img, "PNG"];
    Print["Exported ", path, " -> ", ImageDimensions[img]];
  ];

  (* 1. Hero image: {Sqrt[z], -Sqrt[z]} Riemann surface in 4D *)
  heroGraphic = ComplexFunctionPlot[
    {Sqrt[z], -Sqrt[z]},
    {z, -1.2 - 1.2 I, 1.2 + 1.2 I},
    PlotPoints -> {22, 22},
    PlotStyle -> {
      Directive[RGBColor[0.18, 0.45, 0.78], Opacity[0.72]],
      Directive[RGBColor[0.92, 0.50, 0.16], Opacity[0.72]]
    },
    MeshStyle -> Directive[GrayLevel[0.22], Opacity[0.35]],
    "ShowAxes" -> True,
    "AxesLength" -> 2.1,
    "RotationAngles" -> {0.55, 0.35, 0.65, 0.25, -0.35, 0.15},
    ViewPoint -> {2.6, 1.7, 1.3},
    PlotRange -> All,
    Background -> White
  ];
  exportPNG["hero.png", heroGraphic, {760, 460}];

  (* 2. ComplexFunctionPlot: z^2 and tangent plane at 0.5 - 0.5 I *)
  f[z_] := z^2;
  z0 = 0.5 - 0.5 I;
  gCFP = ComplexFunctionPlot[
    {f[z], f[z0] + f'[z0] * (z - z0)},
    {z, -1 - I, 1 + I},
    PlotPoints -> {18, 18},
    PlotStyle -> {
      Directive[RGBColor[0.23, 0.49, 0.77], Opacity[0.8]],
      Directive[RGBColor[0.90, 0.58, 0.15], Opacity[0.75]]
    },
    "ShowAxes" -> True,
    "AxesLength" -> 2.0,
    "RotationAngles" -> {0.35, -0.25, 0.40, 0.0, 0.0, 0.0},
    Epilog -> {
      Graphics3D[{Black, AbsolutePointSize[8], Point[{z0, f[z0]}]}]
    },
    Background -> White
  ];
  exportPNG["complex_function_plot.png", gCFP];

  (* 3. ComplexParametricFunctionPlot: {Cos[z], Sin[z]} *)
  gCPFP = ComplexParametricFunctionPlot[
    {Cos[z], Sin[z]},
    {z, -Pi - (Pi/2) * I, Pi + (Pi/2) * I},
    PlotPoints -> {36, 16},
    PlotStyle -> Directive[RGBColor[0.18, 0.55, 0.58], Opacity[0.85]],
    MeshStyle -> Directive[GrayLevel[0.25], Opacity[0.35]],
    "ShowAxes" -> True,
    "AxesLength" -> 3.2,
    "RotationAngles" -> {0.4, 0.2, 0.45, 0.1, 0.0, 0.0},
    Background -> White
  ];
  exportPNG["complex_parametric_plot.png", gCPFP];

  (* 4. Singularity handling: 1/z with even PlotPoints -> {20, 20} and contour vectors *)
  curve[t_] := {Exp[I * t], Exp[-I * t]};
  beta[t_] := {0, I};
  gSing = ComplexFunctionPlot[
    1/z,
    {z, -1.5 - 1.5 I, 1.5 + 1.5 I},
    PlotPoints -> {20, 20},
    PlotStyle -> Directive[RGBColor[0.36, 0.52, 0.74], Opacity[0.65]],
    MeshStyle -> Directive[GrayLevel[0.3], Opacity[0.4]],
    PlotRange -> {{-3, 3}, {-3, 3}, {-3, 3}},
    "ShowAxes" -> True,
    "AxesLength" -> 2.2,
    "RotationAngles" -> {0.3, 0.35, 0.2, 0.0, 0.0, 0.0},
    Epilog -> {
      Curve4D[curve[t], {t, 0, 2 * Pi}, PlotStyle -> Directive[RGBColor[0.1, 0.25, 0.75], Thick]],
      Graphics3D[Table[{Arrowheads[0.03], RGBColor[0.1, 0.65, 0.25], Arrow[{curve[t], curve[t] + 0.3 * beta[t]}]}, {t, 0, 2 * Pi, Pi/8}]]
    },
    Background -> White
  ];
  exportPNG["complex_singularity.png", gSing];

  (* 5. SolidPlot3D: translucent exterior boundary skins *)
  gS3D = SolidPlot3D[
    {{u, v, w}, {u * v + 1.5, u + w, v + w}},
    {u, -1, 1}, {v, -1, 1}, {w, -1, 1},
    PlotPoints -> {{10, 10, 10}, {8, 8, 8}},
    PlotStyle -> {
      Directive[RGBColor[0.85, 0.28, 0.25], Opacity[0.55]],
      Directive[RGBColor[0.24, 0.48, 0.80], Opacity[0.55]]
    },
    Boxed -> False,
    Background -> White
  ];
  exportPNG["solid_plot_3d.png", gS3D];

  (* 6. SolidPlot4D: 4D paraboloid solid *)
  gS4D = SolidPlot4D[
    {u, v, w, u^2 + v^2 + w^2},
    {u, -1, 1}, {v, -1, 1}, {w, -1, 1},
    PlotPoints -> {8, 8, 8},
    PlotStyle -> Directive[RGBColor[0.32, 0.56, 0.78], Opacity[0.55]],
    "ShowAxes" -> True,
    "AxesLength" -> {2.0, 2.0, 2.2, 3.8},
    "RotationAngles" -> {0.3, 0.2, 0.45, 0.15, 0.0, 0.0},
    Background -> White
  ];
  exportPNG["solid_plot_4d.png", gS4D];
];

Print["All gallery images exported successfully."];
