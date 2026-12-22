(* ::Package:: *)

BeginPackage["ArnoudBuzing`Calc4D`"];

RotationMatrix4D::usage =
  "RotationMatrix4D[{\!\(\*SubscriptBox[\(\[Theta]\), \(1\)]\), \!\(\*SubscriptBox[\(\[Theta]\), \(2\)]\), \!\(\*SubscriptBox[\(\[Theta]\), \(3\)]\), \!\(\*SubscriptBox[\(\[Theta]\), \(4\)]\), \!\(\*SubscriptBox[\(\[Theta]\), \(5\)]\), \!\(\*SubscriptBox[\(\[Theta]\), \(6\)]\)}] returns the 4\[Times]4 SO(4) rotation matrix formed by plane rotations in the xy, xz, xw, yz, yw, and zw planes.\nRotationMatrix4D[\!\(\*SubscriptBox[\(\[Theta]\), \(1\)]\), \!\(\*SubscriptBox[\(\[Theta]\), \(2\)]\), \!\(\*SubscriptBox[\(\[Theta]\), \(3\)]\), \!\(\*SubscriptBox[\(\[Theta]\), \(4\)]\), \!\(\*SubscriptBox[\(\[Theta]\), \(5\)]\), \!\(\*SubscriptBox[\(\[Theta]\), \(6\)]\)] accepts the six angles as separate arguments.";

Project4D::usage =
  "Project4D[pts] projects a 4D real vector, complex pair {z, w}, or array of 4D points into 3D using the default \"Axonometric\" projection.\nProject4D[pts, method] projects using method (\"Axonometric\", \"Tetrahedral\", \"Orthographic\", or a custom 4\[Times]3 numeric matrix).";

Axes4D::usage =
  "Axes4D[len] returns Graphics3D primitives for four labeled coordinate axes of length len projected from 4D.\nAxes4D[len, rMat] applies the 4\[Times]4 rotation matrix rMat before projecting.\nAxes4D[{a1, a2, a3, a4}, rMat, opts] draws axes of individual lengths a1, a2, a3, a4 with options.";

MakeMesh::usage =
  "MakeMesh[vl] converts a 2D array of 3D points vl into a list of finite quadrilateral vertex lists.";

MakePolygons::usage =
  "MakePolygons[vl] converts a 2D array of 3D points vl into a list of Polygon primitives.";

MakePolyhedrons::usage =
  "MakePolyhedrons[vl] converts a 3D array of 3D points vl into a GraphicsComplex representing the solid mesh.\nBy default only exterior boundary faces are emitted; use \"IncludeInteriorFaces\" -> True to include interior slice faces.";

Curve4D::usage =
  "Curve4D[expr, {t, tmin, tmax}, opts] represents a parametric curve in 4D inside the Epilog option of ComplexFunctionPlot and ComplexParametricFunctionPlot.";

RuledSurface4D::usage =
  "RuledSurface4D[expr, {t, tmin, tmax}, {s, smin, smax}, opts] represents a parametric surface in 4D inside the Epilog option of ComplexFunctionPlot and ComplexParametricFunctionPlot.";

ComplexFunctionPlot::usage =
  "ComplexFunctionPlot[f, {z, zmin, zmax}, opts] visualizes one or more complex functions f: \[DoubleStruckCapitalC] -> \[DoubleStruckCapitalC] as surfaces in \[DoubleStruckCapitalR]^4 projected to \[DoubleStruckCapitalR]^3.\nUse \"RotationAngles\" -> {\[Theta]1, \[Theta]2, \[Theta]3, \[Theta]4, \[Theta]5, \[Theta]6} for a static Graphics3D output or Automatic (default) for an interactive Manipulate.";

ComplexParametricFunctionPlot::usage =
  "ComplexParametricFunctionPlot[{f1, f2}, {z, zmin, zmax}, opts] visualizes one or more parametric complex mappings \[Alpha]: \[DoubleStruckCapitalC] -> \[DoubleStruckCapitalC]^2 as surfaces in \[DoubleStruckCapitalR]^4 projected to \[DoubleStruckCapitalR]^3.\nUse \"RotationAngles\" -> {\[Theta]1, \[Theta]2, \[Theta]3, \[Theta]4, \[Theta]5, \[Theta]6} for a static Graphics3D output or Automatic (default) for an interactive Manipulate.";

SolidPlot3D::usage =
  "SolidPlot3D[f, {u, u0, u1}, {v, v0, v1}, {w, w0, w1}, opts] visualizes one or more parametric solids F: \[DoubleStruckCapitalR]^3 -> \[DoubleStruckCapitalR]^3 using an exterior boundary mesh by default.";

SolidPlot4D::usage =
  "SolidPlot4D[f, {u, u0, u1}, {v, v0, v1}, {w, w0, w1}, opts] visualizes one or more parametric solids F: \[DoubleStruckCapitalR]^3 -> \[DoubleStruckCapitalR]^4 projected to \[DoubleStruckCapitalR]^3.\nUse \"RotationAngles\" -> {\[Theta]1, \[Theta]2, \[Theta]3, \[Theta]4, \[Theta]5, \[Theta]6} for a static Graphics3D output or Automatic (default) for an interactive Manipulate.";

Get["ArnoudBuzing`Calc4D`Projection`"];
Get["ArnoudBuzing`Calc4D`Mesh`"];
Get["ArnoudBuzing`Calc4D`ComplexPlots`"];
Get["ArnoudBuzing`Calc4D`SolidPlots`"];

EndPackage[];
