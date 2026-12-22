# Calc4D

**Calc4D** (`ArnoudBuzing/Calc4D`) is a Wolfram Language paclet for the geometric visualization of limits, derivatives, integrals, complex surfaces, and parametric solids in 3D and 4D space.

It implements six-plane SO(4) rotation matrices and configurable 4D-to-3D projections (`"Axonometric"`, `"Tetrahedral"`, `"Orthographic"`, or a custom 4×3 matrix), with both interactive `Manipulate` exploration and static composable `Graphics3D` outputs.

![Calc4D hero preview: both branches of Sqrt[z] in 4D](images/hero.png)

## Installation

Install directly from the latest [GitHub Release](https://github.com/arnoudbuzing/Calc4D/releases/tag/v1.0.0):

```wl
PacletInstall["https://github.com/arnoudbuzing/Calc4D/releases/download/v1.0.0/ArnoudBuzing__Calc4D-1.0.0.paclet"]
Needs["ArnoudBuzing`Calc4D`"]
```

Load directly from the local repository during development:

```wl
PacletDirectoryLoad["/path/to/Calc4D/Calc4D"];
Needs["ArnoudBuzing`Calc4D`"];
```

Or install the built `.paclet` archive from `build/`:

```wl
PacletInstall["/path/to/Calc4D/build/ArnoudBuzing__Calc4D-1.0.0.paclet"];
Needs["ArnoudBuzing`Calc4D`"];
```

## Exported Symbols

### Complex Surface Plots
- `ComplexFunctionPlot` — visualizes one or more complex functions $f: \mathbb{C} \to \mathbb{C}$ as surfaces $(\mathrm{Re}(z), \mathrm{Im}(z), \mathrm{Re}(w), \mathrm{Im}(w))$ projected from $\mathbb{R}^4$ to $\mathbb{R}^3$.
- `ComplexParametricFunctionPlot` — visualizes one or more parametric mappings $\alpha: \mathbb{C} \to \mathbb{C}^2$ projected from $\mathbb{R}^4$ to $\mathbb{R}^3$.
- `Curve4D` — parametric 4D curve overlay inside `Epilog`.
- `RuledSurface4D` — parametric 4D surface overlay inside `Epilog`.

### Parametric Solid Plots
- `SolidPlot3D` — visualizes parametric solids $F: \mathbb{R}^3 \to \mathbb{R}^3$ using shared-vertex exterior boundary meshes by default.
- `SolidPlot4D` — visualizes parametric solids $F: \mathbb{R}^3 \to \mathbb{R}^4$ projected interactively or statically to $\mathbb{R}^3$.

### 4D Rotations, Projections & Axes
- `RotationMatrix4D` — constructs 4×4 SO(4) rotation matrices from six plane angles (`xy`, `xz`, `xw`, `yz`, `yw`, `zw`).
- `Project4D` — projects 4D real vectors, complex pairs `{z, w}`, or arrays of 4D points into 3D.
- `Axes4D` — returns projected 4D coordinate axis primitives with properly scoped styles.

### Mesh Utilities
- `MakeMesh` — converts a 2D grid of 3D points into finite quadrilateral vertex lists.
- `MakePolygons` — converts a 2D grid of 3D points into `Polygon` primitives.
- `MakePolyhedrons` — converts a 3D grid of 3D points into a shared-vertex `GraphicsComplex` solid mesh (exterior boundary faces by default, or `"IncludeInteriorFaces" -> True`).

## Key Options

- `"RotationAngles" -> Automatic | {t1, t2, t3, t4, t5, t6}` — returns an interactive `Manipulate` by default, or a static composable `Graphics3D` when six real angles are given.
- `"ProjectionMethod" -> "Axonometric" | "Tetrahedral" | "Orthographic" | mat` — selects the 4D-to-3D projection.
- `"ShowAxes" -> True | False` and `"AxesLength" -> len | {a1, a2, a3, a4}` (legacy unquoted `ShowAxes` and `AxesLength` rules are also accepted).
- `PlotPoints` — accepts an integer, `{nx, ny}` (or `{d1, d2, d3}` for solids), or legacy complex notation `nx + I ny`.
- `"IncludeInteriorFaces" -> False | True` — controls whether internal slice faces are emitted for solids.

## Quick Examples

```wl
Needs["ArnoudBuzing`Calc4D`"];

(* Complex function with tangent plane *)
f[z_] := z^2;
z0 = 0.5 - 0.5 I;
ComplexFunctionPlot[
  {f[z], f[z0] + f'[z0] * (z - z0)},
  {z, -1 - I, 1 + I},
  PlotPoints -> {18, 18},
  "ShowAxes" -> True,
  "AxesLength" -> 2,
  "RotationAngles" -> {0.35, -0.25, 0.40, 0, 0, 0}
]

(* Complex parametric surface *)
ComplexParametricFunctionPlot[
  {Cos[z], Sin[z]},
  {z, -Pi - (Pi/2) * I, Pi + (Pi/2) * I},
  PlotPoints -> {36, 16},
  "ShowAxes" -> True,
  "AxesLength" -> 3.2,
  "RotationAngles" -> {0.4, 0.2, 0.45, 0.1, 0, 0}
]

(* 4D paraboloid solid *)
SolidPlot4D[
  {u, v, w, u^2 + v^2 + w^2},
  {u, -1, 1}, {v, -1, 1}, {w, -1, 1},
  PlotPoints -> {8, 8, 8},
  PlotStyle -> Directive[RGBColor[0.32, 0.56, 0.78], Opacity[0.55]],
  "ShowAxes" -> True,
  "AxesLength" -> {2, 2, 2.2, 3.8},
  "RotationAngles" -> {0.3, 0.2, 0.45, 0.15, 0, 0}
]
```

| Complex derivative tangent plane | Singularity handling (`1/z`) | 4D solid paraboloid |
| :---: | :---: | :---: |
| ![Complex function plot](images/complex_function_plot.png) | ![Complex singularity plot](images/complex_singularity.png) | ![SolidPlot4D preview](images/solid_plot_4d.png) |

## Note on 4D-to-3D Projections

The default `"Axonometric"` matrix uses rows `{{-1, -1, -1}/Sqrt[3], {1, 0, 0}, {0, 1, 0}, {0, 0, 1}}`. Its Gram matrix satisfies $M^T M = \frac{1}{3}(3 I + J)$ with singular values $\lbrace \sqrt{2}, 1, 1 \rbrace$, so it preserves unit axis lengths as a classic oblique/axonometric convention rather than being strictly orthogonal/isometric. For a true scaled orthogonal (tetrahedral) projection with $M^T M = \frac{4}{3} I_3$ and equal pairwise axis angles $\arccos(-1/3)$, pass `"ProjectionMethod" -> "Tetrahedral"`.

## Repository Layout

- `Calc4D/` — paclet root (`PacletInfo.wl`, `Kernel/*.wl`, `Documentation/English/`, `ResourceDefinition.nb`)
- `tests/` — `VerificationTest` suites (`*.wlt`)
- `scripts/` — reusable Wolfram scripts for testing, rendering previews, generating documentation, checking, and building
- `images/` — rendered preview PNGs
- `Calc4D.nb`, `Validation.nb` — original companion notebooks from the paper (preserved verbatim)

## Development Commands

```sh
# Run the unit test suite
/Applications/Wolfram/15.0/Wolfram.app/Contents/MacOS/wolfram -script scripts/report.wl

# Render visual previews
/Applications/Wolfram/15.0/Wolfram.app/Contents/MacOS/wolfram -script scripts/render_gallery.wl

# Generate reference and guide documentation notebooks
/Applications/Wolfram/15.0/Wolfram.app/Contents/MacOS/wolfram -script scripts/generate_docs.wl

# Run CodeInspector, refresh ResourceDefinition.nb, and run CheckPaclet
/Applications/Wolfram/15.0/Wolfram.app/Contents/MacOS/wolfram -script scripts/prepare_and_check_paclet.wl

# Build the .paclet archive into build/
/Applications/Wolfram/15.0/Wolfram.app/Contents/MacOS/wolfram -script scripts/build_paclet.wl
```

## Requirements

- Wolfram / Mathematica 14.3 or higher.

## License

MIT License. See [LICENSE](LICENSE) for details.

## Authors & Citation

This paclet packages, fixes, tests, and documents the original **Calc4D** Mathematica package ([https://github.com/robertipanaque/Calc4D-Mathematica](https://github.com/robertipanaque/Calc4D-Mathematica)) by:

- Robert Ipanaqué-Chero (ORCID: 0000-0002-3873-6780)
- Ricardo Velezmoro-León (ORCID: 0000-0002-2582-8264)
- Segundo B. Correa-Erazo (ORCID: 0000-0002-0147-2048)

Mathematics Department, Universidad Nacional de Piura, Perú.

If you use this package, please cite:

> Ipanaqué-Chero, R., Velezmoro-León, R., Correa-Erazo, S. B.,
> Jiménez-Vilcherrez, J. K., Navarro-Garrido, A. F. (2026).
> Calc4D: A Mathematica package for interactive 4D visualization
> of limits, derivatives and integrals for mappings. SoftwareX.
