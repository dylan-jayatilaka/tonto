# Task: NoSpherA2's form-factor grids in Tonto

Working document (plan and log). Branch `nosphera2-grid`, worktree `~/tonto-wt/nosphera2-grid`.

## Why

The TFVC paper compares Tonto's grids with grids made for energies (SG-1 to SG-3). Brux et al.,
*Struct. Dyn.* 12, 054101 (2025) recommend NoSpherA2's "Normal" grid for Hirshfeld atom refinement.
That grid is not given in any paper, but it is fully determined by NoSpherA2's source code
(BSD-2, `github.com/FlorianKleemiss/NoSpherA2`). Reproducing it lets the paper test it, and its
radial grid (Lindh, Malmqvist and Gagliardi, *Theor. Chem. Acc.* 106, 178 (2001), via Bast's
numgrid) may be better than ours.

## The recipe (NoSpherA2 release of 2 Nov 2023 and v1.1.0 of 3 Jul 2025, identical)

Olex2's accuracy menu passes `-acc 1` (Low), nothing (Normal, the default 2), `-acc 3` (High),
`-acc 4` (Max). For element Z with basis exponents (largest $`\alpha_{\max}`$, smallest
$`\alpha_{\min}(l)`$ for each $`l`$ up to $`l_{\max}`$) and target error $`\varepsilon`$:

- inner radius $`r_{\rm in} = \left[\exp\!\left(\tfrac23(1.9 - \ln(1/\varepsilon))\right)/(2\alpha_{\max})\right]^{1/2}`$;
- for each $`l`$, the outer radius is the root of
  $`\Gamma(l+\tfrac32)\,(\alpha_{\min} r^2)^{l+1/2} e^{-\alpha_{\min} r^2} = \varepsilon`$, found by a
  step search from $`4 R_{\rm BS}`$ (the Bragg–Slater radius in Å, used as a number of bohr);
  $`r_{\rm out}`$ is the largest;
- for each $`l`$, the step $`h`$ solves
  $`\frac{\Gamma(3/2)}{\Gamma(l+3/2)} (\pi/h)^l \frac{4\pi\sqrt2}{h} e^{-\pi^2/(2h)} = \varepsilon`$, by
  a step search from $`0.1(r_{\rm out}-r_{\rm in})`$; the smallest is used;
- $`c = r_{\rm in}/(e^h-1)`$, $`N = \lfloor \ln(1+r_{\rm out}/c)/h \rfloor`$,
  $`r_i = c(e^{ih}-1)`$, $`dr_i = (r_i+c)h`$, $`i = 1 \dots N`$;
- angular: Lebedev, $`n(r) = `$ the smallest Lebedev size $`\ge n_{\rm high}\, r/r_b`$, at least
  $`n_{\rm low}`$, for $`r < r_b = R_{\rm BS}/5`$; $`n_{\rm high}`$ beyond;
- molecular weights: Becke, three iterations, Becke's size adjustment with Bragg–Slater radii;
- points whose Becke weight times free-atom density over promolecule density is below
  $`10^{-10}`$ (Low, Normal), $`10^{-14}`$ (High), $`10^{-30}`$ (Max) are dropped.

| level | $`\varepsilon`$ H / other | $`n_{\rm low}`$–$`n_{\rm high}`$, H, $`l_{\max}<3`$ / $`\ge 3`$ | other atoms, $`l_{\max}<3`$ / $`\ge 3`$ |
|---|---|---|---|
| low    | 1e-5 / 1e-4   | 26–86 / 38–110     | 38–110 / 50–146   |
| normal | 1e-6 / 1e-5   | 86–194 / 110–230   | 110–230 / 146–266 |
| high   | 1e-11 / 1e-10 | 230–302 / 302–434  | 266–350 / 350–590 |
| max    | 1e-15 / 1e-20 | 302–974 / 590–1454 | 350–1202 / 770–1730 |

The development code of December 2026 has changed (hydrogen $`\varepsilon = 10^{-4}`$ at Normal,
optional "balanced" grids with a Treutler–Ahlrichs radial grid), so comparisons name v1.1.0.

## Plan

1. `becke_grid.foo`: kinds `nosphera2-low`, `-normal`, `-high`, `-max`. Like the SG kinds they
   are whole recipes: one radial grid per element, their own pruning, no atomic scale factor, no
   reduced hydrogen grid. Radial grid and pruning as above, from the basis of the first atom of
   that element. No basis-function cutoff on the radial range (NoSpherA2 keeps every shell).
2. Not reproduced: the molecular partition (left to `partition_scheme=`, as for every grid
   kind), and the density cutoff on points. The ORCA side of "Normal" (no grid keyword, so
   ORCA's default) is not a form-factor grid.
3. Build (release), check on urea: point counts and radial shells against NoSpherA2's.
4. Run the paper's per-atom form-factor test (`~/tonto-runs/2026-12-01_atom_ff_grids`) with
   `kind= nosphera2-normal`, on a test branch that adds `write_atom_form_factors`.

## Log
- 2026-12-07: implemented (commit f2a4908c); release build clean. Check on urea, def2-TZVP, Normal:
  Tonto's points per atom equal those of a Python transcription of NoSpherA2 v1.1.0
  (`~/tonto-runs/2026-12-07_nosphera2_grid/nsa2_grid_ref.py`): H 4606 (29 shells), C 7988, N 7928,
  O 7868 (40 shells). Partition as NoSpherA2's: Becke, Becke size adjustment, three iterations.
- 2026-12-07: the paper's per-atom form-factor test (20 jobs, test branch `nosphera2-grid-test` =
  this branch plus `write_atom_form_factors`), against `extreme`, TFVC($`\rho`$,4) and TFVC($`\phi`$,4):
  non-hydrogen $`\delta_f`$ 0.10–1.16 % (medium 0.04–0.31), largest change for $`d \ge 0.5`$ Å
  0.002–0.020 (medium 0.001–0.006), for $`d \ge 0.34`$ Å 0.013–0.096 (medium 0.008–0.061);
  hydrogen about as medium (largest change 0.051 against 0.050). So with about 1.4 times the points
  of `medium`, Normal is three to four times worse for C, N and O. In the paper's Tables 1 and 3.
- 2026-12-07: High (`nosphera2-high`): Tonto's points on urea equal the reference (H 18972, 72 shells;
  C 39458, N 39218, O 39724, 91–92 shells). Form-factor test: non-hydrogen $`\delta_f`$ 0.00–0.05 %
  (Tonto `high` 0.01–0.08), largest change for $`d \ge 0.34`$ Å 0.001–0.006 (`high` 0.002–0.019);
  hydrogen the same as `high` (largest 0.025). With 3–5 times the points of `high`. In the paper's
  Tables 1 and 3 as NSA2-high.
