# Rigid-body and soft-mode ADP refinement against the diffraction data — plan

**A design decision taken in step 0, which the plan below predates:** site symmetry is imposed as a
*constraint* through J, not as a restraint with a large weight. The condition is linear and
homogeneous (R δ = δ, R U Rᵀ = U for every stabiliser operation), so the symmetric subspace is a
linear space and the stabiliser average is a projector onto it; a basis of that subspace as J's
columns is exact, needs no weight, and gives zero variance to the fixed directions because they
have none. A restraint is for a preference, not a symmetry (§3.8 table still lists the restraint
form, which remains available). Also found: today's filter did not catch quartz's four forbidden
Si directions, so N_p was 19 and 20 where it is now 15 and 16.


## 1. What this is for

In a HAR the anisotropic displacement parameters (ADPs) of a molecule in a crystal are refined as
six free numbers per atom. Most of the motion they describe is not six numbers per atom: it is the
whole molecule translating and librating in its lattice site, plus a few soft internal motions
(torsions, ring puckers), plus stiff internal vibrations that are nearly all zero-point motion and
can be computed. The plan is to refine the ADPs in those terms, directly against the structure
factors:

- **Rigid-body motion**: the T, L and S tensors of Schomaker and Trueblood, 20 parameters per
  rigid group.
- **Soft internal modes**: a few mode shapes from a Hessian, with their thermal amplitudes (and
  their mixing with each other and with the rigid-body motion) refined.
- **Stiff internal modes**: computed once from the Hessian and held fixed.

What it buys: far fewer parameters (§3.5); hydrogen ADPs that mean something, because the six
free numbers per hydrogen are the weakest part of any X-ray refinement; parameters that are
physical quantities (libration amplitudes, torsional amplitudes) instead of 6N tensor components;
and a refinement that is optimal for everything at once, where the usual TLS fit to already refined
ADPs is not (§3.6).

The Hessian is **imported**, from Gaussian (already supported through the checkpoint reader and the
`force_constants=` keyword) or ORCA (reader to write). Tonto's own normal-mode code is reused and
extended (§4). The nuclear-wavefunction ideas discussed earlier are not part of this plan.


## 2. Notation

Cartesian throughout. $`N`$ atoms, masses $`m_i`$. Wilson, Decius and Cross: mass-weighted Cartesian
displacements $`\mathbf{q} = \mathbf{l}\,\mathbf{Q}`$, so the Cartesian displacement of atom $`i`$ in normal coordinate $`Q_k`$ is
$`\mathbf{x}_i = \mathbf{l}_{ik}\, Q_k / \sqrt{m_i}`$.

A set of $`m`$ **generalised coordinates** $`\mathbf{Q}`$ (6 rigid-body plus $`k`$ internal) moves atom $`i`$ by

```math
\mathbf{u}_i = B_i\,\mathbf{Q}, \qquad B_i \text{ a } 3\times m \text{ matrix,}
```

and if $`\mathbf{Q}`$ has thermal covariance $`\Sigma = \langle \mathbf{Q}\mathbf{Q}^{\mathsf T}\rangle`$ ($`m\times m`$, symmetric, positive semidefinite) then

```math
U_i = \langle \mathbf{u}_i \mathbf{u}_i^{\mathsf T}\rangle = B_i\, \Sigma\, B_i^{\mathsf T} . \qquad (1)
```

Everything below is a choice of the columns of $`B_i`$ and of what in $`\Sigma`$ is refined, fixed or
restrained. For the rigid-body columns $`B_i`$ is geometry; for the internal columns $`B_i = \mathbf{l}_i/\sqrt{m_i}`$.


## 3. Theory

### 3.1 Rigid-body motion: T, L and S

A rigid body displaces atom $`i`$ by a translation $`\mathbf{t}`$ and a small rotation $`\boldsymbol{\lambda}`$ about an origin:

```math
\mathbf{u}_i = \mathbf{t} + \boldsymbol{\lambda}\times\mathbf{r}_i = \mathbf{t} + A_i\,\boldsymbol{\lambda}, \qquad
A_i = \begin{pmatrix} 0 & z_i & -y_i \\ -z_i & 0 & x_i \\ y_i & -x_i & 0 \end{pmatrix},
```

with $`\mathbf{r}_i = (x_i, y_i, z_i)`$ measured from the origin. So the rigid-body block of $`B_i`$ is $`[\,1 \mid A_i\,]`$,
and with

```math
T = \langle \mathbf{t}\mathbf{t}^{\mathsf T}\rangle \;(\text{Å}^2), \qquad
L = \langle \boldsymbol{\lambda}\boldsymbol{\lambda}^{\mathsf T}\rangle \;(\text{rad}^2), \qquad
S = \langle \boldsymbol{\lambda}\mathbf{t}^{\mathsf T}\rangle \;(\text{Å rad}),
```

equation (1) gives the Schomaker–Trueblood formula

```math
U_i = T + A_i L A_i^{\mathsf T} + A_i S + S^{\mathsf T} A_i^{\mathsf T} . \qquad (2)
```

Three facts about (2) that the refinement has to respect:

- **The trace of S is not determined.** Adding $`c`$ to the three diagonal elements of $`S`$ adds
  $`c\,(A_i + A_i^{\mathsf T}) = 0`$ to every $`U_i`$, because $`A_i`$ is antisymmetric. This is a property of the second
  moments of any rigid body, not of the scattering model, and no Bragg experiment can see it.
  Nothing wanted depends on it either ($`U_i`$, mean positions, libration corrections to bond lengths).
  Convention: $`\mathrm{tr}\,S = 0`$. So 21 parameters become 20.
- **T and S depend on the origin; L does not.** Fix the origin. The usual choice is the one that
  makes $`S`$ symmetric, the "centre of reaction". Refine about the centre of mass, report at the centre
  of reaction.
- **Degenerate geometries.** A linear molecule has no libration about its axis. Small or nearly
  linear molecules determine $`L`$ poorly, and $`L`$ and $`T`$ trade off. A planar molecule is fine.

Everything else about the TLS fit is ordinary linear least squares: $`6N`$ equations in 20 unknowns,
well posed for any non-linear molecule with four or more atoms not all near one axis.

### 3.2 Internal modes from a Hessian

Given the Cartesian Hessian $`H`$ ($`3N\times 3N`$, atomic units) at the molecule's geometry:

1. Mass-weight: $`H' = M^{-1/2} H M^{-1/2}`$, with $`M`$ the diagonal matrix holding each $`m_i`$ three times.
2. Build the six rigid-body vectors in mass-weighted coordinates: $`\sqrt{m_i}\,\hat{\mathbf{e}}_\alpha`$ for the translations,
   $`\sqrt{m_i}\,\hat{\mathbf{e}}_\alpha\times(\mathbf{r}_i - \mathbf{r}_{\rm com})`$ for the rotations; orthonormalise them (Gram–Schmidt).
3. Project them out: $`P = 1 - \sum_{\mathbf{v}} \mathbf{v}\mathbf{v}^{\mathsf T}`$, $`H'' = P H' P`$. This imposes the Eckart–Sayvetz conditions:
   the remaining modes carry no net linear or angular momentum.
4. Diagonalise $`H''`$: six eigenvalues are zero (a check on the input), the rest are $`\omega_k^2`$, with
   eigenvectors $`\mathbf{l}_k`$.

The thermal mean-square amplitude of mode $`k`$ at temperature $`\Theta`$ ($`k_B`$ Boltzmann's constant) is

```math
\langle Q_k^2\rangle = \frac{\hbar}{2\omega_k}\coth\!\left(\frac{\hbar\omega_k}{2k_B\Theta}\right), \qquad (3)
```

and its contribution to atom $`i`$'s ADP is $`\mathbf{l}_{ik}\mathbf{l}_{ik}^{\mathsf T}\langle Q_k^2\rangle/m_i`$. In atomic units ($`\hbar = 1`$) this is
exactly `MULTI_T_ADP:amplitude`.

**At one temperature, amplitude and frequency are the same parameter**: (3) is monotonic in $`\omega_k`$,
so refining $`\langle Q_k^2\rangle`$ or $`\omega_k`$ is a choice of variable. They separate only with data at several
temperatures: if the refined $`\langle Q_k^2\rangle`$ follows (3) with one $`\omega_k`$, the mode is harmonic with that
frequency; if not, it is anharmonic or mixed with the lattice. (Bürgi and Capelli did exactly this
with multi-temperature data.)

**Soft and stiff.** Split the $`3N-6`$ modes at a frequency $`\omega_c`$ (about 200 cm⁻¹ to start; §3.6 decides
the number of soft modes from the data). The stiff ones are computed once and fixed:

```math
U_i^{\rm high} = \sum_{\omega_k > \omega_c} \mathbf{l}_{ik}\mathbf{l}_{ik}^{\mathsf T}\, \langle Q_k^2\rangle / m_i . \qquad (4)
```

Above about 500 cm⁻¹, $`\coth \to 1`$ and (4) is zero-point motion, nearly independent of temperature.
Its size, for pure hydrogen motion at 3000 cm⁻¹ (stretch) and 1300 cm⁻¹ (bends):
about 0.006 Å² along the bond and 0.013 Å² across it. That is a third of a typical hydrogen ADP
and cannot be left out. For heavy atoms it is 0.001–0.003 Å², about an esd. This is what SHADE
adds to a TLS fit to get hydrogen ADPs. A harmonic frequency scale factor (about 0.96 for B3LYP) can
be applied to the stiff modes; it is a second-order effect here.

The Hessian from a gas-phase program is at the gas-phase geometry. Transport the Cartesian mode
vectors to the crystal geometry atom by atom (the atom order must match), and build the rigid-body
vectors and the projection at the crystal geometry. Mode shapes are much less sensitive to the
level of theory and to geometry than frequencies, which is the reason for fixing shapes and
refining amplitudes.

### 3.3 The full model: one covariance matrix

Take $`m = 6 + k`$ generalised coordinates: the rigid-body six and the $`k`$ softest internal modes. Then
$`U_i = U_i^{\rm high} + B_i\Sigma B_i^{\mathsf T}`$, with $`\Sigma`$ partitioned

```math
\Sigma = \begin{pmatrix} T & S^{\mathsf T} & C_t^{\mathsf T} \\ S & L & C_\lambda^{\mathsf T} \\ C_t & C_\lambda & \Sigma_{\rm int} \end{pmatrix} .
```

- $`T`$, $`L`$, $`S`$: as in §3.1 (20 parameters after $`\mathrm{tr}\,S = 0`$).
- $`\Sigma_{\rm int}`$ ($`k\times k`$): diagonal entries are the soft-mode amplitudes $`\langle Q_k^2\rangle`$; off-diagonal entries are
  the mixing between soft modes. Near-degenerate soft modes are exactly the ones a Hessian gets
  least right, so refining the mixing lets the data correct the mode shapes within the soft
  subspace, which is the only sense in which "refining the form of the modes" is determined by the
  data. Refining the $`3N`$ components of each shape is not; it is free U again.
- $`C_t`$, $`C_\lambda`$ ($`k\times 3`$ each): correlation of each soft mode with translation and libration. Physical:
  a torsion couples to the libration about the same axis.

$`\Sigma`$ must be positive semidefinite (§3.7 says how), and there may be exact null directions besides
$`\mathrm{tr}\,S`$, for instance a soft mode that coincides at every atom with a rigid-body field; those are
handled as $`\mathrm{tr}\,S`$ is.

Parameter count: $`m(m+1)/2 - 1`$ for the full $`\Sigma`$; $`20 + k`$ if only the soft-mode amplitudes are refined
($`\Sigma_{\rm int}`$ diagonal, $`C_t = C_\lambda = 0`$).

### 3.4 Refining against the structure factors

The structure factor depends on $`U_i`$ through the Debye–Waller factor, and Tonto already forms
$`\partial F/\partial U_i`$ for every atom. The model's derivatives are the chain rule:

```math
\frac{\partial F}{\partial \Sigma_{pq}} = \sum_i \sum_{ab} \frac{\partial F}{\partial U_{i,ab}}\, \frac{\partial U_{i,ab}}{\partial \Sigma_{pq}}, \qquad
\frac{\partial U_i}{\partial \Sigma_{pq}} = \mathrm{sym}\bigl(B_{i,\cdot p}\, B_{i,\cdot q}^{\mathsf T}\bigr),
```

where the second factor is a constant matrix for fixed geometry; $`B_{i,\cdot p}`$ is column $`p`$ of $`B_i`$ and
$`\mathrm{sym}(X) = (X + X^{\mathsf T})/2`$ for $`p \ne q`$. In matrix form: if dF is the
present $`n_{\rm refl}\times n_{\rm pADP}`$ derivative matrix, the model's is dF · J, with J the constant
$`n_{\rm pADP}\times n_{\rm model}`$ Jacobian (identity on the positional parameters, the $`B_i`$ products on the ADP
rows). $`B_i`$ depends weakly on the positions being refined; the Gauss–Newton iteration takes care of
that. Parameters refined together: positions, $`\Sigma`$, scale, extinction, as now. Fix $`\mathrm{tr}\,S = 0`$ and the
origin, or the normal matrix is singular.

### 3.5 How many parameters this is

The point of comparison is the $`6N`$ free $`U_{ij}`$ refined today ($`9N`$ parameters with positions; the
positions are the same in both models and are left out). Full $`\Sigma`$ against $`6N`$:

| $`N`$ atoms | $`6N`$ | $`k_{\max}`$ with full $`\Sigma`$ | parameters at $`k_{\max}`$ | $`20 + k`$, amplitudes only, $`k_{\max}`$ |
|---------|-----|-------------------|---------------------|--------------------------------|
| 5       | 30  | 1                 | 27                  | 10                             |
| 10      | 60  | 4                 | 54                  | 40                             |
| 15      | 90  | 7                 | 90                  | 70                             |
| 20      | 120 | 9                 | 119                 | 100                            |
| 30      | 180 | 12                | 170                 | 160                            |
| 50      | 300 | 18                | 299                 | 280                            |

For a typical 20-atom molecule, nine soft modes with full mixing is still fewer parameters than
today's free refinement; in practice $`k`$ will be 2–4. The table shows only that the model is never
more parametrised than the present one; the real observation count is the number of reflections.
If hydrogens are refined isotropically today, the $`6N`$ column shrinks by 5 per hydrogen and the
conclusion holds.

### 3.6 Choosing the number of soft modes: Hamilton, AIC and BIC

Adding a mode always lowers the weighted residual $`\chi^2 = \sum_h w_h (F_{{\rm obs},h} - F_{{\rm calc},h})^2`$. The question
is whether it lowers it by more than noise would. Three standard answers, all for the same Gaussian
least-squares likelihood ($`-2\ln\mathcal{L} = \chi^2`$ + constant, when the $`\sigma_h`$ are known):

- **AIC** (Akaike): choose the model with the smallest $`\chi^2 + 2p`$, where $`p`$ is the number of refined
  parameters. It estimates how well the model would predict new data. Rule: one more parameter must
  lower $`\chi^2`$ by more than 2.
- **BIC** (Schwarz): smallest $`\chi^2 + p\ln n`$, $`n`$ the number of reflections. It approximates the
  posterior probability of the model. For 1000–8000 reflections $`\ln n`$ is 7–9, so BIC is stricter
  than AIC and leans toward fewer modes.
- **Hamilton's R-factor ratio test**: for the model with fewer parameters, $`\mathcal{R} = wR_1/wR_2 \ge 1`$; the extra
  $`b`$ parameters are justified at significance $`\alpha`$ if $`\mathcal{R}`$ exceeds
  $`\mathcal{R}_{b,n-p,\alpha} = \sqrt{1 + b\,F_{b,n-p,\alpha}/(n-p)}`$.
  It is the F test in R-factor clothing. For one parameter at $`\alpha = 0.05`$ and large $`n-p`$, $`F \approx 3.84`$, so
  Hamilton sits between AIC (2) and BIC ($`\ln n`$).

Procedure: add the next lowest mode, refine, compute the criterion, stop when it stops improving.
Nested models only (each model contains the one before). With restraints (§3.7) $`p`$ must be the
*effective* number of parameters, $`\mathrm{tr}[A(A+W)^{-1}]`$, not the count. Tonto's GoF² is $`\chi^2/(n - p)`$ and should
use the same $`p`$; see `docs/TASK_GOF2_NOT_CHI2.md`.

A later refinement of this: make all $`3N-6`$ modes candidates, fix every amplitude at its harmonic
value, and refine only the *excess* amplitudes with an L1 penalty (basis pursuit). Sparsity in the
excess is the right prior, since most modes are stiff and well predicted. It needs $`\langle Q^2\rangle \ge 0`$ (non-negative
sparse regression) and, with mixing, a positive-semidefinite low-rank fit with a nuclear-norm
penalty. Tonto's Gauss–Newton loop does not solve L1 problems; the practical route is
iteratively reweighted ridge, which §3.7 provides. Not for the first version.

### 3.7 Why the two-step method is worse, and why not TLS plus free U

**Two-step (refine $`U_{ij}`$, then fit T, L, S to them)** is Schomaker and Trueblood's original
procedure and is what THMA and PLATON do. It treats the refined $`U_{ij}`$ as data, equal weighted or
weighted by their esds, and drops their correlations with each other, with the positions and with
the scale. If the second step used the full covariance matrix of the $`U_{ij}`$ the two methods would
agree to first order (Gauss–Markov); nobody does that. The direct refinement weights everything by
the diffraction data and gives T, L and S honest esds. It also forbids non-positive-definite U for
weak scatterers. The two-step method keeps one role: as the diagnostic. A free refinement followed
by a TLS fit shows atom by atom where the rigid-body model fails (a methyl, a phenyl); the direct
constrained refinement hides that in the R factor and the residual density, and the positions
absorb part of the error. So: free refinement first to decide the segments and soft modes,
constrained refinement for the final parameters, Hamilton or AIC between them.

**TLS plus free U together**, letting the eigenvalue filter remove what is undetermined, does not
work, and the reason is that the degeneracy is exact, not small. Write $`U_i = U_i^{\rm high} + A_i\,\mathbf{p} + \Delta U_i`$
($`\mathbf{p}`$ the TLS parameters, $`\Delta U_i`$ free). For any $`\boldsymbol{\delta}`$,

```math
\mathbf{p} \to \mathbf{p} + \boldsymbol{\delta}, \qquad \Delta U_i \to \Delta U_i - A_i\,\boldsymbol{\delta}
```

leaves every $`U_i`$ and every structure factor unchanged. The normal matrix has a 20-dimensional null
space whatever the data. Filtering gives the right total $`U_i`$ (what a free refinement gives) but the
split between $`\mathbf{p}`$ and $`\Delta U`$ is set by the pseudo-inverse, which picks the shift with no component along
the null vectors; those mix T (Å²), L (rad²), S and U, so the split depends on the units and the
starting values. T, L, S would be meaningless, and nothing is gained for the ADPs. What makes
"rigid where the data cannot say otherwise, free where they can" well posed is a *penalty* on $`\Delta U`$,
not a filter: that is the restraint of §3.8, and it is how macromolecular codes do TLS with
residual B factors.

### 3.8 The eigenvalue filter, and its generalisation to restraints

**What the filter does.** Each least-squares cycle solves the normal equations

```math
A\,\boldsymbol{\delta} = \mathbf{b}, \qquad A = D^{\mathsf T} w\, D, \qquad \mathbf{b} = D^{\mathsf T} w\,(\mathbf{F}_{\rm obs} - \mathbf{F}_{\rm calc}),
```

for the parameter shifts $`\boldsymbol{\delta}`$, $`D`$ being the derivative matrix. `MAT{REAL}:solve_ill_linear_equations_v1`
diagonalises $`A = V\,\mathrm{diag}(a_j)\,V^{\mathsf T}`$ and forms the pseudo-inverse

```math
A^{+} = \sum_{a_j > \rm tol} \mathbf{v}_j \mathbf{v}_j^{\mathsf T} / a_j, \qquad \boldsymbol{\delta} = A^{+}\mathbf{b},
```

with the directions $`\mathbf{v}_j`$ whose eigenvalue is at or below `near_0_tol` ($`10^{-3}`$; also any negative one)
left out. The count of dropped directions is subtracted from the parameter count, and the covariance
matrix of the parameters is $`\mathrm{GoF}^2 A^{+}`$.

Three consequences:

1. **Along a dropped direction the parameters do not move**, and their variance is reported as
   zero. For an *exact* null direction ($`\mathrm{tr}\,S`$; a symmetry-breaking combination of a special-position
   atom's parameters) that is right. For a merely *poorly determined* direction (L against T in a
   nearly planar molecule; a soft-mode cross term the data barely see) the parameters are silently
   frozen at their starting values with no esd.
2. **Which directions are dropped depends on the units of the parameters**, since the threshold is
   applied to eigenvalues of $`A`$, and positions (bohr), U (bohr²), L (rad²) scale $`A`$ differently. The
   same model in different units drops different directions.
3. **Special positions.** `CRYSTAL:stabilize_asym_atom_shifts` averages each special-position
   atom's shift over its site stabiliser *after* the solve, so the shift is symmetric. The
   covariance matrix is not symmetrised, and the symmetry-breaking directions are either dropped
   (variance 0) or, if the data leave them a small eigenvalue, kept with a large variance. The
   quartz L1 test's IO note records the result: the refined Si position esd is 0.009 Å against
   0.00014 Å for the general-position oxygen, with the bond length right to 0.0003 Å and only the
   uncertainty wrong.

**The restraint.** Minimise instead

```math
S(\mathbf{p}) = \sum_h w_h \bigl(F_{{\rm obs},h} - F_{{\rm calc},h}(\mathbf{p})\bigr)^2 + (\mathbf{p} - \mathbf{p}_0)^{\mathsf T} W\, (\mathbf{p} - \mathbf{p}_0), \qquad (5)
```

where $`\mathbf{p}_0`$ is a prior value for each parameter and $`W`$ a symmetric non-negative weight matrix (zero
rows for parameters with no prior). Linearising $`F_{\rm calc}(\mathbf{p} + \boldsymbol{\delta}) \approx F_{\rm calc} + D\boldsymbol{\delta}`$ gives the normal
equations

```math
(A + W)\,\boldsymbol{\delta} = \mathbf{b} + W\,(\mathbf{p}_0 - \mathbf{p}), \qquad (6)
```

with covariance $`(A + W)^{-1}`$ (the Bayesian one; the frequentist covariance of the estimator is
$`(A+W)^{-1} A\, (A+W)^{-1}`$, and both should be printed while this is new) and effective number of
parameters

```math
p_{\rm eff} = \mathrm{tr}\bigl[(A + W)^{-1} A\bigr], \qquad (7)
```

which replaces $`p`$ in GoF², AIC, BIC and Hamilton. Reading: (5) is $`-2\ln`$ of the posterior with a
Gaussian prior of mean $`\mathbf{p}_0`$ and covariance $`W^{-1}`$. A well-determined parameter ignores its prior
($`a_j \gg w_j`$); a poorly determined one follows it ($`a_j \ll w_j`$); nothing is frozen silently, nothing has
zero variance, and the choice is made per parameter in the parameter's own units.

**The filter is a limiting case of (6):** $`W`$ infinite along the dropped eigenvectors of $`A`$ and zero
elsewhere, with $`\mathbf{p}_0`$ the current value. The generalisation is to make $`W`$ finite and to choose it on
physical grounds:

| use | $`\mathbf{p}_0`$ | $`W`$ |
|-----|----|---|
| soft-mode amplitudes | harmonic value from the Hessian, eq. (3) | $`1/\sigma^2`$ with $`\sigma`$ a fraction (say 50%) of the harmonic value |
| soft-mode cross terms ($`C_t`$, $`C_\lambda`$, off-diagonal $`\Sigma_{\rm int}`$) | 0 | weak, from the same $`\sigma`$ and the TLS scale |
| T, L, S | none | 0 |
| $`\mathrm{tr}\,S`$ | 0 | large (replaces the filter for this one direction) |
| residual free $`\Delta U_i`$ (if ever used) | 0 | $`1/\sigma_U^2`$ with $`\sigma_U`$ about 0.002 Å² |
| special positions | the symmetrised value $`P\mathbf{p}`$ | $`w\,(1 - P)^{\mathsf T}(1 - P)`$, $`w`$ large; $`P`$ the stabiliser average |
| ridge / L1 by reweighting | current value | $`\lambda I`$, or $`\lambda/\lvert p_j\rvert`$ per parameter, iterated |

The last-but-one row replaces `stabilize_asym_atom_shifts`: the shift comes out symmetric from
the solve itself, the symmetry-breaking directions have variance $`1/w \to 0`$, and the symmetric ones
have proper, finite esds. That is the proposed cure for the quartz Si esd, to be verified on that
test. With $`W = 0`$ everywhere (6) reduces to today's solve, so the whole suite is the regression test
for step 0 in §5. Keep the eigenvalue filter as a fallback for exact null directions that no
restraint names.

**Positive semidefiniteness of $`\Sigma`$.** Not a restraint but a constraint. Cheapest: after each cycle,
diagonalise $`\Sigma`$ and set negative eigenvalues to zero (projection onto the PSD cone). Cleaner but more
nonlinear: refine a Cholesky factor, $`\Sigma = CC^{\mathsf T}`$. Start with the projection.


## 4. What exists in Tonto

Found 2026-10-03 by reading the code; file:line are approximate.

**Least squares.** `CRYSTAL:LS_structure_fit(ff,output,results)` (`crystal.foo:4574`) does one
rigid-atom cycle: `initialize_fit_data`, pADP vector from the asymmetric-unit atoms, then
`get_parameter_shifts_F(ff)` (`:4814`), which calls `make_F_calc_derivs(dFc,ff)` (`:4241`; builds
dF/dX for positions and ADPs through `make_unique_sf_derivs` and `SPACEGROUP:sum_unique_sf_derivs`),
`DIFFRACTION_DATA.INQ:d_F_abs_dX`, and `DIFFRACTION_DATA.SET:solve_normal_equations(dFdX)`
(`diffraction_data.set.foo:2259`), which forms weights and residuals and calls the three-argument
`solve_normal_equations(dF,sig,del)` (`:2465`): builds A and b, calls
`MAT{REAL}:solve_ill_linear_equations_v1`, sets `n_param_structure = n_p − n_0 − near_0`, GoF²,
covariance, `update_fit_esds`, and caps the shift. Then `stabilize_asym_atom_shifts`
(`crystal.foo:5358`) symmetrises special-position shifts, and `set_asym_from_ufrag_shifts` applies
them.

**Parameter vector.** `ATOM:put_pADP_vector_to` (`atom.foo:2538`): positions 1–3, U 4–9 in the order
xx, yy, zz, xy, xz, yz, then third-order (10–19) and fourth-order (20–34) anharmonic terms when
tagged. `VEC{ATOM}:no_of_pADPs`, `no_of_pADPs_up_to_atom`, `get_atom_for_pADP_index` index into it.
Isotropic hydrogens: `VEC{ATOM}:set_isotropic_H_ADP`. Covariance → ADP esds:
`ATOM:set_pADP_errors_to(covariance_mx,H_U_iso)`.

**Hessian input.** `MOLECULE.PROP:read_force_constants` (`force_constants=` keyword): a flat vector
in atomic units, either triangle. The Gaussian checkpoint reader (`molecule.read.foo:1846`) fills
`.force_constants` from "Cartesian Force Constants". No ORCA `.hess` reader.

**Normal modes.** `MOLECULE.PROP:normal_mode_analysis` mass-weights `.force_constants` with
`VEC{ATOM}:displacement_mass_vector` and diagonalises; it does **not** project out the rigid-body
motions, so the six "zero" modes come out mixed with the softest internal ones. `put_normal_modes`
prints frequencies in cm⁻¹. Test `short/h2o_rhf_6-31G(d)_normal_mode_analysis` exercises it.
`MOLECULE` also carries `phi3_force_constants` and `phi4_force_constants` (unused here).

**`MULTI_T_ADP`** (`multi_t_adp.foo`, 2800 lines, Dylan 2008 and 2021): fits normal-mode shapes,
frequencies and Grüneisen parameters to ADPs from several CIFs at several temperatures, with
starting modes from translations, librations, local X–H modes (Bürgi's ε tensors) and random
internal vectors. **It is not in the build** (not in `CMakeLists.txt`; `scripts/simplify_callgraph.py`
drops it as dead) and would not compile: `PUIRE` at `:2116`, `PUREj` at `:2737`. It fits to ADPs,
not to F, and refines mode shapes, which §3.3 argues against. Worth salvaging, as code or as
reference: `initialize_translations`, `initialize_librations` (the rigid-body fields, §3.1),
`VEC{ATOM}:initialize_local_H_modes` (still live, in `vec{atom}.foo:778`), `amplitude` (eq. 3),
and the `MULTI_T_ADP` type's layout. Leave the module dead.

**Isotropic hydrogens** (`refine_h_u_iso= YES`) are done inside the same 9-parameter block
(`crystal.foo:6231`): the three diagonal U columns of the derivative matrix are set *identical*, each
to the full dF/dU_iso, and the three off-diagonal columns to zero. So every isotropic hydrogen puts
five exact null directions into the normal matrix (urea STO-3G HAR: 25 near-zero eigenvalues with
two isotropic H against 19 with anisotropic), the filter drops them, and the pseudo-inverse spreads
the U_iso shift equally over the three diagonal components. Each therefore moves by **one third** of
the Gauss–Newton step, and since `ATOM:set_isotropic_ADP` then takes the mean of the trace, U_iso
moves by one third per iteration and converges geometrically with ratio 2/3. **Measured 2026-10-03**
on `long/urea_rhf_STO-3G_HAR`: the first fit needs 16 least-squares iterations with isotropic H
against 3 with anisotropic H, the limiting parameter being H1's U every time, and
(2/3)^16 = 0.0015 is exactly the ratio of the first to the converged shift/esd (6.49 → 0.01). The
final U_iso is right; only the cost is wrong. The esd is right too, by a compensating trick:
`ATOM:set_pADP_errors_to` takes the U_iso esd as the *sum* of the three component esds ("this is
correct believe it or not"), and it is, because each component's variance is one ninth of the true
one. The component esds printed in the ADP table are one third of the truth. All of this disappears
when an isotropic hydrogen is one parameter with one column, which is the Jacobian J of §3.4 with a
9 → 4 block per such atom; so J is built in step 0 (below) with this as its first use.

**Geometry helpers on `VEC{ATOM}`:** `center_of_mass`, `move_origin_to_center_of_mass`,
`make_inertia_tensor`, `make_inertial_axes`, `displacement_mass_vector`, `make_connection_table`.
`MAT{REAL}:schmidt_orthonormalize`, `solve_symmetric_eigenproblem`, `diagonalize_Jacobi`.


## 5. Design and plan

**Rule for placement:** put each piece on the lowest module that has what it needs, so others can
use it. The TLS algebra needs only positions, so it is not a `CRYSTAL` method.

### Where the code goes

| piece | module | why there |
|-------|--------|-----------|
| restrained solve, eq. (6)–(7): `solve_restrained_linear_equations(rhs, W, prior_shift, ans, covariance, n_eff)` | `MAT{REAL}` | pure linear algebra; beside `solve_ill_linear_equations_v1` |
| projecting a set of vectors out of a symmetric matrix | `MAT{REAL}` | used by the Eckart step; general |
| rigid-body fields `make_rigid_body_modes(B, origin)`: the $`[\,1 \mid A_i\,]`$ columns, optionally mass-weighted | `VEC{ATOM}` | needs positions and masses only; serves `MULTI_T_ADP` too if revived |
| Eckart projection and the soft/stiff split: `make_eckart_modes(l, omega)`; `make_internal_ADPs(omega_c, T, U_high)`; ORCA `.hess` reader | `MOLECULE.PROP` | owns `.force_constants` and the normal modes already |
| the model itself: a new type `MODE_ADP` with its module `mode_adp.foo`: $`B`$ ($`3N\times m`$), $`\Sigma`$, origin, mode labels and frequencies, $`U^{\rm high}`$, temperature, prior $`\Sigma_0`$ and weights; `make_U`, the constant Jacobian `d_U_d_Sigma`, to/from the parameter vector, PSD projection, `put` (T, L, S at the centre of reaction, L eigenvalues in degrees², rms libration, mode amplitudes against their harmonic values) | new, depending on `VEC{ATOM}` and `MAT{REAL}` only | like `MULTI_T_ADP` but small, and independent of diffraction |
| wiring: `adp_model=` keyword (`free`, `tls`, `tls+modes`), the Jacobian applied to dF (`dF · J`), $`\Sigma`$ parameters in the refined vector, propagation of $`\mathrm{cov}(\Sigma)`$ to the atomic U esds ($`J\,\mathrm{cov}\,J^{\mathsf T}`$), the per-step AIC/BIC/Hamilton line | `CRYSTAL` and `DIFFRACTION_DATA` | that is where the fit lives |

### Procedures changed or added

- `MAT{REAL}`: **new** `solve_restrained_linear_equations`; **new** `project_out_vectors`.
- `DIFFRACTION_DATA.SET:solve_normal_equations(dF,sig,del)`: take $`W`$ and $`\mathbf{p}_0 - \mathbf{p}`$; call the new
  solver; `n_param_structure` becomes $`p_{\rm eff}`$ (eq. 7); covariance from $`(A+W)^{-1}`$. With $`W = 0`$ the result
  is today's to rounding.
- `DIFFRACTION_DATA` type: restraint weights and priors; `adp_model`; the model-selection numbers.
- `CRYSTAL:get_parameter_shifts_F` (both forms): multiply dF by J when `adp_model /= free`.
- `CRYSTAL:LS_structure_fit`: build the model's parameter vector; after the solve, map $`\Sigma`$ shifts back
  to atomic U through $`J`$; esds through $`J\,\mathrm{cov}\,J^{\mathsf T}`$.
- `CRYSTAL:stabilize_asym_atom_shifts`: unchanged at first; made redundant by the symmetry restraint
  row once that is verified on quartz, then removed.
- `VEC{ATOM}`: **new** `make_rigid_body_modes`.
- `MOLECULE.PROP`: `normal_mode_analysis` gains the Eckart projection (keep the old behaviour behind
  the existing keyword until the one test is re-blessed); **new** `make_internal_ADPs`; **new**
  `read_orca_hessian`.
- `MODE_ADP`: **new** type and module; `types.foo` entry.
- `MULTI_T_ADP`: untouched.

### Steps, each with its check

0. **DONE on `ls-jacobian`. Restraints in the solver** (independent of everything else). `MAT{REAL}` solver, the W and p₀
   plumbing in `DIFFRACTION_DATA.SET`, $`p_{\rm eff}`$. Check: with $`W = 0`$ the full suite is unchanged;
   with the special-position restraint, quartz L1 gives the same Si position and a finite, sensible
   Si esd (the IO note says what to expect), and no other number moves beyond tolerance.
   **0b. The Jacobian J**, dF · J, with isotropic hydrogens as its first use: one $`U_{\rm iso}`$ parameter per
   such atom instead of three identical columns and three zero ones. Checks: the urea HAR above
   converges in about 3 iterations instead of 16, to the same $`U_{\rm iso}`$ and the same $`U_{\rm iso}`$ esd (now a
   plain square root of a variance, the sum trick retired), and the component esds in the ADP table
   become consistent with it. The 25 near-zero eigenvalues drop to 19. Tests with isotropic H need a
   re-bless if any printed digit moves.
1. **DONE on `tls-step1` (2026-10-05). Hessian in, modes out.** Eckart projection in
   `normal_mode_analysis` (`MAT{REAL}:project_out_vectors`, `VEC{ATOM}:make_rigid_body_modes`);
   `make_internal_ADPs` / `put_internal_ADPs` (`soft_mode_cutoff=`, `internal_adp_temperature=`);
   and, since neither g09 nor ORCA is on the build machines, `make_FD_hessian`: central differences
   of Tonto's own SCF energies (`fd_hessian_step=`, 0.01 bohr), the last atom by translational
   invariance, the gradient reported. The ORCA reader is deferred until there is an ORCA file to
   test it on; Gaussian's checkpoint and Tonto's `force_constants=` are the routes in.
   Results: water 6-31G(d) gives six zero modes (they were 0–15 cm⁻¹ and mixed); urea
   RHF/6-31G(d) at the HAR geometry, 123 K: hydrogen $`U^{\rm high}`$ 0.0117 Å² (H1, H2) and 0.0067 Å²
   (H3, H4), heavy atoms 0.0005–0.0010 Å². The hydrogens are in or just under the expected range;
   the heavy atoms are lower than 0.001–0.003 because two modes are excluded: the crystal geometry
   is planar and urea's NH₂ groups are pyramidal in the gas phase, so the NH₂ wags are imaginary
   (432i, 208i cm⁻¹ before the projection; 432i, 164i after) there, and the gradient is 0.093 Eh/bohr. Without the projection two
   rotations sit at 117 and 187 cm⁻¹ and would pass for soft modes. RHF frequencies are about
   10 % high, so these U^high are about 10 % low. **For step 2:** take the Hessian at a geometry
   where the molecule is stationary (or project the gradient's effect properly), decide how the
   imaginary modes enter (they are soft modes the data must determine), and whether to apply a
   frequency scale factor. `make_FD_hessian` costs 36 min serial for urea in 6-31G(d); its loop is
   embarrassingly parallel.
2. **DONE on `tls-step2` (2026-10-05). TLS only, against F.** Built differently from the plan
   above, after Dylan asked how least-squares codes keep track of their variables: no `MODE_ADP`
   type yet; instead a new `LEAST_SQUARES` type (`least_squares.foo`, in the cctbx style) holds
   the refined parameters p explicitly -- values, labels, esds, covariance -- with the Jacobian
   $`J = \partial\mathbf{X}/\partial\mathbf{p}`$ and an offset, $`\mathbf{X} = \mathbf{X}_{\rm offset} + J\mathbf{p}`$, the restraints and the eigenvalue filter's results.
   DIFFRACTION_DATA's solve goes through it (every existing test unchanged). `adp_model= tls` in
   `xray_data=`: each atom keeps its position columns; its free-U columns are replaced by shared
   columns for Sigma = [[T,S^T],[S,L]] about the fragment's centre of mass
   (`CRYSTAL:make_TLS_jacobian_columns`), restricted to the values that keep every fragment atom's
   U consistent with the crystal symmetry (images agree; special positions keep their site
   symmetry), with tr S dropped. Each fit starts by putting the ADPs on the model,
   $`U = U^{\rm high} + B\Sigma B^{\mathsf T}`$ (`set_refinement_parameters`); $`U^{\rm high}`$ comes from the molecule's
   `make_internal_adps` (`set_crystal_U_high`), zero if absent. `put_TLS_results` prints T, L, S
   with esds from the parameter covariance. Decisions (Dylan): Hessian at the crystal geometry;
   imaginary modes counted as soft; `frequency_scale_factor=` with the Scott-Radom value as the
   default when Tonto made the Hessian (`make_fd_hessian`), 1 for a Hessian read in. The six
   zero modes are now the rigid-body vectors themselves, so mode tables are the same on every
   platform.

   **Urea, 123 K data, Hirshfeld partition** (U^high from the RHF/6-31G(d) Hessian, unscaled):

   | def2-SVP | parameters | R(F) | GoF | U_iso H1 / H3 /Å² | N–H1 / N–H3 /Å |
   |---|---|---|---|---|---|
   | free ADPs | 27 | 0.0181 | 3.30 | 0.054(4) / 0.048(3) | 1.028(5) / 0.986(6) |
   | TLS, U^high = 0 | 17 | 0.0184 | 3.84 | 0.0334(15) / 0.0329(13) | 1.025(5) / 0.994(5) |
   | TLS + U^high | 17 | 0.0180 | 3.51 | 0.0447(15) / 0.0399(13) | 1.028(5) / 0.994(5) |

   The site symmetry (mm2) leaves 8 TLS parameters. **By GoF, TLS + U^high fits worse than free
   ADPs: 3.51 against 3.30** (17 parameters against 27); R, 0.0180 against 0.0181, hides this.
   Whether the difference is significant is the Hamilton test's question (step 3 prints it). The
   hydrogen esds are a third of the free ones. N–H against neutron (1.006, 1.000 Å): free
   1.028(5), 0.986(6); TLS + U^high 1.028(5), 0.994(5) -- N–H3 moves 0.008 Å toward neutron. T: 0.0140
   Å² in plane, 0.0059 along C=O; L: 44(4) deg² about the C=O axis, eigenvalues 7.6, 32, 44 deg²,
   rms 5.3°. STO-3G shows the same ordering (R 0.0379, 0.0391, 0.0387). The two imaginary NH₂
   wags are left for step 3; they are where the missing hydrogen U (0.054 against 0.045) belongs.
   Not yet: T, L, S at the centre of reaction; AIC/BIC/Hamilton printed (step 3). Checks: on a rigid molecule (urea), compare T, L, S with a PLATON/THMA
   fit to the free-refinement ADPs after subtracting U^high: same to within the esds; wR and GoF²
   against the free refinement by Hamilton. Hydrogen ADPs against neutron where there are neutron
   data (the ten structures listed in `docs/TASK_RI_FITTING.md`).
3. **DONE on `tls-step3` (2026-10-05). Soft modes, one at a time.** `n_soft_modes=` K and
   `soft_mode_restraint=` $`s`$ (0.5) in `xray_data=`. The K softest non-rigid modes (imaginary first)
   become extra Jacobian columns $`\mathbf{d}_{ik}\mathbf{d}_{ik}^{\mathsf T}`$ with $`\mathbf{d}_{ik} = \mathbf{l}_{ik}/\sqrt{m_i}`$; only the amplitudes are
   refined, each restrained to its harmonic value with $`\sigma = s\,a_k^0`$, imaginary ones unrestrained
   (`set_crystal_soft_modes`, `CRYSTAL:set_soft_mode_restraints`). `put_TLS_results` prints the
   amplitudes with an implied frequency, and $`n`$, $`p_{\rm eff}`$, $`\chi^2`$, GoF, AIC, BIC; Hamilton is formed
   from two runs' chi^2. Two traps found: (i) the soft columns carry 1/m in electron masses, about
   1e-5 of the TLS columns, so the null-space test dropped them -- the response columns are now
   normalised before the null-space and range tests and the scaling undone after; (ii) for planar
   urea K = 2 adds no parameter over K = 1 -- not a bug: the modes transform exactly (±1) under the
   site symmetry and the Hessian is symmetric to 5e-8; the second wag's ADP pattern
   (d d^T on each atom, not the motion, which has a different symmetry from the first wag's) is in
   the span of the first wag's and the rigid-body patterns. The count: five unique atoms give five
   out-of-plane U elements, and six patterns act on them -- the out-of-plane translation, the two
   in-plane librations, their coupling, and the two wags (report §1.7). Pitfall left in the code: a mode below `soft_mode_cutoff=`
   (compared with the *scaled* frequency) but beyond the K refined is in neither U^high nor the
   refinement -- noted in the research document; a printed warning would be better (open).

   **Urea results** (def2-SVP and TZVP, Hirshfeld, K = 0…4, full tables in
   `docs/REPORT_ON_MODE_FITTING.md` §5): the first wag (432i) and the in-plane C=O bend
   (645 cm⁻¹, refined to ~4x its harmonic amplitude, implied ~200 cm⁻¹) are significant by
   Hamilton at alpha = 0.005; the N-C-N bend (559) is not. (Modes 3 and 4 were first labelled NH2
   rocks from their displacements; their mass-weighted motion is 65 % and 83 % heavy-atom.) AIC and BIC never rise. Free ADPs
   remain significantly better than K = 4 (ratio 1.042 / 1.036 against 1.013). **But every soft
   mode moves the hydrogen ADPs away from neutron**: U_iso ratio 1.18–1.25 -> 1.29–1.41, S12
   0.45–0.87 -> 0.97–1.75. Working hypothesis: the extra freedom absorbs density-model error (an
   isolated-molecule density). Next test: the same sequence with cluster charges. The planned
   check on a molecule with a methyl torsion (gly_ala) is not yet run.

   Step-2 comparison done at the same time (def2-SVP/TZVP x Hirshfeld/TFVC x free/TLS/TLS+U^high,
   research document §5): TZVP lowers GoF by 0.37–0.47 everywhere; Hirshfeld beats TFVC by GoF;
   free beats TLS+U^high significantly in all four; TLS+U^high gives the best hydrogen shapes
   (S12 0.4–1.0); TFVC lengthens N–H by 0.01–0.04 Å, away from neutron.
4. **DONE on `tls-step4` (2026-10-05). Full $`\Sigma`$.** `use_soft_mode_correlations=` adds every cross term of
   a soft mode ($`C_t`$, $`C_\lambda`$, off-diagonal $`\Sigma_{\rm int}`$); the element order is `CRYSTAL:TLS_sigma_pairs` (21
   rigid-body, K amplitudes, then cross terms), so the default model is unchanged.
   `CRYSTAL:set_TLS_restraints` holds linear functions of $`\Sigma`$ toward targets: amplitudes toward
   harmonic (as step 3); cross terms toward 0 with $`\sigma`$ = `correlation_restraint=` (0.5) $`\times\sqrt{c_p c_q}`$, with $`c_p`$ the scale of coordinate $`p`$, i.e. the correlation coefficient; and **positivity** (`use_positive_tls_sigma=`,
   on): each eigenvector $`\mathbf{v}`$ of $`\Sigma`$ with a negative eigenvalue at the start of a cycle has $`\mathbf{v}^{\mathsf T}\Sigma\mathbf{v}`$ held at 0
   with sigma 1/100 of its scale. **Decision: a restraint, not the projection of §3.8** -- a projection
   after each cycle is undone by the next solve, so the refinement does not converge; the restraint
   is the inequality held while the data push against it, and lapses when they stop. Not done from
   §3.8's table: tr S as a restraint (still dropped exactly), special positions as restraints, the
   frequentist covariance alongside the Bayesian one. Also on this branch: TLS on an explicit
   cluster (the TLS body is the central molecule) and `create_cluster` keeping the auxiliary basis.
5. **The multi-temperature test** (Dylan, 2026-10-14): refine Σ at one temperature, predict the
   ADPs at others, and compare with data at those temperatures. This measures what the motion
   model knows, which a GoF at one temperature cannot. Plan in the next subsection.
6. **Later, not in this plan's first pass:** L1 by reweighting; a joint fit to several temperatures
   with the frequencies as parameters (Grüneisen, where `MULTI_T_ADP` is the reference); segmented TLS by bond
   graph (Trueblood–Dunitz attached rigid groups); anharmonic torsions by a one-dimensional Boltzmann
   sum in the periodic potential, refining the barrier instead of the amplitude; TLS into the CIF.

### 5a. The multi-temperature test: what the motion model knows

**Why.** At one temperature a free ADP on every atom can fit better than the motion model: urea
def2-SVP gives GoF 3.30 with 27 parameters against 3.47 with 18 (TLS plus one soft mode). But
free ADPs describe one data set and predict nothing. The motion model claims more: its Σ comes
from vibrations, so it fixes the ADPs at every other temperature. Whether that claim holds is the
measure of the information the model carries.

**Effective frequencies from a refined Σ.** The generalised coordinates Q of §2 are not all
mass-weighted: the rigid-body ones are a translation and a rotation. Their kinetic energy is
$`\tfrac12\dot{Q}^{\dagger}\mathbf{G}\,\dot{Q}`$, with the mass metric

```math
\mathbf{G} = \sum_{i=1}^{N} m_i\,\mathbf{B}_i^{\dagger}\mathbf{B}_i \qquad (5a.1)
```

where $`m_i`$ is the mass of atom $`i`$ and $`\mathbf{B}_i`$ is its $`3\times m`$ block of (1). For
the internal columns, which are mass-weighted normal coordinates, $`\mathbf{G}`$ is the unit
matrix; the Eckart conditions make the blocks between rigid-body and internal columns zero. Let
$`\lambda_k`$ and $`\mathbf{v}_k`$ be the eigenvalues and eigenvectors of the refined covariance in
mass-weighted form, $`\mathbf{G}^{1/2}\boldsymbol{\Sigma}\,\mathbf{G}^{1/2}`$. Each $`\lambda_k`$ is a
mean-square amplitude $`\langle Q_k^2\rangle`$, so (3) gives one effective frequency $`\omega_k`$ for
it, found by solving

```math
\lambda_k = \frac{\hbar}{2\omega_k}\coth\frac{\hbar\omega_k}{2k_{\rm B}T_1} \qquad (5a.2)
```

where $`T_1`$ is the temperature of the data, $`\hbar`$ is Planck's constant over $`2\pi`$ and
$`k_{\rm B}`$ is Boltzmann's constant. The right side falls steadily as $`\omega_k`$ rises, so the
root is unique. In the classical limit $`\omega_k = (k_{\rm B}T_1/\lambda_k)^{1/2}`$.

**Prediction.** At another temperature $`T_2`$, keep the eigenvectors and frequencies and recompute
each amplitude from (3):

```math
\boldsymbol{\Sigma}(T_2) = \mathbf{G}^{-1/2}\,\Big[\sum_k \mathbf{v}_k\,\langle Q_k^2\rangle(T_2)\,\mathbf{v}_k^{\dagger}\Big]\,\mathbf{G}^{-1/2} \qquad (5a.3)
```

and the stiff-mode part $`\mathbf{U}_i^{\rm high}`$ is recomputed from the Hessian at $`T_2`$. The ADPs
at $`T_2`$ follow from (1).

**The comparisons**, each against a baseline:

1. **Against the diffraction data at $`T_2`$.** Fix the ADPs at the prediction and refine only the
   positions and the scale (`refine_positions_only=`). Compare the GoF with a full fit at $`T_2`$.
   The baseline is the naive prediction for free ADPs, each scaled by $`T_2/T_1`$ (classical,
   no zero-point motion). The motion model has to beat it to show it knows anything.
2. **Against neutron ADPs at $`T_2`$**, hydrogens especially. The same baseline. Compare first at
   one temperature where X-ray and neutron data both exist, to measure the offset between the
   two kinds of ADP before using it.
3. **The effective frequencies against spectroscopy.** For urea: Capelli, Förtsch and Bürgi's
   64 cm⁻¹ mode, libration about C–O mixed with NH₂ pyramidalisation; the dispersion curves of
   Lefebvre et al.; the TOSCA spectrum of Johnson et al. For gly-L-ala: the room-temperature
   THz/far-IR spectrum of Kutteruf et al. and, if confirmed, the INS of Parker and Haris.

Both directions are worth running. Predicting down in temperature tests the zero-point motion;
predicting up tests the low frequencies, where the amplitudes grow fastest.

**What (5a.3) leaves out**, each a reason the prediction may fail: thermal expansion, which lowers
the lattice frequencies as the crystal warms; anharmonicity, which matters most for the torsions
and the softest librations; and the spread of frequencies over the Brillouin zone, which (5a.2)
replaces with one Einstein frequency for each eigenvector. Acoustic modes follow a Debye
spectrum, and at low temperature one Einstein frequency describes them poorly; Bürgi and Capelli
treat this.

**Data.**

| molecule | data | temperatures | where |
|---|---|---|---|
| urea | X-ray, the data of the existing tests | 123 K | `svp_final` runs; source to confirm |
| urea | neutron ADPs (Swaminathan, Craven and McMullan) | 12, 60, 123 K | the paper's tables; structure factors to look for |
| gly-L-ala | X-ray (Capelli et al., *IUCrJ* 2014) | 12 to 295 K, six temperatures | 150 K in `~/Dropbox/tonto_data/xray_neutron_set`; the others to fetch from the paper's supporting information |
| gly-L-ala | neutron (Capelli, Bürgi, Mason and Jayatilaka, *Acta Cryst. C* 2014) | 12, 50, 150, 295 K | to fetch |

Gly-L-ala is the better first case: X-ray structure factors at six temperatures make comparison 1
possible, and its five soft modes give more to transfer. Urea has only one X-ray temperature
here, so for urea only comparisons 2 and 3 can be made.

**Code.** One routine on `CRYSTAL`, next to `put_TLS_results`. It builds $`\mathbf{G}`$, finds the
$`\omega_k`$ from (5a.2), prints them with their eigenvectors' rigid-body and soft-mode content,
and writes the predicted ADPs for a list of temperatures (a keyword such as
`predict_adps_at_temperatures=`). It also needs a way to start a fit from given ADPs and hold them
fixed. Comparison 1 then needs no further code.

### Tests

Existing: `long/quartz_NN_HAR_L1_rhf_def2-SVP` (step 0), `short/h2o_rhf_6-31G(d)_normal_mode_analysis`
(step 1; will be re-blessed when the projection goes in), the urea and gly_ala HARs (steps 2–3).
New: one TLS-only HAR and one TLS+modes HAR with a committed Hessian file, blessed on achari2.


## 6. What the first version does not do

- Average the structure factor over the curved path of a libration (Johnson's correction; the
  apparent bond shortening). Second order in the libration amplitude; add when librations exceed
  a few degrees.
- Treat anharmonic torsions; they are Gaussian in the first version.
- Refine mode shapes. Only amplitudes and their mixing within the soft subspace.
- Fit to several temperatures at once.
- Read a Hessian in any format but Tonto's own flat vector, Gaussian's checkpoint and ORCA's `.hess`.


## 7. Open questions

- The frequency cut $`\omega_c`$ between soft and stiff, and whether the stiff set should get one refined
  scale factor.
- Whether to refine $`\Sigma`$ about the centre of mass and report at the centre of reaction, or refine the
  origin too (it is determined by the data to the extent S is).
- How to handle a molecule on a special position: T, L, S must carry the site symmetry, which the
  symmetry restraint of §3.8 can impose on the $`\Sigma`$ parameters as it does on atomic ones.
- Several molecules in the asymmetric unit: one $`\Sigma`$ each, with the Hessian of each, or of the whole
  asymmetric unit.
- Whether the harmonic frequency scale factor belongs here or in the user's Hessian program.
- Near-dependent soft-mode patterns, and how to remove them exactly by finding rigid groups in the
  Hessian: §10.


## 8. Record of the discussion (2026-10-02/03)

Kept so the reasoning is not lost; the plan above is the residue.

**Starting point.** Dylan proposed a vibrational Hartree treatment of the nuclei with the Einstein
approximation (each nucleus in a single-centre basis), minimising the Helmholtz free energy at
finite T with the electrons at T = 0. Two things came out of examining it:

- *A mean-field nucleus moves in a frozen electron cloud.* By Gauss's law the restoring force
  constant from the atom's own core is $`k \approx (4\pi/3)\,Z\rho_e(0)`$:

  | | $`\rho_e(0)`$ / bohr⁻³ | $`Z`$ | k, frozen cloud / Eh bohr⁻² | k, BO surface / Eh bohr⁻² | ratio |
  |---|---|---|---|---|---|
  | C | ≈ 120 | 6 | ≈ 3000 | ≈ 0.3 (a C–C stretch) | ~10⁴ |
  | H | ≈ 0.4 | 1 | ≈ 2 | ≈ 0.3–0.5 (an X–H stretch) | ~5 |

  On the Born–Oppenheimer surface the core moves with the nucleus and contributes no curvature;
  mean field freezes it. Carbon would vibrate 100 times too fast and its U would be 100 times too
  small. This is the known failure of mean-field nuclear–electronic orbital methods, which are used
  for protons only and then with an electron–proton correlation functional. So the nuclear part of
  the scheme was kept and the potential replaced by the BO surface.
- *With the BO surface, a single-atom Einstein model is still wrong for a molecular crystal.*
  Displacing one atom with its neighbours fixed stretches bonds (stiff); most of a room-temperature
  ADP comes from the six soft external modes (30–150 cm⁻¹), which an independent-atom potential
  cannot describe. Hence rigid-body motion plus internal modes.

**Rotations.** Free rigid-rotor wavefunctions (Dylan's first suggestion) are the basis for a gas;
in a crystal the molecule librates through a few degrees in a steep well, so the three rotations
and three translations form a 6D oscillator whose second moments are T, L, S, with (3) giving the
Boltzmann sum in closed form. The anharmonic case that matters is the curved path of a libration.

**Redundancy of 3N Cartesian plus 6 external coordinates.** Dylan proposed scaling the thermal
energy by the ratio of excess coordinates as a first approximation. Not needed: project the six
rigid-body vectors out of the Hessian (Eckart conditions) and 3N−6 + 6 = 3N exactly. Scaling would
change every U by 3N/(3N+6) (17% for N = 10) while the real error lives in the six soft directions
and is a factor of several; and modes do not share thermal energy evenly (external $`\approx k_B T`$ each,
internal mostly zero-point).

**Why fit directly against F rather than to refined ADPs** (Dylan's objection to the two-step
method as "not optimal for all parameters at once"): §3.7. Agreed.

**TLS and free U together with the eigenvalue filter** (Dylan): exactly degenerate, §3.7; the fix is
a penalty, §3.8. Fitting tr S by the filter is fine, and is the one case where the filter equals a
constraint.

**Is a Hessian needed for TLS?** No: the six rigid-body fields are geometry. The Hessian enters only
through the internal modes, §3.2.

**How restrictive is TLS plus positions?** Too restrictive for any molecule with a soft torsion. The
ladder: (1) TLS; (2) segmented TLS; (3) TLS plus fixed internal modes; (4) TLS plus refined soft-mode
amplitudes (Bürgi–Capelli normal-mode refinement); (5) TLS plus penalised free ΔU. The plan goes to
(4), with (5) as the safety net.

**Amplitude or frequency; form of the modes; L1; the stiff residue**: §3.2, §3.3, §3.6. Dylan knows
AIC and not BIC; §3.6 explains both and Hamilton. Dylan chose: fixed internal U's; options 1 and 2
(full or cheap Hessian) as the starting points; mode at a time.

**Notation**: B is M^(−1/2) l with the rigid-body columns added (Wilson, Decius and Cross), §2.

**Correction made during the discussion.** Claude said `LS_structure_fit` has site-symmetry
constraints on U; it has none in the normal matrix. Special-position shifts are symmetrised after
the solve by `stabilize_asym_atom_shifts`, and ill-determined directions are handled by the
eigenvalue filter. §3.8 and §4 state what the code does.


## 9. References

- V. Schomaker and K. N. Trueblood, *Acta Cryst.* B24, 63 (1968). TLS; the trace of S.
- J. D. Dunitz, V. Schomaker and K. N. Trueblood, *J. Phys. Chem.* 92, 856 (1988). Interpretation
  of ADPs; attached rigid groups (THMA).
- H.-B. Bürgi and S. C. Capelli, *Acta Cryst.* A56, 403 (2000); S. C. Capelli, M. Förtsch and
  H.-B. Bürgi, *Acta Cryst.* A56, 413 (2000). Normal-mode refinement against multi-temperature ADPs.
- A. Ø. Madsen, *J. Appl. Cryst.* 39, 757 (2006). SHADE: hydrogen ADPs from TLS plus internal modes.
- A. A. Hoser and A. Ø. Madsen, *Acta Cryst.* A72, 206 (2016); A73, 102 (2017). Dynamic quantum
  crystallography (NoMoRe): Γ-point periodic modes, frequency scale factors refined against the
  structure factors, spherical atoms (SHELXL). Urea is the test case of the 2016 paper. (This entry
  said "with HAR" until 2026-11-30; HAR came later: Wanat et al. 2021, two-step, and
  Butkiewicz et al. 2025, one full-matrix refinement.)
- H. Butkiewicz, M. Chodkiewicz, A. Ø. Madsen and A. A. Hoser, *IUCrJ* 12, 123 (2025). AAM_NoMoRe:
  NoMoRe with aspherical form factors from a `.tsc` file (HAR or TAAM via NoSpherA2/DiSCaMB).
- M. D. Winn, M. N. Isupov and G. N. Murshudov, *Acta Cryst.* D57, 122 (2001). TLS refined directly
  against the data, with residual B factors.
- W. C. Hamilton, *Acta Cryst.* 18, 502 (1965). The R-factor ratio test.
- E. B. Wilson, J. C. Decius and P. C. Cross, *Molecular Vibrations* (1955). Normal coordinates,
  Eckart conditions, the l and L matrices.
- C. K. Johnson, in *Crystallographic Computing* (1970). Curvilinear (libration) corrections.
- J. Kutteruf, C. M. Brown, L. K. Iwaki, M. B. Campbell, T. M. Korter and E. J. Heilweil,
  *Chem. Phys. Lett.* **375**, 337 (2003). THz/far-IR of gly-L-ala and other peptides, 298 K.
- S. C. Capelli, A. Förtsch and H.-B. Bürgi, *Acta Cryst.* **A56**, 413 (2000). Normal modes of
  urea fitted to multi-temperature neutron ADPs; the 64 cm⁻¹ mode.
- S. Swaminathan, B. M. Craven and R. K. McMullan, *Acta Cryst.* **B40**, 300 (1984). Urea,
  neutron diffraction at 12, 60 and 123 K.
- A. W. Lefebvre, M. More, R. Fouret, B. Hennion and R. Currat, *J. Phys. C* **8**, 2011 (1975).
  Phonon dispersion of deuterated urea by inelastic neutron scattering.
- M. R. Johnson, K. Parlinski, I. Natkaniec and B. S. Hudson, *Chem. Phys.* **291**, 53 (2003).
  INS of urea on TOSCA, with periodic DFT.
- S. C. Capelli, H.-B. Bürgi, S. A. Mason and D. Jayatilaka, *Acta Cryst.* **C70**, 949 (2014).
  Gly-L-ala, neutron diffraction at 12, 50, 150 and 295 K.
- S. C. Capelli et al., *IUCrJ* **1**, 361 (2014). Gly-L-ala, X-ray HAR at six temperatures.
- S. F. Parker and P. I. Haris, *Spectroscopy* **22**, 297 (2008). INS, IR and Raman of amino
  acids and dipeptides, Gly-Ala among them (abstract only seen).
- H. B. Bürgi, *Acta Cryst.* **B45**, 383 (1989). Internal translational oscillation (shift) of
  attached rigid groups; its indeterminacy; ΔU along bonds.
- V. Schomaker and K. N. Trueblood, *Acta Cryst.* **B54**, 507 (1998). Correlation of internal
  torsion with overall motion; six determinable parameters per group.
- J. D. Dunitz and D. N. J. White, *Acta Cryst.* **A29**, 93 (1973). The one-parameter torsion model.
- C. K. Johnson, in *Thermal Neutron Diffraction*, ed. B. T. M. Willis (1970), p. 132.
  Segmented rigid bodies.
- F. L. Hirshfeld, *Acta Cryst.* **A32**, 239 (1976). The rigid-bond test.
- P. Durand, G. Trinquier and Y.-H. Sanejouand, *Biopolymers* **34**, 759 (1994); F. Tama,
  F. X. Gadea, O. Marques and Y.-H. Sanejouand, *Proteins* **41**, 1 (2000). Normal modes from the
  Hessian projected onto rigid blocks.
- J. Painter and E. A. Merritt, *Acta Cryst.* **D62**, 439 (2006). Dividing a protein into TLS
  groups from the data.
- L. J. Bourhis, O. V. Dolomanov, R. J. Gildea, J. A. K. Howard and H. Puschmann, *Acta Cryst.*
  **A71**, 59 (2015). Olex2's constraints and restraints.

### 2026-10-13: the cutoff alone says which soft modes are refined (Dylan)

`n_soft_modes=` K is gone (it now stops with a message). `refine_soft_modes= YES` refines every
mode below `soft_mode_cutoff=` and every imaginary one; the default, NO, leaves them out of the
model, which is what every TLS and `tc-tls` result quoted so far did. So the case that used to
drop out silently, a mode below the cutoff and not among the K, cannot arise. Lost: refining one
of two imaginary modes alone, as K = 1 did for urea. Considered and turned down by Dylan: an
imaginary mode given a fixed amplitude from a frequency in the input; it is better to start
from a better Hessian, one without imaginary modes. `soft_mode_cutoff=` reads a unit after the number; a bare number
is cm^-1. The unit `cm-1` was listed as known but had no conversion factor, so it was read as
atomic units; `cm^-1` had a factor but was not listed. Both now work (`str.foo`). The three tests
with `n_soft_modes= 4` had a cutoff of 700, below which urea STO-3G has *five* modes (386i, 147i,
500, 578 and 668 cm^-1): the fifth was in neither part of the model, the very case that dropped
out silently. They now have `refine_soft_modes= YES` and a cutoff of 600, so four modes are
refined as before and the fifth is a stiff mode. Their numbers change a little for that reason
(GoF 7.0909, 7.0895 and 7.1462 on the Mac, against 7.0909, 7.0902 and 7.1446 in the references),
so their references are to be blessed again as a real change, not only for new printed tables.
With no soft modes refined nothing changes: urea def2-SVP `tc-tls` GoF 3.6578, and the other
three TLS tests give the numbers they gave before.


## 10. Rigid groups found from the Hessian, with exact removal of what the ADPs cannot see

**The aim.** Today each soft mode enters as its Hessian pattern, and the pattern moves every atom.
When two patterns are nearly dependent, the result is a large esd and a strong correlation, not
an exact null direction that can be removed. Bürgi (1989) and Schomaker and Trueblood (1998) avoid
this by hand. They split the molecule into rigid groups and give each group one physically chosen
motion relative to the rest. Their indeterminacies are then exact and can be counted in advance.
This section generalises their construction. The groups and their relative motions are found
from the Hessian at hand, in a hierarchy, and the indeterminacies are removed exactly, like the
symmetry coordinates of step 0.

### 10.1 Background: attached rigid groups

A molecule is split into a main rigid body (MAIN) and one or more attached rigid groups (ARGs).
Let $`\mathbf{r}_i`$ be the position of atom $`i`$ from an origin O, and let $`\mathbf{t}`$ and $`\boldsymbol{\lambda}`$ be the
translation and the libration (rotation) vector of the whole molecule, as in §3.1. An atom of MAIN
moves by

```math
\mathbf{u}_i = \mathbf{t} + \boldsymbol{\lambda}\times\mathbf{r}_i . \qquad (10.1)
```

An atom of an ARG moves by that plus a motion of its group relative to MAIN. The group's motion is
fixed in direction and has one random amplitude. Let $`\mathbf{a}`$ be a unit vector chosen along the
bond joining the group to MAIN, and $`\mathbf{P}`$ a point on that bond, measured from O.

- **Internal shift** (Bürgi): the group slides along $`\mathbf{a}`$ by a random distance $`\tau`$, every atom
  of the group by the same amount. A ligand moving in and out along its metal–ligand bond is the
  example.
- **Internal torsion** (Schomaker and Trueblood): the group turns about the axis through $`\mathbf{P}`$
  along $`\mathbf{a}`$ by a random angle $`\varphi`$.

So for an atom of the group

```math
\mathbf{u}_i = \mathbf{t} + \boldsymbol{\lambda}\times\mathbf{r}_i + \tau\,\mathbf{a}
\quad\text{(shift)}, \qquad
\mathbf{u}_i = \mathbf{t} + \boldsymbol{\lambda}\times\mathbf{r}_i + \varphi\,\mathbf{a}\times(\mathbf{r}_i - \mathbf{P})
\quad\text{(torsion)} . \qquad (10.2)
```

The group's atoms, $`\mathbf{a}`$ and $`\mathbf{P}`$ are fixed by the structure and the modeller's choice. The
refined quantities are second moments. Besides T, L and S, each group adds seven of them. For a
torsion they are $`\langle\varphi^2\rangle`$, the three components of $`\langle\varphi\boldsymbol{\lambda}\rangle`$ and the three of
$`\langle\varphi\mathbf{t}\rangle`$. For a shift, $`\varphi`$ is replaced by $`\tau`$.

In the notation of §2 the group's amplitude is one more generalised coordinate. Its column of
$`B_i`$ is $`\mathbf{a}`$ (shift) or $`\mathbf{a}\times(\mathbf{r}_i - \mathbf{P})`$ (torsion) for an atom of the group,
and zero for an atom of MAIN. The seven moments are one diagonal element of $`\Sigma`$ and the six
elements coupling it to $`\mathbf{t}`$ and $`\boldsymbol{\lambda}`$. They are the $`a_k`$, $`C_t`$ and $`C_\lambda`$ of
the soft modes, for a pattern chosen by hand.

**Only six of the seven can be found.** Take the torsion, with $`\lambda_\parallel = \boldsymbol{\lambda}\cdot\mathbf{a}`$
the part of the libration along the axis. Write $`\mathbf{R}_i = \mathbf{r}_i - \mathbf{P}`$, and
$`\mathbf{t}^* = \mathbf{t} + \boldsymbol{\lambda}\times\mathbf{P}`$ for the displacement of the point $`\mathbf{P}`$. Then (10.2) becomes

```math
\mathbf{u}_i = \mathbf{t}^* + \boldsymbol{\Lambda}\times\mathbf{R}_i, \qquad
\boldsymbol{\Lambda} = \boldsymbol{\lambda} + \varphi\,\mathbf{a} . \qquad (10.3)
```

This is (10.1) for a rigid body with its own translation $`\mathbf{t}^*`$ and libration $`\boldsymbol{\Lambda}`$.
The group's atoms see only these. Along the axis, the group's total rotation is
$`\Lambda_\parallel = \lambda_\parallel + \varphi`$, and the ADPs give

```math
\langle\Lambda_\parallel^2\rangle = \langle\lambda_\parallel^2\rangle + 2\langle\varphi\lambda_\parallel\rangle + \langle\varphi^2\rangle . \qquad (10.4)
```

MAIN fixes L, and with it $`\langle\lambda_\parallel^2\rangle`$. That leaves only the sum
$`\langle\varphi^2\rangle + 2\langle\varphi\lambda_\parallel\rangle`$. Schomaker and Trueblood set $`\langle\varphi\lambda_\parallel\rangle = 0`$.
For the shift the sum is $`\langle\tau^2\rangle + 2\langle t_\parallel\tau\rangle`$, where $`t_\parallel = \mathbf{t}\cdot\mathbf{a}`$.
Groups with special geometry lose more:

- a one-atom group with a shift loses its couplings to $`\boldsymbol{\lambda}`$, because the origin can be put on
  the atom;
- a two-atom or collinear group loses more;
- a torsion axis on a molecular symmetry element leaves three parameters or fewer.

Bürgi notes that no general rule for these cases is known. Each kind of group has to be analysed
on its own.

These losses are **exact**. They hold for any data, because they come from identities between the
columns of $`B_i`$. An exact null direction can be removed as a constraint, as tr S is (§3.8).
A Hessian mode moves every atom a little, so the same identity holds only approximately. The
direction is then merely poorly determined: a large esd, or a frozen parameter if a filter
catches it. That is the problem this section removes.

**The rigid-bond test.** Bürgi's eq. (28) gives the difference of the mean-square displacements
of two bonded atoms along their bond, $`\Delta U`$, for an internal shift. $`\Delta U`$ comes out as
$`\langle\tau^2\rangle + 2\langle t_\parallel\tau\rangle`$ plus terms that vanish when the origin is on the bond line. So
Hirshfeld's rigid-bond test measures exactly the combination the data can determine. The stiff
part of each stretch is already in $`U^{\rm high}`$. A restraint toward the Hessian sets only the split
that the data cannot see.

### 10.2 Rigidity judged against the soft modes only

The stiff modes are held fixed, in $`U^{\rm high}`$, and no refined parameter touches them. So whether
a group deforms in a stiff mode does not matter. A set of atoms G counts as rigid when **the soft
modes**, the ones that are refined, move it as a rigid body.

Let $`\mathbf{d}_{ik}`$ be the displacement of atom $`i`$ in soft mode $`k`$ per unit amplitude (§3.2), and
$`a_k^0`$ the mode's harmonic mean-square amplitude, eq. (3). For a set G of $`n_G`$ atoms, let
$`\mathbf{d}_k^G`$ be the $`3n_G`$-vector of the mode's displacements on those atoms. Let $`R_G`$ be the
$`3n_G\times 6`$ matrix whose rows for atom $`i`$ are $`[\,1\mid A_i\,]`$, with $`A_i`$ the cross-product matrix
of §3.1, so that $`R_G\,(\boldsymbol{\tau},\boldsymbol{\theta})`$ is the rigid displacement $`\boldsymbol{\tau} + \boldsymbol{\theta}\times\mathbf{r}_i`$ of
every atom of G. The projector onto rigid motions of G is

```math
\Pi_G = R_G\,(R_G^{\mathsf T} R_G)^{-1} R_G^{\mathsf T} , \qquad (10.5)
```

and the **non-rigidity** of G is the mean-square motion within G that the soft modes cause and a
rigid body cannot follow:

```math
\rho(G) = \sum_{k\,\in\,\rm soft} a_k^0\, \bigl|(1 - \Pi_G)\,\mathbf{d}_k^G\bigr|^2 . \qquad (10.6)
```

$`R_G`$ has rank 6 for three or more atoms not on a line, and rank 5 for two atoms or a line. There
the inverse in (10.5) is a pseudo-inverse. The fit is unweighted, because ADPs are unweighted
displacements. $`\rho`$ is in Å², the units of an ADP.

**For two atoms, (10.6) is the rigid-bond test.** The rigid motions of a pair include everything
except a change in its length. So with $`\mathbf{e}_{ij}`$ the unit vector along the pair,

```math
\rho(\{i,j\}) = \tfrac12 \sum_{k\,\in\,\rm soft} a_k^0\,\bigl[(\mathbf{d}_{ik} - \mathbf{d}_{jk})\cdot\mathbf{e}_{ij}\bigr]^2
= \tfrac12\,\Delta U_{ij}^{\rm soft} , \qquad (10.7)
```

half of Hirshfeld's $`\Delta U`$ from the soft modes alone. Equation (10.6) is the same test for a
group of any size.

**The groups.** Grow them by merging, starting with every atom in a group of its own ($`\rho = 0`$). At
each step merge the two **bonded** groups A and B whose union adds least non-rigidity,
$`\rho(A\cup B) - \rho(A) - \rho(B)`$, and record that value as the height of the merge. Only bonded
groups are merged, so every group is a connected piece of the molecule. The record is a tree
(dendrogram) whose leaves are atoms and whose root is the whole molecule. Cut it where the height
first exceeds a tolerance $`\varepsilon`$ per atom. The natural scale for $`\varepsilon`$ is the precision of an
ADP, about $`10^{-4}`$ Å², which is also the scale of Hirshfeld's criterion.

**The cutoff gives the hierarchy.** The soft set grows as $`\omega_c`$ rises. With no soft modes every
$`\rho`$ is zero, the whole molecule is one group, and the model is TLS. Each mode that comes in below
$`\omega_c`$ splits off the groups it moves relative to each other: first a methyl, say, then a phenyl
ring, then the methyl from the ring. So the tree, and the cut through it, follow the one parameter
already in the model.

### 10.3 The relative motions, from the Hessian projected onto the groups

Bürgi and Schomaker and Trueblood chose each group's relative motion by hand. Here the Hessian
chooses. With $`g`$ groups, let $`\mathcal{R}`$ be the $`3N\times 6g`$ matrix whose block for group G is
$`R_G`$ on the rows of G's atoms and zero elsewhere. Then $`\mathcal{R}\,\mathbf{c}`$ is the displacement of
every atom when group G moves rigidly by $`(\boldsymbol{\tau}_G,\boldsymbol{\theta}_G)`$, these being the six components
of $`\mathbf{c}`$ for G. Project the Cartesian Hessian $`H`$ and the mass matrix $`M`$ onto these
coordinates and solve the small eigenproblem

```math
H_g = \mathcal{R}^{\mathsf T} H\, \mathcal{R}, \qquad
M_g = \mathcal{R}^{\mathsf T} M\, \mathcal{R}, \qquad
H_g\,\mathbf{c}_k = \omega_k^2\, M_g\,\mathbf{c}_k . \qquad (10.8)
```

This is the rotation–translation-block method of protein normal-mode analysis (Durand, Trinquier
and Sanejouand, 1994; Tama et al., 2000). For an isolated molecule six of its modes are the
overall translation and rotation, at zero frequency. The others below $`\omega_c`$ are the soft motions
of the groups relative to each other. Each gives every group a rigid displacement, so its pattern
on atom $`i`$ of group G is

```math
\mathbf{d}_{ik} = \boldsymbol{\tau}_{Gk} + \boldsymbol{\theta}_{Gk}\times\mathbf{r}_i , \qquad (10.9)
```

exactly rigid on each group by construction.

**Reading a relative motion: the screw axis.** Take a group and its parent in the tree, and their
relative rigid displacement in mode $`k`$, $`(\boldsymbol{\tau}_{\rm rel},\boldsymbol{\theta}_{\rm rel})`$. By Chasles' theorem,
any small rigid displacement is a rotation about some axis plus a translation along that axis.
The axis is along $`\boldsymbol{\theta}_{\rm rel}`$ and passes through the point

```math
\mathbf{p} = \frac{\boldsymbol{\theta}_{\rm rel}\times\boldsymbol{\tau}_{\rm rel}}{|\boldsymbol{\theta}_{\rm rel}|^2} , \qquad
h = \frac{\boldsymbol{\theta}_{\rm rel}\cdot\boldsymbol{\tau}_{\rm rel}}{|\boldsymbol{\theta}_{\rm rel}|^2} , \qquad (10.10)
```

where $`h`$, the pitch, is the translation along the axis per unit rotation. This classifies each
relative motion:

- **a torsion** (Schomaker and Trueblood) has its axis on the bond and zero pitch;
- **a shift** (Bürgi) has $`\boldsymbol{\theta}_{\rm rel} = 0`$: a pure translation, along the bond;
- **a hinge or wag** has its axis through the joint atom, across the bond;
- anything else is a general screw, which neither paper treats.

Printing $`\mathbf{p}`$, the direction of the axis and $`h`$ for each soft relative motion gives the
chemist's description of it, and is the check that the method recovers Bürgi's choices where
they are obvious.

**What is left over.** The part of each original soft mode that is not rigid on its groups,
$`(1 - \Pi)\,\mathbf{d}_k`$, is small by the choice of $`\varepsilon`$. It is put into $`U^{\rm high}`$ at its harmonic
amplitude, so that, as now, no motion is in both terms of the model or in neither.

### 10.4 Exact removal of the indeterminacies

The ADPs see $`\Sigma`$ only through the linear map $`\Sigma \mapsto \{U_i = B_i\Sigma B_i^{\mathsf T}\}`$. A direction
$`\Sigma'`$ that this map sends to zero for every atom is invisible to every data set. With rigid
patterns (10.9), each such direction comes from an identity among the columns of $`B_i`$, like (10.3).
The map's singular values are then either zero to rounding error or of the order of the others,
with nothing in between. The null space can be found with a cut set by rounding error, about
$`10^{-10}`$ relative, not by the data. It is removed by taking a basis of the rest as the columns of J,
the same construction as the symmetry coordinates of step 0. The two combine: site symmetry first,
then this null space within the symmetric subspace.

The count of removed directions can be checked against §10.1. A torsion loses one, a shift loses
one, and a one-atom or collinear group loses the number Bürgi gives.

Near-null directions can still come from the geometry itself: a group that is almost collinear,
or a joint that is almost on a mirror plane. Those are real, not artefacts of the patterns. The
remedy is to merge the group into its parent (move up the tree), not to filter it.

### 10.5 Restraint targets from the projected Hessian

The eigenproblem (10.8) gives the harmonic covariance of the group coordinates. With $`\mathbf{c}_k`$
normalised so that $`\mathbf{c}_k^{\mathsf T} M_g\,\mathbf{c}_l = \delta_{kl}`$, and $`\langle Q_k^2\rangle`$ from eq. (3),

```math
\Sigma^0_g = \sum_{k\,\in\,\rm soft} \langle Q_k^2\rangle\, \mathbf{c}_k\,\mathbf{c}_k^{\mathsf T} . \qquad (10.11)
```

$`\Sigma^0_g`$ gives a target for every element of the internal block of $`\Sigma`$, correlations
included. The correlations are then held toward the Hessian's values instead of toward zero
(§3.8). Where the data determine a quantity, the data decide it. Where they do not, the
indeterminate splits included, the Hessian decides, and the output says so.

**Limit.** An isolated-molecule Hessian has no crystal around the molecule. Its overall
translation and rotation cost no energy, so it says nothing about how the internal motion couples
to them: no target for $`C_t`$ and $`C_\lambda`$. Targets for those need a Hessian with the
neighbours present: the cluster Hessians already in use, the J-embedding work, or the
CrystalExplorer interaction energy as a cheap crystal field (Dylan's suggestion to Bürgi).

**The cross-term restraint today (Dylan's question, 2026-11-30).** Today every cross term is
held toward $`\rho = 0`$ with width $`f_\rho`$ = `correlation_restraint=` (0.5). The target 0 is physical.
For two coordinates with force constants $`H_p`$, $`H_q`$ and coupling $`h_{pq}`$, the classical covariance
is $`k_B\Theta\,H^{-1}`$, and for the $`2\times2`$ case $`\rho = -h_{pq}/\sqrt{H_p H_q}`$. An isolated-molecule
Hessian has $`h_{pq} = 0`$ by construction, so zero is its prediction. The width 0.5 is not
physical: it is close to the standard deviation of a uniform distribution on $`[-1,1]`$, which is
$`1/\sqrt3 \approx 0.58`$, so it encodes only $`|\rho| \le 1`$. In urea it does not matter: widths
0.25 to 10 give the same GoF to 0.0001, because the data fix every $`\rho`$ to 0.03–0.11 (REPORT §5).
It will matter for a correlation the data barely see, which is the case (10.11) is for. The text
explaining this is now in REPORT §2.4, eq. (15).

**Targets and widths for the cross terms (to do, with step 5).**

1. Build $`\Sigma^0`$ for the full coordinate set $`(\mathbf{t}, \boldsymbol\lambda, Q_1,\dots,Q_K)`$ from a Hessian with the
   neighbours present: project it onto these coordinates (the projection of (10.8) with
   $`\mathbf{t}`$ and $`\boldsymbol\lambda`$ as extra columns), then apply eq. (3) as a matrix function. Use the quantum
   form, not $`k_B\Theta\,H^{-1}`$, so that stiff couplings get zero-point weight.
2. Hold each cross term toward $`\rho^0_{pq}`$ from $`\Sigma^0`$ instead of 0. Keep the restraint on $`\Sigma_{pq}`$
   with scales from the current $`\Sigma`$, so it stays linear (REPORT §2.4).
3. Set the width from the spread of $`\rho^0_{pq}`$ over the environments already computed for urea
   (isolated, cluster charges, 7-molecule cluster; RHF and B3LYP), with a floor so that no
   width is below the esd the data would give. Keep `correlation_restraint=` as the fallback
   when no environment Hessian is given.
4. Check: urea $`K = 3`$, B3LYP with cluster charges. The predicted $`\rho^0`$ for the wag against
   libration about C=O should have the sign of the refined $`-0.51(14)`$. GoF, $`p_{\rm eff}`$ and the
   Hamilton test against the target-0 model. Hydrogen ADPs against neutron.

### 10.6 Plan

Each step changes nothing for an input that does not ask for it.

| step | what | check |
|---|---|---|
| 1 | Compute $`\rho`$ (10.6) and the tree; print the merge heights and the groups at the cut. No change to the refinement. | Algebraic: for every bonded pair, (10.7) equals half of $`\Delta U^{\rm soft}`$ computed directly. Chemical: urea and a molecule with a methyl group give the groups a chemist would choose. |
| 2 | Solve (10.8) and print each soft relative motion as a screw (10.10). | A methyl torsion comes out with its axis on the C–C bond and pitch near zero. |
| 3 | Refine with the rigid patterns (10.9) in place of the Hessian patterns, the rest going into $`U^{\rm high}`$. | With every atom its own group the patterns are the Hessian's, and the result equals today's to the printed digit. With one group the result equals TLS only. |
| 4 | Exact null-space removal (10.4), combined with site symmetry. | A clear gap in the singular values. The counts agree with §10.1. Urea's two wags give one parameter, now as an exact null direction. |
| 5 | Targets (10.11) for the internal block of $`\Sigma`$. | $`p_{\rm eff}`$, GoF and the Hamilton test against today's model; ADPs against neutron for the molecules of the X-ray and neutron set that have methyl or nitro groups. |

Possible keywords: `rigid_groups= auto` (the tree, cut at the tolerance) or an explicit list of
atom groups, and `rigid_group_tolerance=` for $`\varepsilon`$.

**Open questions.**

- The tolerance $`\varepsilon`$, and whether it should be per atom or per group.
- Whether a group of one or two atoms should always be merged into its parent. Such groups carry
  most of the exact losses of §10.1.
- An unweighted rigid fit (10.5), as here, or one weighted by the expected precision of each
  atom's ADP (hydrogens worse).
- Whether the tree should come from the soft set at one $`\omega_c`$, or from the order in which the
  groups split as $`\omega_c`$ rises.
- A Hessian with the crystal present (§10.5), for the $`C_t`$ and $`C_\lambda`$ targets.

### 10.7 Discussion of 2026-11-30 (Dylan)

Prompted by Bürgi's questions on ADP_I (his email of 2026-11-20) and his two papers. Dylan's
points: the information in a failed rigid-bond test is already in the data, and the restraint to
the model Hessian uses what it can. The large esds and correlations that come from nearly
dependent patterns are why Tonto moved from eigenvalue filtering to exactly removed symmetry
coordinates, in the spirit of Bourhis et al. (2015). The way forward is to find more or less rigid
entities in the model Hessian, preferably in a hierarchy, and remove the indeterminacies exactly.
Bürgi's hand-built, physically motivated construction points the way, and it should generalise
from the Hessian at hand. §10.2–10.6 are the proposal. Nothing is implemented yet.


## 11. NoMoRe, the crystal force field as a prior, and the paper for Bürgi

**Started 2026-11-30 (Dylan).** Three things, in order of the deadline.

**Deadline.** Dylan meets Hans-Beat Bürgi on 17 or 18 December 2026 and wants a **draft paper on
this topic by then**. Remind Dylan to start at the end of the week of 30 November (Friday
4 December), or at the latest in the week of 7 December.

### 11.1 What NoMoRe is (read 2026-11-30)

Sources read in full: Hoser & Madsen, *Acta Cryst.* A72, 206 (2016) and its supporting files
(saved in `~/Dropbox/manuscripts/Hoser_2016_Acta_Cryst_A_72_p206-14*`: `supp1.pdf` statistics and
scale factors, `supp2.zip` the urea CIFs, `supp3.zip` the CRYSTAL09 outputs); Butkiewicz et al.,
*IUCrJ* 12, 123 (2025), `Butkiewicz_2025_IUCrJ_12_p123-36.pdf`. The 2017 applications paper is not
read yet.

- **Model.** CRYSTAL09, B3LYP/6-31G(d,p) and B3LYP/TZP, no dispersion correction, positions
  optimised in the experimental cell, Γ point only. Urea: $`Z = 2`$, 16 atoms, 48 modes. ADPs are the
  harmonic sum over all 48 modes, uncorrelated (REPORT §1.9). Refined: frequency scale factors of
  the 12 lowest modes (8 independent, symmetry-related modes share one) plus one "medium-frequency
  scaling factor" for the rest below 500 cm⁻¹. Acoustic modes started at 50 cm⁻¹. Eigenvectors never
  refined. Positions refined by SHELXL in a separate block; gradients by finite difference (step
  0.007 of the scale factor), BFGS minimising wR2; esds underestimated (block refinement; Monte
  Carlo esds in the 2017 paper).
- **Urea results (2016, Table 1 and S1).** Data: Birkedal et al. (2004), 123 K, 1045 reflections in
  their CIF (ours: 817). wR2 free IAM 0.081; NoMoRe 12 modes 0.1043 (6-31G(d,p)), 0.0964 (TZP).
  Mean hydrogen S12 to neutron 1.00 / 0.85; heavy atoms against SHELXL 0.04 / 0.02. Scale factors
  0.5–2.5. Modes 4, 5 (41, 63 cm⁻¹ at Γ): NH₂ out-of-plane + libration about C=O, H out-of-plane
  motion reduced; refined 72, 91 cm⁻¹ (INS Brillouin-zone average 71). Modes 6, 7 (E, 100 cm⁻¹):
  in-plane libration through O + NH₂ pyramidalisation, refined about 50 cm⁻¹ lower.
- **Their remark on TLS:** a TLS fit to urea's X-ray ADPs is singular because C, N, O lie on a
  quadratic curve (Schomaker & Trueblood 1968). Ours is refined against F with the hydrogens and
  $`U^{\rm high}`$, and determines all 8 TLS parameters on the mm2 site; worth one sentence in the paper.
- **2025 (AAM_NoMoRe):** one full-matrix refinement of frequency scales (and optionally positions)
  with fixed aspherical form factors read from a `.tsc` file; only modes with more than 80 %
  external motion refined; α-glycine hydrogen S12 0.08 (volume-normalised S12, so not comparable
  with ours or with 2016); fit sometimes worse than HAR (L-alanine wR2 twice HAR's). Heat
  capacities from refined frequencies agree with calorimetry.

The comparison and its table are in REPORT §1.9; the urea side by side in REPORT §5, "Urea: compared with NoMoRe". In the REPORT's model names (§1.8: TLS, TLS+St,
TLS+St+So, TLS+St+So+Co), NoMoRe is St+So on the cell's Γ-point modes: no TLS term, no refined Co.

### 11.2 The crystal force field as a prior and initial guess (Dylan: "use their force field as an initial guess")

`urea_631G.out` and `urea_TZP.out` print all 48 Γ-point frequencies and eigenvectors ("NORMAL MODES
NORMALIZED TO CLASSICAL AMPLITUDES"), 4 decimals. No imaginary modes: the lowest 12 are below
216 cm⁻¹ (6-31G(d,p)), the next at 358. Plan:

1. **Reader.** Parse a CRYSTAL frequency output: cell, atoms, frequencies, eigenvectors. Undo the
   "classical amplitude" normalisation (check against CRYSTAL's manual: amplitude per unit
   classical energy, so mass-weight and renormalise to orthonormal $`\mathbf{l}_j`$). Check: rebuilding
   $`H' = \sum_j \omega_j^2\,\mathbf{l}_j\mathbf{l}_j^{\mathsf T}`$ and diagonalising returns the printed frequencies to print precision.
2. **Atom map.** Match the 16 atoms of CRYSTAL's primitive cell (optimised positions) to Tonto's
   molecule and its symmetry mate, by position after the cell transformation. Report the largest
   position difference.
3. **Covariance first, then restrict.** Form the cell covariance $`\Sigma_{\rm cell} = \sum_j \langle Q_j^2\rangle\,
   \mathbf{l}_j\mathbf{l}_j^{\mathsf T}`$ (mass-weighted, then back to Cartesian), at 123 K, acoustic modes at a chosen
   frequency (50 cm⁻¹ as NoMoRe, or left out and given to T). Take the block of one molecule:
   this is the *marginal* covariance, which is right. Projecting the *Hessian* onto one
   molecule's coordinates would give the conditional one (neighbours held still), which is wrong
   for a prior. Express the block in the coordinates $`(\mathbf{t}, \boldsymbol\lambda, Q_1..Q_K)`$ by least squares with the
   $`B_i`$ of eq. (11) of the REPORT: $`\Sigma^0 = B^+ \Sigma_{\rm mol} B^{+\mathsf T}`$, and report the residual (motion
   the coordinates do not describe).
4. **Uses, each a switch, each checked on urea against today's model by GoF, Hamilton, $`p_{\rm eff}`$
   and hydrogen S12 to neutron:**
   - (a) $`U^{\rm high}`$ from the crystal modes above $`\omega_c`$ in place of the isolated-molecule one
     (no imaginary wags);
   - (b) soft-mode amplitude targets $`a_k^0`$ from $`\Sigma^0`$;
   - (c) cross-term targets $`\rho^0_{pq}`$ from $`\Sigma^0`$, replacing 0 (the plan at the end of §10.5);
   - (d) starting values of T, L, S from $`\Sigma^0`$ (only a starting point; they stay free).
5. **Which soft modes.** The molecular modes $`Q_k`$ in (11) are still the isolated or cluster
   Hessian's. Alternative: take them from the crystal force field restricted to one molecule
   (internal part of the marginal covariance, eigen-decomposed). Try both.
6. **Later:** Tonto computes its own Γ-point force field (a cluster with periodic images is not
   available; the cluster Hessian is the nearest thing we have) so the method does not depend
   on CRYSTAL. And ORCA/Gaussian Hessian readers (REPORT §7).

### 11.3 Direct comparison with NoMoRe on the same urea data

1. Find out why our set has 817 reflections and theirs 1045 (same Birkedal measurement? merging,
   a cut, or a different file). Get theirs if they differ; refine ours on it.
2. Refine with their published model as a fixed model (their 12-mode CIF ADPs held, our HAR
   positions refined): GoF against our TLS+St and TLS+St+So+Co (K = 3) on the same data.
3. Compute S12 both ways (plain Whitten–Spackman, and volume-normalised as in the 2025 paper)
   for all models, so the numbers in REPORT §5 ("Urea: compared with NoMoRe") compare like with like.

### 11.4 The paper (draft for 17/18 December 2026)

Working title: *Refining molecular motion against X-ray data: rigid-body motion, Hessian modes and
their correlations, with Hirshfeld atoms.* Short, in the style of the 2008 Acta A HAR paper
(memory: paper style). Journal to be decided with Bürgi. Outline:

1. Introduction: ADPs as a mean-field model; TLS (Schomaker–Trueblood), attached groups (Bürgi
   1989, S&T 1998), normal-mode analysis (Bürgi–Capelli 2000), NoMoRe (2016, 2025). What is new
   here: TLS refined directly against F with Hessian stiff modes subtracted, soft modes with
   correlations to the rigid-body motion, HAR in the same refinement, exact removal of
   indeterminacies, model choice by Hamilton.
2. Theory: REPORT §1.3–1.8 and §2.4 condensed (eqs. 4, 9, 10, 11, 14, 15).
3. Urea: REPORT §5 (Hirshfeld rows), the correlation result $`\rho = -0.51`$, the NoMoRe comparison.
4. Optionally 11.2(a)–(c) if done in time: the crystal force field as prior.
5. Discussion: what the data determine (indeterminacies, §10), the free-ADP gap, rigid groups from
   the Hessian (§10) as the generalisation of Bürgi 1989.

Needs before writing: §11.3 (1) at least, so the comparison is on the same data; a second
molecule if Bürgi expects one (the X-ray + neutron set; the benzene data are lost, see the
session of 2026-11-30).

### 2026-11-30: the water check, moved here from the REPORT

Removed from REPORT §5 as a check, not a result (Dylan). The text as it was:

> RHF/6-31G(d) Hessian from Gaussian. After the projection the six rigid-body modes are exactly
> zero. The internal frequencies are 1826.4, 4070.3 and 4188.5 cm⁻¹, against Gaussian's 1826.6,
> 4070.6 and 4188.8; Tonto uses average atomic masses and Gaussian isotopic ones. At 0 K the
> hydrogen U^high has principal values 0.0043 and 0.0038 Å² in the molecular plane and zero out of
> it, where water has no internal mode. The O–H stretch alone gives ħ/2μω ≈ 0.0046 Å².


## 12. Determinable combinations, fixed elements and the resolution matrix

**Drafted 2026-12-22 for Dylan's approval. Nothing here is coded.** The theory is in the paper
(2026-ADP-I), Sections 2.5 "Determinable combinations" and 2.8 "What the data determine". This
section is the Tonto side. It follows a discussion of Dylan with Hans-Beat Bürgi: report hard numbers
only for the combinations the data can determine, as Schomaker and Trueblood (1998, Table 2) did.

### 12.1 How this links to the earlier plans

- **§10.4, exact removal of the null space.** Kept, but changed in one respect. Today the null
  space is removed by taking an orthogonal basis of the rest (`make_TLS_jacobian_columns`, the
  stage "Drop what no U sees"). Fitting $`\Sigma`$ back from the ADPs then gives the solution of smallest
  norm, which depends on the units and has no physical meaning. Here the null space is removed by
  **fixing chosen elements of $`\Sigma`$ at calculated values** and refining the others.
- **§10.5, targets from a Hessian with the neighbours present.** Item 1 of its to-do list builds
  $`\Sigma^0`$ for $`(\mathbf{t},\boldsymbol\lambda,Q_1,\dots,Q_K)`$. That is the same $`\Sigma^0`$ as here, eq. (12.3). It is
  built once and used twice: as the values of the fixed elements, and as restraint targets.
- **§11.2 (b)–(d), the crystal force field as a prior.** Same use of $`\Sigma^0`$; the source there is
  the CRYSTAL Γ-point force field, here the block of the seven-molecule cluster.
- **The persistent-$`\Sigma`$ plan of 2026-12-16 (keyword `keep_tls_null_space=`, branch
  `tls-keep-null-space`) is superseded.** It was needed because a part of $`\Sigma`$ that changes no ADP
  is lost when $`\Sigma`$ is refitted from the ADPs each cycle. With fixed elements the refined elements
  and the ADPs determine each other uniquely, eq. (12.2), so $`\Sigma`$ need not be stored between cycles.
  The branch is still the place for this work.
- **The molecular Einstein model (paper Section 2.7)** uses the same machinery with the Einstein
  modes as coordinates, and needs no stored $`\Sigma`$ either. It comes after the steps below.

### 12.2 The equations the code needs

Let $`\boldsymbol\sigma`$ hold the $`n`$ elements of $`\Sigma`$ that the site symmetry leaves independent, in the
inertial frame, and let $`J`$ be the derivative of all the ADPs with respect to $`\boldsymbol\sigma`$. $`J`$ has rank
$`r`$ and a null space of dimension $`d = n - r`$. Divide the elements into $`r`$ refined ones (E) and $`d`$
fixed ones (F), such that the columns $`J_E`$ are linearly independent. Then

```math
J_F = J_E\,G , \qquad G = (J_E^{\mathsf T} J_E)^{-1} J_E^{\mathsf T} J_F . \qquad (12.1)
```

With the fixed elements at calculated values $`\boldsymbol\sigma_F^0`$, the refined values that reproduce the ADPs
of any $`\boldsymbol\sigma`$ are

```math
\tilde{\boldsymbol\sigma}_E = \boldsymbol\sigma_E + G\,(\boldsymbol\sigma_F - \boldsymbol\sigma_F^0) . \qquad (12.2)
```

So each refined value is one determinable combination, and the rows of $`G`$ state which. The
columns of $`[-G\,;\,1]`$ are a basis of the null space.

**The calculated covariance.** With $`\mathbf{l}_k^{\rm E}`$, $`\omega_k^{\rm E}`$ the $`3N`$ modes of the unprojected
mass-weighted force constants of the molecule in its fixed surroundings, and $`a_k^0`$ the harmonic
amplitude, eq. (3), at $`\omega_k^{\rm E}`$,

```math
\Sigma^0_{pq} = \sum_{k=1}^{3N} W_{pk}\,a_k^0\,W_{qk} , \qquad (12.3)
```

where $`W_{pk}`$ is the rigid-body projection of mode $`k`$ (paper eq. for $`C_{\kappa k}`$) when $`p`$ is a
translation or a libration, and $`\mathbf{l}_p^{\mathsf T}\mathbf{l}_k^{\rm E}`$ when $`p`$ is a soft mode of the isolated
molecule.

**The order of trust.** In the basis of the six rigid-body vectors and the internal modes of the
isolated molecule, the force constants divide into a rigid segment, an internal segment and a
coupling segment. Elements of $`\Sigma`$ are ranked: internal segment ($`\Sigma_Q`$) most trusted, coupling
segment ($`C_t`$, $`C_\lambda`$) next, rigid segment ($`T`$, $`L`$, $`S`$) least. Within a segment, element $`pq`$
ranks by $`(\bar\omega_p\bar\omega_q)^{1/2}`$, the higher the more trusted, $`\bar\omega_p^2`$ being the diagonal force
constant of coordinate $`p`$. Elements are taken from the least trusted; one is refined if its column
of $`J`$ is independent of those already taken, and fixed otherwise. This is the greedy algorithm
(Edmonds 1971), and for a given ranking its result is unique.

**The resolution matrix.** With $`A`$ the normal matrix of the data and $`R`$ that of the restraints,

```math
\Gamma = (A+R)^{-1}A , \qquad A\,\mathbf{x}_i = \gamma_i\,(A+R)\,\mathbf{x}_i . \qquad (12.4)
```

$`\Gamma_{ii}`$ is printed with each refined element and the $`\gamma_i`$ with their combinations. Tonto's
normal matrix holds all the parameters, positions and scale included, and $`R`$ is zero for those. The
block of $`\Gamma`$ for the motion parameters is then the same as the paper's form with the positions and
scale eliminated, so nothing extra has to be computed.

### 12.3 Steps, each with its check

Each step changes nothing for an input that does not ask for it.

| step | what | check |
|---|---|---|
| A | **Report only.** In `make_TLS_jacobian_columns`, after the site symmetry: choose independent elements of $`\Sigma`$ in the inertial frame, form $`J`$, print $`n`$, $`r`$, $`d`$ and the elementary null vectors (the null vectors of smallest support), species by species. No change to the refinement. | TLS alone gives one vector, $`(S_{11},S_{22},S_{33})`$ with equal components. Urea $`K = 4`$ with correlations gives $`d`$ equal to the number of directions dropped today, four of them out of plane, in agreement with the outside script of 2026-12-16. |
| B | **$`\Sigma^0`$ from the segmented force constants**, eq. (12.3): read the unprojected $`3N\times3N`$ block, print the three segments, the $`\bar\omega_p`$, and $`\Sigma^0`$ in the inertial frame as $`T`$, $`L`$, $`S`$, amplitudes and correlations. No change to the refinement. | With an isolated-molecule Hessian the rigid and coupling segments are zero to rounding and $`\Sigma^0`$ is diagonal with the $`a_k^0`$. With `fcm_cluster7_mm2.txt` all 24 frequencies are real, the six cage modes at 47 to 172 cm⁻¹, and the wag correlations are those of the outside script ($`-0.24`$ and $`-0.12`$). $`\Sigma^0`$ has no negative eigenvalue. |
| C | **Fixed elements.** Rank the elements, divide them by the greedy rule, print the division and $`G`$. With the new keyword, the refinement's motion parameters are the refined elements; `make_TLS_sigma_vector` subtracts the fixed elements' ADPs before its fit, and the rebuild of the ADPs adds them. | With every restraint off, GoF and ADPs equal those of today's run to the printed digit, because the two span the same ADPs. The refined elements equal eq. (12.2) applied to today's smallest-norm solution. The solver drops no direction, and every refined element has an esd. |
| D | **Restraints with fixed elements.** Positivity kept. For the refined cross terms, run both choices: no restraint, and a restraint toward $`\rho^0_{pq}`$ from $`\Sigma^0`$ (§10.5, item 2) in place of zero. | GoF, $`p_{\rm eff}`$ and the Hamilton test between the two; "Directions of Sigma held at 0" should fall to none if the calculated values are sensible. |
| E | **Resolution output**, eq. (12.4): $`\Gamma_{ii}`$ beside each refined element in the $`\Sigma`$ table, and the $`\gamma_i`$ with their combinations. | The $`\Gamma_{ii}`$ of all parameters sum to the printed $`p_{\rm eff}`$. With restraints off every $`\Gamma_{ii}`$ and $`\gamma_i`$ is one. Every $`\gamma_i`$ lies between zero and one. |
| F | **Urea reruns on the Mac** with steps C to E: the $`K = 4`$ correlated model first, then per wavefunction as in the paper. | New Table 6: refined elements with esd and $`\Gamma_{ii}`$; null vectors and $`G`$ for the supplement. Hydrogen ADPs against neutron. $`T`$, $`L`$, $`S`$ against Table 8 of Capelli et al. (2000). |
| G | **Molecular Einstein model** (paper Section 2.7) on the same machinery. | To be planned when F is done. |

**Where the code goes.** All in `foofiles/crystal.foo` beside the routines named above, plus one
keyword in `types.foo` and its reader. Rough sizes: A 80 lines, B 120, C 60, E 40.

**Building and testing.** Debug build in the `tls-keep-null-space` worktree with the quick urea job
for the edit loop, then a release build and `ctest -L short` before any merge. No build is started
without Dylan's word, and only one process writes that tree.

### 12.4 Decisions wanted from Dylan

1. **The keyword.** Proposed: `tls_null_space=` with values `minimum_norm` (today's behaviour, the
   default, so present results and tests do not change) and `fixed_elements`.
2. **The order of trust.** The segment order and the frequency rule are a proposal, to be agreed
   with Hans-Beat. The code takes the ranking as a list, so changing the rule later is cheap.
3. **Restraint on the refined cross terms** (step D): none, or toward $`\rho^0_{pq}`$. Proposed: run both
   on urea and decide from the Hamilton test.
4. **The force-constant file.** Step B needs a reader for the unprojected block of the cluster.
   To check first: what the present Hessian reader accepts, and whether `fcm_cluster7_mm2.txt` can
   go through it.
5. **Elementary null vectors when $`d`$ is large.** They are found by enumeration, which is cheap for
   urea. Proposed: enumerate within each symmetry species, and above a size limit print only $`G`$.

### 12.5 What was built for steps A and B, and what was found

Written in `foofiles/crystal.foo`, uncommitted. All new output is printed only with
`show_tls_null_space= TRUE` in the diffraction data; the refinement is unchanged.

**Differences from the plan above.**

- **The independent elements come from the site symmetry of $`\Sigma`$ itself**, not from
  `make_TLS_jacobian_columns`. Requiring only that the ADPs have the site symmetry is too weak: every
  undetermined direction passes that test, including ones the symmetry forbids. The condition used
  is $`\Sigma = D_g \Sigma D_g^{\rm T}`$ for every site operation $`g`$, with
  $`D_g = \mathrm{diag}(R, \det(R)R, D^Q)`$, where $`R`$ is the rotation, the second block acts on the
  libration (an axial vector), and $`D^Q`$ carries each soft mode with the atoms. The paper's
  Appendix A gives this.
- **Elementary null vectors are printed only when there are 12 or fewer.** Urea with four soft
  modes and correlations has 83 or 84, because any four of nine out-of-plane elements can be the
  fixed ones. A compact basis is printed instead: each fixed element with the changes of the
  refined ones that leave every ADP as it was (the matrix $`G`$ of eq. 12.2). Decision 5 is settled
  this way, and the paper no longer mentions elementary vectors.
- **The check for step A with TLS alone was wrong.** For urea on its mm2 site the eight independent
  rigid-body elements are all determined ($`d = 0`$); the trace of $`S`$ is already removed by the
  symmetry. The $`(S_{11},S_{22},S_{33})`$ vector appears only for a body on a general site.
- **Decision 4 is settled.** `force_constants=` already reads an unprojected block, and
  `set_crystal_U_high` passes it to the crystal. No new reader is needed.
- **No calculated $`\Sigma`$ is made when a mode is below 1 cm⁻¹ or imaginary**, which is the case
  for an isolated-molecule Hessian. The output says so. This replaces the first check of step B.

**Results, urea.**

| job | build | $`n`$ | $`r`$ | $`d`$ | GoF | reference GoF |
|---|---|---|---|---|---|---|
| `tests/long/urea_rhf_STO-3G_HAR_TLS` | debug | 8 | 8 | 0 | 7.1801 | 7.1801 |
| `tests/long/urea_rhf_STO-3G_HAR_TLS_soft_mode_correlations` | debug | 18 | 14 | 4 | 7.0894 | 7.0894 |
| `2026-12-11_urea_periodic_modes/jobs/b3lyp_tz_blk_co4` | release | 18 | 14 | 4 | 2.0776 | 2.0776 (earlier run) |

In the third job the force constants hold the molecule in its surroundings: 24 real frequencies,
the lowest six at 54, 75, 94, 102, 179 and 207 cm⁻¹. The calculated amplitudes of the two stiffest
soft modes (192.4 and 190.5 au) agree with the harmonic values of the projected modes (191.5 and
190.1 au), as they should for modes that barely mix with the rigid motions. The calculated and
refined values differ most for $`a_3`$, $`a_4`$ and the coupling of mode 2 with $`\lambda_2`$
(139.7 calculated, 0.7 refined), which are among the elements the ADPs do not determine alone.

**Not yet checked.** The calculated $`\Sigma`$ against the outside script `sigma0.py` on the same
block (the script's stored output is for a different Hessian). The eigenvalues of the calculated
$`\Sigma`$ are not printed.

### 12.6 Step C as built, and its check

Keyword `tls_null_space=` in the diffraction data: `minimum_norm` (default, nothing changes) or
`fixed_elements`. With `fixed_elements` the TLS parameters are the refined independent elements of
$`\Sigma`$ in the inertial axes, and $`\Sigma = Q p + s^{\rm fix}`$, where $`s^{\rm fix}`$
(`.TLS_sigma_fixed`) holds the fixed elements at their calculated values. Its ADPs are added to
`U_high` as the fixed part of the ADP rows. Routines: `make_TLS_calculated_elements`,
`make_TLS_trust_order`, `make_TLS_fixed_element_basis`, `TLS_fixed_U`. The Jacobian is first built
before the force constants are passed to the crystal; at that call the old basis is used, and
`set_crystal_U_high` stops the job if `fixed_elements` is asked for without usable force constants.

**Order of trust as coded** (a proposal, to be agreed): rigid elements least, then coupling, then
internal; within each by $`(\bar\omega_p\bar\omega_q)^{1/2}`$. To change it, edit
`make_TLS_trust_order` only.

**Check, urea `b3lyp_tz_blk_co4`, release build.** Fixed elements chosen: $`a_1`$, $`a_2`$ and
the couplings of mode 1 with $`\lambda_1`$ and of mode 2 with $`\lambda_2`$.

| run | restraints | GoF | $`p_{\rm eff}`$ | directions held at 0 |
|---|---|---|---|---|
| minimum norm | default | 2.0776 | 21.31 | 0 |
| fixed elements | default | 2.0806 | 20.31 | 2 |
| minimum norm | off | 2.0760 | 23.00 | not used |
| fixed elements | off | 2.0760 | 23.00 | not used |

"Off" is `use_positive_tls_sigma= FALSE` with both restraint widths at $`10^6`$. The two unrestrained
runs agree, as they must: the two parameter sets span the same ADPs. With the default restraints
the fixed-element run needs two directions of $`\Sigma`$ held at zero, and $`a_3`$ refines to 2.0 au
against 192 calculated: the in-plane block ($`a_3`$, $`a_4`$ and their couplings) is poorly
determined by the data even though the ADPs determine it in principle. That is a matter for the
resolution output (step E) and the restraints (step D), not for the fixed elements.

### 12.7 Output added after step C, and the setting `tls_null_space= calculated`

Built and run on urea (`b3lyp_tz_blk_co4`, K = 4 with correlations), not yet in a ctest job.

- `put_TLS_independent_elements`: every independent element in the principal axes of inertia, with
  its calculated value, refined value and esd. The axes are printed first.
- `put_TLS_resolution` (step E): the trace of the resolution matrix equals the effective number of
  parameters (19.3139 with fixed elements, 20.3133 smallest norm, 22.0000 with the restraints off).
- `put_TLS_effective_modes`: the modes and frequencies that the refined covariance implies. This is
  the inverse GF step (Cyvin's equation for mean amplitudes). Lowest frequency first, largest
  component positive.
- `tls_null_space= calculated` (`make_TLS_calculated_null_part`): the part of the covariance that no
  ADP sees is that of the calculated covariance, so no elements are chosen and the order of trust is
  not used. Closeness is measured with each element scaled by the length of its column of the
  Jacobian.

| check | result |
|---|---|
| restraints off: GoF of `calculated` against the other two settings | 2.0760 in all three; effective parameters 23.0 |
| restraints off: in-plane elements against smallest norm | the same |
| default restraints: GoF | 2.0778 (smallest norm 2.0776, fixed elements 2.0806) |
| directions of the covariance held at zero | 0 (fixed elements: 2) |
| effective modes /cm^-1 | 58, 61, 63, 96, 117, 141, 296, 374, 1552, and one of amplitude 0.022; none negative |

Not checked: the projection itself against an outside calculation.

Dylan's view (2026-12-25): the covariance is a derived quantity; the force constants are the
quantities to report and to compare with calculation, as in spectroscopy. Next: print the refined
force constants beside the calculated ones; then decide whether to refine the force constants
themselves, with closeness to the calculation measured there.

## 13. Effective force constants: the model restrained to the calculated force constants

Asked for by Dylan on 2026-12-25. His point: the covariance $`\Sigma`$ of the coordinates is a
derived quantity. It depends on the temperature and on the force constants. In spectroscopy the
quantities reported, and compared with calculation, are the force constants. He is "more comfortable
working with the (effective) force constants as quantities that are restrained to the input" force
constant matrix. The theory is written in the paper (Section "Effective force constants"); this
section is the plan for the code and the record of what was built.

### 13.1 The equations

The coordinates are $`v = (t, \lambda, Q_1 \ldots Q_K)`$; atom $`A`$ moves by $`B_A v`$. All
quantities are in atomic units.

```math
G = \sum_A m_A B_A^T B_A \qquad (13.1)
```

is the mass matrix of the coordinates (the inverse of Wilson's G matrix). With effective force
constants $`F`$, the normal modes $`L`$ and squared frequencies $`\Lambda`$ obey

```math
F L = G L \Lambda , \qquad L^T G L = 1 \qquad (13.2)
```

and the covariance is

```math
\Sigma = L \Delta L^T , \qquad \Delta_k = \frac{1}{2\omega_k}\coth\frac{\omega_k}{2kT} \qquad (13.3)
```

so that $`\Sigma G L = L \Delta`$, which is Cyvin's secular equation for mean-square amplitudes.
With $`a(x)`$ the amplitude (13.3) as a function of $`x = \omega^2`$, and $`g`$ its inverse,

```math
F = G^{1/2}\, g\!\left(G^{1/2} \Sigma\, G^{1/2}\right) G^{1/2} \qquad (13.4)
```

where $`g`$ acts on the eigenvalues. The calculated force constants are $`F^0 = F(\Sigma^0)`$, with
$`\Sigma^0`$ the calculated covariance of section 12. The deviation of $`F`$ from $`F^0`$ is
measured in the normal modes $`L_0`$, $`\Lambda_0`$ of $`F^0`$:

```math
E = \Lambda_0^{-1/2} L_0^T (F - F^0) L_0 \Lambda_0^{-1/2} \qquad (13.5)
```

$`E`$ has no units. A diagonal element is the relative change of a squared frequency. The function
minimised is

```math
\chi^2 + \mathrm{tr}\,(E^2) / s^2 \qquad (13.6)
```

with $`s`$ the relative uncertainty allowed to the calculated force constants.

The derivative needed is that of a matrix function. With $`A = G^{1/2}\Sigma G^{1/2} = Y a Y^T`$,

```math
d\,g(A) = Y \left[ (Y^T dA\, Y) \circ K \right] Y^T , \qquad
K_{jk} = \frac{g(a_j) - g(a_k)}{a_j - a_k} , \quad K_{jj} = g'(a_j) \qquad (13.7)
```

where $`\circ`$ is the element-by-element product.

### 13.2 Design decisions

- **The refined parameters stay as they are**: the part of $`\Sigma`$ that the ADPs determine. At one
  temperature $`\Sigma`$ and $`F`$ determine each other, so minimising (13.6) over $`\Sigma`$ is
  the same refinement as minimising it over $`F`$. The ADPs stay linear in the parameters, and the
  least-squares code is not changed.
- **The restraint is not linear**, so its rows are made again in every cycle from (13.7), by the
  route `set_TLS_restraints` already uses for the positivity restraint.
- **The undetermined part of $`\Sigma`$** changes no ADP, so it cannot be a least-squares
  parameter (the parameters are recovered from the ADPs in each cycle). It is kept in
  `.TLS_sigma_fixed` and in every cycle is set to the value that minimises $`\mathrm{tr}(E^2)`$ for
  the current determined part. Its effect on the restraint of the refined parameters is removed by
  projection, so the weights and the covariance are those of the full problem.
- **Where $`g`$ is not defined.** $`g(a)`$ exists only for $`a > 0`$. Below the amplitude of a
  4000 cm$`^{-1}`$ oscillator it is continued as a straight line with the slope it has there, so a
  very small or negative amplitude is still pushed back.
- **The other restraints** (soft-mode amplitude, cross terms toward zero, positivity) are not
  applied in this mode: the one restraint replaces them.
- **Internal coordinates.** The soft-mode coordinates are normal coordinates of the isolated
  molecule. To give their force constants in valence coordinates needs only Wilson's B matrix, as
  long as the calculation is at a stationary geometry. Derivatives of B are needed when it is not
  (Allen and Császár 1993), and for the second-order effects of curved motion. Neither is done here.

### 13.3 Steps, each with its check

| step | what | check |
|---|---|---|
| F1 | `make_TLS_force_constants`: (13.4) and (13.7) | $`\Sigma \to F \to \Sigma`$ returns the input; (13.7) against finite differences |
| F2 | `put_TLS_force_constants`: independent elements of $`F`$ in the axes of inertia, calculated, refined, esd, and a frequency for each diagonal element | $`F^0`$ from $`\Sigma^0`$ has the frequencies of the effective modes of $`\Sigma^0`$ |
| F3 | keywords `tls_null_space= force_constants` and `force_constant_restraint=` ($`s`$); rows of the restraint in `set_TLS_restraints`; the undetermined part updated each cycle | $`s`$ very large: GoF equals that of the unrestrained fit, 2.0760; $`s`$ very small: $`\Sigma \to \Sigma^0`$ |
| F4 | urea runs at several $`s`$; results into the paper | GoF, effective parameters, no negative amplitude |

Literature and codes looked at: Cyvin's secular equations (Spectrochim. Acta 1959; book 1968);
Allen and Császár, J. Chem. Phys. 98, 2983 (1993) and Allen, Császár, Szalay and Mills, Mol. Phys. 89,
1213 (1996), both in `~/Dropbox/manuscripts`. Allen's program INTDER is not distributed openly; a
Python port is at github.com/ntBre/intder. Bürgi and Capelli (2000) refine frequencies and
eigenvectors, which are $`\Lambda`$ and $`L`$ of (13.2): their model is this one, fitted at several
temperatures.

### 13.4 What was built, and what was found (2026-12-25)

All of 13.3 is coded in `crystal.foo`, uncommitted, and built in the `release` tree. New routines:
`make_TLS_mass_roots`, `amplitude_force_constant`, `make_TLS_force_constants`,
`make_TLS_force_deviation`, `TLS_force_derivative_error`, `make_pseudo_inverse_of_AtA`,
`make_TLS_force_restraint`, `put_TLS_force_constants`. New components: `.TLS_null_basis`,
`.TLS_null_response`, and `force_constant_restraint` (default 0.5) in the diffraction data. The
runs are kept in `~/tonto-runs/2026-12-25_urea_force_constants`.

| check | result |
|---|---|
| (13.7) against central differences, printed in every run | agrees to 4 x 10^-9 |
| $`s = 1000`$: GoF against the unrestrained 2.0760 | 2.0762 |
| $`s = 0.02`$: $`\Sigma \to \Sigma^0`$ | **not shown**: the run stopped unconverged (largest shift 1.5 esd), GoF 2.171 |
| the two small TLS test jobs, default settings, against their references | GoF 7.1801 and 7.0894, the same |
| convergence | $`s`$ = 0.1, 0.5, 1000 converged; $`s = 2`$ stopped at a largest shift of 0.016 esd (tolerance 0.01) |

Urea, by $`s`$:

| $`s`$ | GoF | effective parameters | tr(E^2) | six external modes /cm^-1 |
|---|---|---|---|---|
| 0.1 | 2.0877 | 19.0 | 1.73 | 60.3, 60.5, 62.8, 95.0, 114.0, 138.9 |
| 0.5 | 2.0812 | 20.6 | 2.45 | 60.8, 61.3, 62.4, 93.1, 112.6, 137.9 |
| 2 | 2.0795 | 21.0 | 8.77 | 60.9, 61.3, 62.4, 93.6, 112.5, 129.7 |
| 1000 | 2.0762 | 21.8 | 5.8 x 10^5 | in-plane bends have negative amplitudes |

Species of the six at $`s = 0.5`$, in the order given: B2 translation, A2 libration about C=O, B1
translation, A1 translation, B1 libration, B2 libration. Capelli et al. (2000), neutron, three
temperatures: in-plane 61.2(7), 103(3), 136(5); out-of-plane 63.6(6), 60.1(9), 150(6) (their model
w1) or 90(11), 54(2), 101(2) (w2). The cluster force constants give 54, 75, 94, 102, 180, 207.

Other findings at $`s = 0.5`$: the in-plane bend amplitudes are 168(66) and 181(71) against the
calculated 192 and 190 (2(178) with the old restraints); the symmetric wag is 632(58) against 310,
its mode at 279 cm^-1 against 531 calculated; the libration about C=O is 53.2(17) deg^2 (neutron
48.9(10), calculated 66.7).

Still open:

- The mode frequencies now have esds, to first order from the covariance of $`\Sigma`$ with the
  restraint included. At $`s = 0.5`$: 60.8(10), 61.3(10), 62.4(6), 93.1(29), 112.6(25), 138(18), and
  the symmetric wag 279(13) cm^-1.
- The run with `tls_null_space= calculated` and default restraints also stops unconverged (largest
  shift 0.18 esd). Not looked into.
- $`F^0`$ is made from $`\Sigma^0`$ as it comes; its small part that the site symmetry forbids is
  not removed.
- One $`s`$ for all elements. The translations refine softer than calculated (66 and 73 against 104
  and 105 cm^-1), as expected for a cluster with fixed neighbours.
- `TLS_force_derivative_error` is called on every output; drop it or move it to a test once a ctest
  job covers this mode.
- No ctest job yet; `ctest -L short` not run; nothing committed.
- User documentation of `tls_null_space=`, `force_constant_restraint=` and `show_tls_null_space=`
  in `REPORT_ON_MODE_FITTING.md`.
- Valence coordinates for the soft modes (Wilson's B matrix); several temperatures with one $`F`$.

## 14. Symmetry species of the modes, found automatically

Dylan, 2026-12-25: the species labels of the modes in the paper were assigned by hand. Tonto has
a point group object with character tables. Use it to label the modes, and to say how the force
constants fall into blocks, one per species.

### 14.1 The equations

The site group of the body is the set of rotations $`R_g`$ of the space group that, about the
origin of the body, take every atom to an atom of the same element. Tonto already has their
action $`D_g`$ on the coordinates $`v = (t, \lambda, Q_1 \ldots Q_K)`$
(`make_TLS_site_operations`). $`D_g`$ leaves the mass matrix $`G`$, $`\Sigma`$ and $`F`$
unchanged.

A mode is a column $`y_j`$ of the eigenvectors of $`G^{1/2} \Sigma G^{1/2}`$. Its character
under operation $`g`$, summed over a set of modes of equal amplitude, is

```math
\chi(g) = \sum_j y_j^T \, G^{1/2} D_g \, G^{-1/2} \, y_j \qquad (14.1)
```

With $`\chi^{\Gamma}(g)`$ the characters of species $`\Gamma`$ from the point group object and
$`h`$ the order of the group, the set holds species $`\Gamma`$

```math
n_\Gamma = \sum_g \chi(g) \chi^{\Gamma}(g) \Big/ \sum_g \chi^{\Gamma}(g)^2 \qquad (14.2)
```

times. With $`\chi(g) = \mathrm{tr}\, D_g`$ the same formula gives the number of coordinates of
each species, which is the size of each block of $`F`$.

### 14.2 From the site operations to Tonto's point group

No translation table from Hermann–Mauguin site symbols. The point group object makes its
3 x 3 matrices in its own axes (main axis z, the first mirror plane xz, the first two-fold axis
x). For each of the 32 crystallographic point groups of the right order, look for axes x, y, z
of the body in which the set of $`R_g`$ is the set of the object's matrices. The candidates for
the axes are the axes of the operations themselves and the axes of inertia. The first group and
frame that fit are taken, and each $`R_g`$ is then one element of the object.

Where the group allows more than one frame (which mirror of $`C_{2v}`$ is xz, which axis of
$`D_2`$ is z) x is the allowed axis of inertia with the largest moment, and z the next. For a planar $`C_{2v}`$ body this puts x normal to the plane, which is Mulliken's
convention. The frame and the characters of every operation are printed, so the convention can
be read from the output.

### 14.3 Steps, each with its check

| step | what | check |
|---|---|---|
| S1 | `POINTGROUP`: find the frame and the map of operations for given rotations; species of a set of characters | urea gives $`C_{2v}`$, z along C=O |
| S2 | `CRYSTAL`: the site group of the TLS body; species of the coordinates, of the calculated modes, of the refined modes, of the effective modes | coordinates $`2A_1 + 2A_2 + 3B_1 + 3B_2`$, as in the hand-made table of the paper (elements 3 + 3 + 6 + 6 = 18) |
| S3 | print them in the force-constant and effective-mode output | the six external modes come out B2, A2, B1, A1, B1, B2, as assigned by hand; GoF unchanged |

Not in this step: labels for the 3N normal modes of the molecule printed by `put_normal_modes`
(the molecule there has no crystal site), and solving $`F`$ block by block.

### 14.4 What was built, and what was found (2026-12-25)

Built, uncommitted, in `foofiles/pointgroup.foo` and `foofiles/crystal.foo`:

- `POINTGROUP`: `find_frame_for` (the axes and the map of operations) and `species_of` (equation
  14.2).
- `CRYSTAL`: `make_TLS_site_group`, `TLS_operation_name`, `make_TLS_coordinate_species`,
  `make_TLS_mode_species` (equation 14.1) and `put_TLS_site_symmetry`.
- Output: the site group, its axes, its operations with the characters, and the species of the
  coordinates, printed with the determinable combinations; a species column in the table of
  independent elements of $`\Sigma`$, in the table of force constants, in the table of
  calculated and refined mode frequencies, and a species table with the effective modes.

Checks, on urea with `tls_null_space= force_constants`, $`s = 0.5`$
(`~/tonto-runs/2026-12-25_urea_force_constants/sym_0.5`):

| check | result |
|---|---|
| site group | $`C_{2v}`$; z along inertial axis 2 (C=O), x along axis 3 (normal to the molecule) |
| coordinates | $`2A_1 + 2A_2 + 3B_1 + 3B_2`$, as expected |
| six external refined modes | B2, A2, B1, A1, B1, B2, as assigned by hand |
| any mode without a label | none |
| fit | GoF^2(N_p=1) 64.9530 before and after |

Not checked: any group other than $`C_{2v}`$, and so no degenerate species.

By species, calculated to refined, in cm^-1:

| species | calculated | refined |
|---|---|---|
| A1 | 94.3, 574.6 | 93.1(29), 661(246) |
| A2 | 54.5, 586.8 | 61.3(10), 584.6(8) |
| B1 | 75.2, 180.1, 531.4 | 62.4(6), 112.6(25), 279(13) |
| B2 | 101.8, 207.3, 578.8 | 60.8(10), 138(18), 657(246) |

All three B1 modes (out of plane, symmetric to the plane through C=O) refine well below the
calculation; the A1 and A2 blocks hardly move.

## 15. What the data determine of the force constants and frequencies

Section 12 gives the fraction that the data determine of each refined parameter ($`\Gamma_{ii}`$) and
of each combination of parameters ($`\gamma_i`$). With `tls_null_space= force_constants` the reported
quantities are force constants and frequencies, which are functions of the parameters. This section
gives the same fraction for any such quantity.

### 15.1 The definition

Let $`\mathbf{s}`$ hold the $`n`$ independent elements of $`\Sigma`$ that the site symmetry allows
(18 for urea), $`A`$ be the normal matrix of the data for them (positions and scale eliminated; its
rank is the number of determinable combinations, 14), and $`R`$ the normal matrix of the restraint,
$`R = D^T D/s^2`$ with $`D = \partial\mathbf{e}/\partial\mathbf{s}`$, $`\mathbf{e}`$ holding the
elements of $`E`$ (§13). $`R`$ has full rank. The covariance of $`\mathbf{s}`$ after the refinement
is $`(A+R)^{-1}`$; with the restraint alone it would be $`R^{-1}`$. For a quantity $`q`$ with
derivative $`\mathbf{c} = \partial q/\partial\mathbf{s}`$,

```math
\gamma(q) = 1 - \frac{\mathbf{c}^T (A+R)^{-1}\,\mathbf{c}}{\mathbf{c}^T R^{-1}\,\mathbf{c}} . \qquad (15.1)
```

It is one less the variance of $`q`$ over the variance the calculated force constants alone would
leave it. It lies between zero and one, does not depend on units, is zero for a quantity made only
of what no ADP sees, and for the combination $`y_i`$ of eq. (12.4) it is $`\gamma_i`$. Summed over
any $`n`$ quantities whose derivatives are orthonormal in the metric $`R^{-1}`$ it gives
$`\mathrm{tr}\,[(A+R)^{-1}A]`$, the effective number of parameters of the motion.

**The covariance of the part no ADP sees.** Tonto's parameters are the 14 determinable
combinations $`\mathbf{p}`$; the unseen part $`\mathbf{c}_u`$ (4 numbers) is set to the value that
makes $`\mathrm{tr}\,(E^2)`$ least, $`\mathbf{c}_u = W\mathbf{p} + \mathrm{const}`$. With
$`D_u`$ the columns of $`D`$ for the unseen part, the full covariance is

```math
\mathrm{cov}(\mathbf{s}) = B\,C_{pp}\,B^T + s^2\,N\,(D_u^T D_u)^{-1} N^T , \qquad (15.2)
```

$`B`$ being $`\Sigma`$ per unit parameter with the unseen part following, $`C_{pp}`$ the covariance
of the parameters and $`N`$ the basis of the unseen part. Until this section the second term was
left out, so the esds of quantities that contain unseen elements (the out-of-plane B1 and A2 force
constants and frequencies of urea) were too small.

### 15.2 Steps, each with its check

| step | what | check |
|---|---|---|
| S1 | Keep the second term of (15.2) in `.TLS_null_covariance` (`make_TLS_force_restraint`); add it, times GoF², to the covariance of $`\Sigma`$ in `put_TLS_results`. | Fit unchanged (GoF to the printed digit). Esds of in-plane quantities unchanged; those of out-of-plane ones larger. |
| S2 | `make_TLS_force_prior`: $`R^{-1}`$ in the allowed space. `TLS_data_share`: eq. (15.1), with the covariance divided by GoF². | Every fraction between 0 and 1. |
| S3 | `put_TLS_force_constants`: a column "Data" for each force constant and each refined frequency; a new table of $`E_{kk}`$, its esd and its fraction for each calculated mode; the sum of the fractions computed from $`\Sigma`$, beside the trace of $`\Gamma`$ over Tonto's motion parameters. | The two sums agree. |

### 15.3 What was built, and what was found (2026-12-25)

Built in the `tls-keep-null-space` test tree (uncommitted): `TLS_null_covariance` in `types.foo`;
`make_TLS_force_prior` and `TLS_data_share` in `crystal.foo`; the "Data" columns and the table of
$`E_{kk}`$ in `put_TLS_force_constants`. Urea, $`K = 4`$ with correlations, runs in
`~/tonto-runs/2026-12-25_urea_force_constants/share_0.1`, `share_0.5`, `share_2.0`.

Checks:

- Fit unchanged: GoF($`N_p = 1`$) 8.0474, 8.0593, 8.0531 for $`s`$ = 0.1, 0.5, 2, as before (pass).
- The sum of the fractions from $`\Sigma`$ equals the trace of $`\Gamma`$ over Tonto's motion
  parameters: 9.9798, 11.5821, 12.0000, both ways (pass).
- Every fraction lies between 0 and 1 (pass).
- Esds of in-plane frequencies unchanged (60.8(10), 93.1(29), 138(18) at $`s = 0.5`$); those of the
  out-of-plane ones larger: 61.3(10) → 61.3(89), 62.4(6) → 62.4(29), 112.6(25) → 113(44),
  279(13) → 279(178), 584.6(8) → 585(306).

Found, at $`s = 0.5`$, for the calculated modes ($`E_{kk}`$, fraction from the data):

| species | calculated /cm⁻¹ | $`E_{kk}`$ | data |
|---|---|---|---|
| A2 | 54.5 | 0.27(37) | 0.88 |
| B1 | 75.2 | 0.04(81) | 0.40 |
| A1 | 94.3 | 0.11(13) | 0.98 |
| B2 | 101.8 | −0.63(4) | 1.00 |
| B1 | 180.1 | −0.55(11) | 0.99 |
| B2 | 207.3 | −0.49(21) | 0.96 |
| B1 | 531.4 | −0.74(32) | 0.90 |
| A1 | 574.6 | 0.32(99) | 0.10 |
| B2 | 578.8 | 0.28(96) | 0.15 |
| A2 | 586.8 | −0.01(104) | 0.00 |

- The esds of the out-of-plane frequencies are proportional to $`s`$ (A2 61: 1.9, 8.9, 35; B1 113:
  10, 44, 176 for $`s`$ = 0.1, 0.5, 2) although the values hardly move. The unseen part takes the
  value that makes $`\mathrm{tr}\,(E^2)`$ least whatever $`s`$ is, so a value that does not change
  with $`s`$ is not thereby determined by the data.
- The softening of the symmetric wag (531 → 279 cm⁻¹) is $`-0.74(32)`$ at $`s = 0.5`$: no longer
  established. The softening of the calculated modes at 102, 180 and 207 cm⁻¹ is.
- Tonto's `.xray_data.GoF2` is 4.33 (GoF 2.08), not the $`N_p = 1`$ value printed as 8.06.

Open: the part of an esd that comes from $`s`$ is multiplied by the GoF like the rest; whether it
should be is undecided. The fraction is not yet printed for the elements of $`\Sigma`$. The paper's
other numbers from these runs ($`a_2`$, $`a_1`$, the C=O libration) were updated; Table 6 and the
abstract were not touched.

### 15.4 Frequencies in cm⁻¹, the meaning of $`s`$, and an estimate of it (2026-12-26)

Dylan asked for the uncertainties in frequency units, not as $`E_{kk}`$. The table of the calculated
modes in `put_TLS_force_constants` now also prints the frequency of each calculated mode in the
refined force constants, $`\omega_k^0\sqrt{1+E_{kk}}`$, with its esd to first order,
$`\omega_k^0\,\sigma(E_{kk})/(2\sqrt{1+E_{kk}})`$, and the routine prints $`s`$ multiplied by the GoF.
Runs: `share_0.1`, `share_0.5`, `share_2.0` rerun, and a new `share_0.25`, in
`~/tonto-runs/2026-12-25_urea_force_constants`. The fits are unchanged.

**The meaning of $`s`$ (decided with Dylan).** Every esd is multiplied by the GoF. For the restraint
this is the assumption that the stated $`s`$ is too small by the same factor as the uncertainties of
the data, and that the GoF estimates that factor. The relative uncertainty of the calculated force
constants is then $`s\times`$GoF: 0.21, 1.04 and 4.16 for $`s`$ = 0.1, 0.5 and 2. The code is not
changed; the paper says this.

**An estimate of $`s`$ from the fit.** Treat $`s`$ as an unknown variance of the deviations, and
choose it to make the data most probable (the "evidence" of MacKay, Neural Computation 4, 415,
1992; the same as restricted maximum likelihood for a variance component). The condition is

```math
\mathrm{tr}\,(\mathbf{E}^2) = (s\,\mathrm{GoF})^2\,\sum\gamma , \qquad (15.3)
```

where $`\sum\gamma`$ is the sum of the data's fractions over the 18 independent elements. An
element the data determine moves from its calculated value by about $`s`$; one they do not
determine stays at the calculated value and adds nothing. In the simplest case, one parameter
with prior variance $`s^2`$ and one observation of variance $`\sigma^2`$, the estimate is
$`\gamma y`$ with $`\gamma = s^2/(s^2+\sigma^2)`$ and its mean square is $`\gamma s^2`$.

A first version of this section, and of the paper's red note, had $`18-\sum\gamma`$ in place of
$`\sum\gamma`$. That was an error; corrected 2026-12-26.

| $`s`$ | $`s\times`$GoF used | $`\mathrm{tr}\,(\mathbf{E}^2)`$ | $`\sum\gamma`$ | $`s\times`$GoF from (15.3) |
|---|---|---|---|---|
| 0.1 | 0.209 | 1.7280 | 9.980 | 0.416 |
| 0.25 | 0.521 | 2.0152 | 11.055 | 0.427 |
| 0.5 | 1.041 | 2.4542 | 11.582 | 0.460 |
| 2 | 4.159 | 8.7748 | 12.000 | 0.855 |

The consistent value is $`s\times`$GoF of about 0.42, which is $`s`$ of about 0.20; no run has
been made there. The estimate rests on about eleven terms, so $`s`$ is uncertain by about a fifth
even if the assumptions hold. They do not hold well: the deviations of the external modes are all
of one sign (the cluster is too stiff), which is a bias and not a random error. This is one $`s`$
for all elements. The external modes move by about half their squared frequency and the internal
ones hardly at all, so two values of $`s`$ are wanted (Dylan agrees); how to choose them is open.
Equation (15.3) can be applied to each group separately. Not coded, and not justified in the paper.

### 15.5 Two sigmas, a new data fraction, and the recast paper (2026-12-26)

**Two sigmas.** `force_constant_sigma_ext=` and `force_constant_sigma_int=` give external and
internal motion their own relative sigma; `force_constant_restraint=` sets both. Calculated mode
$`k`$ has $`\sigma_k = \sigma_\mathrm{ext}^{x_k}\sigma_\mathrm{int}^{1-x_k}`$, with $`x_k`$ the
fraction of the mode that is rigid-body motion (the sum of the squares of its six rigid-body
components in mass-weighted coordinates), and the element between modes $`k`$ and $`l`$ has
$`\sqrt{\sigma_k\sigma_l}`$ (`make_TLS_force_sigmas`, `make_TLS_force_misfit`).

**The data fraction was redefined.** Dylan pointed out that the share of 15.1 can be near one for a
quantity whose esd is still proportional to the sigma: it measures how far the data improved on the
calculation, not what sets the esd. The fraction now printed (`TLS_data_fraction`) is the part of
the variance that comes from the data's errors. With $`\mathbf{C}=(\mathbf{A}+\mathbf{R})^{-1}`$,

```math
\gamma(q) = \frac{\mathbf{c}^T\mathbf{C}\mathbf{A}\mathbf{C}\,\mathbf{c}}{\mathbf{c}^T\mathbf{C}\,\mathbf{c}} = 1 - \frac{\mathrm{d}\ln\sigma(q)}{\mathrm{d}\ln\sigma_0} , \qquad (15.4)
```

$`\sigma_0`$ being a common factor of the sigmas. The two definitions agree for the combinations
$`y_i`$, so the sum over the independent elements (the effective number of parameters) is
unchanged. The old share is kept only for that sum and for the estimate of sigma by group.

**Notation in the paper.** $`\mathbf{E}`$ and $`s`$ are gone. $`\tilde{\mathbf{F}} =
\mathbf{L}_0^T\mathbf{F}\mathbf{L}_0`$ is the refined force constants in the calculated normal
coordinates, $`\tilde\omega_k^2`$ its diagonal elements, and the sigmas are $`\sigma_\mathrm{ext}`$
and $`\sigma_\mathrm{int}`$. The code still calls the relative deviation E.

**A fault found and fixed.** `make_pseudo_inverse_of_AtA` dropped directions below $`10^{-10}`$ of
the largest eigenvalue without scaling the columns first. The undetermined elements of
$`\Sigma`$ are in different units, so a real direction could sit at the cut-off, and the urea
refinement with both sigmas exactly 0.5 diverged while 0.50001 converged. The columns are now
scaled to length one first.

**A fault not fixed.** With $`\sigma_\mathrm{int}`$ = 0.1 a refinement started from free ADPs
diverges in its first cycle for $`\sigma_\mathrm{ext}`$ = 0.25 and 0.5 (it converges for 1 and 2).
The likely cause is the start: a soft-mode amplitude near zero gives a very large force constant
(`amplitude_force_constant` extends below the amplitude of a 4000 cm⁻¹ oscillator by a straight
line), and a tight sigma then drives the first step too far. Not confirmed by a trace. The
work-round used is to refine in sequence in one job, each `HAR_refinement` after a change of
`force_constant_sigma_ext=` starting from the last result.

**Runs** (`~/tonto-runs/2026-12-26_urea_two_sigmas`): `staged_int_0.1` (external 1, 0.5, 0.25 in
sequence), `staged_to_0.5` (1, 0.5), `ext_1.0_int_0.1`, `ext_2.0_int_0.1`, `ext_0.5_int_0.5`
(equal sigmas: reproduces `share_0.5`, GoF 2.0812, effective number 11.5821), and `cmp/` (the
hydrogen ADPs against neutron).

| $`\sigma_\mathrm{ext}`$ | GoF | sum of fractions | implied $`\sigma\times`$GoF, external | hydrogen $`\eta_r`$ (H1, H3) |
|---|---|---|---|---|
| 0.25 | 2.0844 | 10.61 | 0.39 | 7.66, 3.37 |
| 0.5 | 2.0835 | 10.98 | 0.41 | 7.43, 3.41 |
| 1 | 2.0828 | 11.31 | 0.44 | 7.31, 3.48 |
| 2 | 2.0822 | 11.57 | 0.48 | 7.29, 3.59 |

What was found: the three in-plane external modes are set mainly by the data (fraction 0.54 to
0.63 at 0.5, 0.79 to 0.87 at 2); the three out-of-plane modes (0.22 or less) and all internal
modes by the calculation. The symmetric wag is at 337, 391, 441, 478 cm⁻¹ for the four values and
279 with equal sigmas of 0.5, with a fraction of 0.02: not determined by the data. Two in-plane
modes calculated at 102 and 207 cm⁻¹ are at 61 and 138 to 150 cm⁻¹ for every value.

**The paper** was recast (ShareLaTeX history label "Before recast: covariance model with inserts"
marks the version before): new title naming force constants, new abstract and introduction, the
Theory with the restraint in $`\tilde{\mathbf{F}}`$ and the fraction (15.4); the fixed-element
and closest-covariance treatments, the Restraints subsection, the molecular Einstein model and
their results moved to a Supporting Information section at the end of the same file; new results
tables `tab:sigmaelements` (replaces the old table of fixed elements), `tab:forcemodes`,
`tab:forceshare`. Not done in the paper: the five results subsections before these were not
condensed; the Discussion and Conclusions were added to, not rewritten; the density is B3LYP.
Not run: `ctest`.

### 15.6 Why the first cycle diverged, and the start now used (2026-12-26)

**Cause, measured.** A TLS refinement starts from the covariance $`\Sigma`$ that fits the ADPs of
the starting CIF. For urea those are ADPs refined freely against the X-ray data, with hydrogen
ADPs known to 0.005–0.009 Å². A temporary print of the modes of the mass-weighted starting
$`\Sigma`$ gave amplitudes, in atomic units, of −32828, −22058, −867, 708, 952, 5274, 5290, 5405,
6308 and 54009, against 188 to 5316 at convergence. Three are negative, and one of those is 98%
rigid-body motion. So the amplitudes were not near zero, as guessed in 15.5: the start is not the
covariance of any set of oscillators. A negative amplitude has no force constant; the straight
line of `amplitude_force_constant` gives it a frequency of 30 000 to 200 000 cm⁻¹, the restraint
function at the start is 3×10¹³ ($`\sigma_\mathrm{ext}=0.25`$) or 3×10¹² ($`\sigma_\mathrm{ext}=1`$),
and the first step is taken where the restraint is far from linear. With $`\sigma_\mathrm{ext}`$
of 1 or 2 the refinement recovers; with 0.25 or 0.5 the first cycle ends at GoF 241 with three
eigenvalues of the normal matrix near zero.

**Start now used.** `set_TLS_start_for_force_constants` (called from
`set_refinement_parameters`): with `tls_null_space= force_constants`, if a mode of the fitted
$`\Sigma`$ has an amplitude below that of a 4000 cm⁻¹ oscillator, the atoms are given the ADPs of
the calculated covariance and the stiff modes, and a note is printed. Coded as a test of the
cause, without a plan agreed first: to keep, change or remove on Dylan's word.

**Check.** Runs `~/tonto-runs/2026-12-26_urea_two_sigmas/start_{0.25,0.5,1.0}`, from the same
free ADPs, $`\sigma_\mathrm{int}=0.1`$: all converge in five cycles to GoF 2.0844, 2.0835 and
2.0828, the values of the staged runs of 15.5, and the table of calculated modes for 0.5 agrees
with the staged run to one unit in the last printed digit.

**Still open.** The rule fires a second time, at the start of cycle 2, with one mode below the
limit: the first cycle steps to a
$`\Sigma`$ that is again not that of oscillators, and the second cycle starts once more from the
calculated ADPs. The refinement has no step control for the restraint. `ctest` not run.

**Also on this branch.** `point-group-characters` (character tables from the operation matrices,
Burnside's method; written by a background agent, not reviewed) is merged in. Its check job
`~/tonto-runs/2026-12-25_point_group_characters/check` gives the same output with the merged
build.

### 15.7 Repairing the fitted covariance instead of replacing it: tried, worse (2026-12-26)

Dylan's suggestion: in place of the switch of 15.6, take the nearest admissible covariance to the
fitted one (Higham, Linear Algebra Appl. 103 (1988) 103, from memory: for the sum of squares of
the elements, keep the eigenvectors and raise the offending eigenvalues to the bound). Coded as
`raise_low_TLS_amplitudes`, applied to the mass-weighted $`\Sigma`$ at the start of every cycle,
in two forms. The code is not kept on the branch; the diff is described here. Runs from the free
ADPs, $`\sigma_\mathrm{int}=0.1`$, in `~/tonto-runs/2026-12-26_urea_two_sigmas/`.

| Start | Starting GoF | $`\sigma_\mathrm{ext}`$ 0.25 | 0.5 | 1 |
|---|---|---|---|---|
| fitted $`\Sigma`$, unchanged (`ext_*`) | 11.9 | diverges | diverges | 2.0828, 5 cycles |
| calculated $`\Sigma^0`$ (`start_*`, 15.6) | 34.2 | 2.0844, 5 cycles | 2.0835, 5 cycles | 2.0828, 5 cycles |
| low modes raised to the 4000 cm⁻¹ amplitude (`clip_*`) | 84.4 | 2.0844, 6 cycles | diverges | 2.0828, 5 cycles |
| low modes given their calculated amplitude (`calc_*`) | 85.3 | diverges | diverges | diverges |

**Why the repair is worse.** The fitted $`\Sigma`$ has three large negative amplitudes and one
very large positive one (54009, a mode at 19 cm⁻¹). They compensate each other in the ADPs, which
is why the unchanged start has GoF 11.9. Raising only the negative ones leaves the large positive
one uncompensated, and the ADPs are then far from the data (GoF 84–85). The nearest matrix in the
mass-weighted elements is not the nearest in the ADPs. A repair that stays near the ADPs would be
a least-squares fit to them under the condition on the amplitudes, which has no closed form
(alternating projections, Higham, IMA J. Numer. Anal. 22 (2002) 329); not tried.

**Kept:** the rule of 15.6. The second firing at cycle 2 is still there.
