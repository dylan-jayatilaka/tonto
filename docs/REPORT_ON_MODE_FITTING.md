# Fitting ADPs with rigid-body motion and internal modes

Atomic displacement parameters (ADPs) are usually refined atom by atom: six numbers per atom,
with nothing tying the atoms together. In a molecular crystal the atoms move together. The
molecule translates and librates as a whole (rigid-body motion, T, L, S), and it vibrates
internally. Each internal vibration is a normal mode of the molecule. The stiff modes (bond
stretches and bends) are well described by a calculated Hessian and need no refinement. The
soft modes (torsions, wags) are where the crystal matters.

Tonto refines the rigid-body motion directly against the structure factors, with the stiff
internal modes added from a Hessian and the amplitudes of the softest modes refined. This page
gives the equations, the keywords, where the code is, and what it gives on urea.

Units: Tonto works in atomic units (bohr, bohr², electron masses, hartree, ħ = 1) and prints
ADPs in Å², librations in degrees², and frequencies in cm⁻¹. Vectors are columns; ᵀ is the
transpose; ⟨ ⟩ is the thermal average, the average over the motion of the atoms in the crystal.


## 1. The model, from the start

### 1.1 What an ADP is

Atom $`i`$ vibrates about its mean position. Its displacement $`\mathbf{u}_i`$ is the vector from the mean
position to where it is at a given moment. The **anisotropic displacement parameter (ADP)** of
the atom is the 3 × 3 matrix of mean-square displacements

```math
U_i = \langle \mathbf{u}_i \mathbf{u}_i^{\mathsf T} \rangle . \qquad (1)
```

Its diagonal elements are the mean-square displacements along x, y and z; the off-diagonal ones
say how the motion along one axis correlates with another. U_i is symmetric, so it has six
independent elements. $`U_{\rm iso} = (U_{xx} + U_{yy} + U_{zz})/3`$ is its isotropic average.

The diffraction experiment sees $`U_i`$ through the structure factor. For a reflection with
scattering vector $`\mathbf{k}`$ ($`|\mathbf{k}| = 4\pi \sin\theta / \lambda_X`$, $`\lambda_X`$ the X-ray wavelength),
atom $`i`$ at mean position $`\mathbf{r}_i`$ scatters with its form factor $`f_i(\mathbf{k})`$ times the
**Debye–Waller factor**:

```math
F(\mathbf{k}) = \sum_i f_i(\mathbf{k})\, e^{i\mathbf{k}\cdot\mathbf{r}_i}\, e^{-\frac12 \mathbf{k}^{\mathsf T} U_i \mathbf{k}} . \qquad (2)
```

This holds when the displacement has a Gaussian distribution, true for harmonic motion.

### 1.2 Correlated motion

In a molecule the atoms do not move independently. Suppose that, at any moment, every
displacement is a linear function of a few **generalised coordinates** $`\mathbf{v} = (v_1, \dots, v_m)`$:

```math
\mathbf{u}_i = B_i \mathbf{v}, \qquad B_i \text{ a } 3\times m \text{ matrix fixed by the geometry.}
```

Putting this in (1) gives

```math
U_i = B_i \langle \mathbf{v}\mathbf{v}^{\mathsf T}\rangle B_i^{\mathsf T} = B_i\, \Sigma\, B_i^{\mathsf T}, \qquad \Sigma = \langle \mathbf{v}\mathbf{v}^{\mathsf T}\rangle . \qquad (3)
```

So the ADPs of all $`N`$ atoms ($`6N`$ numbers) follow from $`\Sigma`$, the $`m\times m`$ covariance of the
generalised coordinates ($`m(m+1)/2`$ numbers). This is the whole idea: refine $`\Sigma`$ instead of the $`U_i`$.

### 1.3 Rigid-body motion: $`\mathbf{t}`$ and $`\boldsymbol{\lambda}`$

The simplest correlated motion is the molecule moving as a rigid body, by a translation and a
rotation.

**The translation** $`\mathbf{t}`$ is a vector: every atom moves by the same $`\mathbf{t}`$.

**The rotation** is a rotation by a small angle $`\varphi`$ (in radians) about an axis through a fixed
**origin**, with unit vector $`\mathbf{n}`$ along the axis. An atom at position $`\mathbf{r}_i`$ from the
origin moves to $`R\,\mathbf{r}_i`$, where $`R`$ is the rotation matrix. For small $`\varphi`$, to first order,

```math
R\,\mathbf{r}_i = \mathbf{r}_i + \varphi\, \mathbf{n} \times \mathbf{r}_i ,
```

so the displacement is $`\varphi\,\mathbf{n}\times\mathbf{r}_i`$. Define the **rotation vector** (or
libration vector)

```math
\boldsymbol{\lambda} = \varphi\, \mathbf{n} :
```

its direction is the rotation axis, its length the angle in radians. The displacement from the
rotation is then $`\boldsymbol{\lambda}\times\mathbf{r}_i`$, linear in $`\boldsymbol{\lambda}`$.

Together, the rigid-body displacement of atom $`i`$ is

```math
\mathbf{u}_i = \mathbf{t} + \boldsymbol{\lambda} \times \mathbf{r}_i . \qquad (4)
```

The cross product is a matrix acting on $`\boldsymbol{\lambda}`$: $`\boldsymbol{\lambda}\times\mathbf{r}_i = A_i \boldsymbol{\lambda}`$ with

```math
A_i = \begin{pmatrix} 0 & z_i & -y_i \\ -z_i & 0 & x_i \\ y_i & -x_i & 0 \end{pmatrix}, \qquad \mathbf{r}_i = (x_i, y_i, z_i) \text{ from the origin.}
```

So (4) is of the form of §1.2 with six generalised coordinates $`\mathbf{v} = (\mathbf{t}, \boldsymbol{\lambda})`$ and
$`B_i = [\,1 \mid A_i\,]`$, a $`3\times 6`$ matrix ($`1`$ is the $`3\times 3`$ unit matrix).

The first-order step drops terms of order $`\varphi^2`$. These bend the paths of the atoms into arcs and
make bond lengths from a refinement appear slightly short (the libration correction); that
correction is not applied here.

### 1.4 The TLS model: T, L and S

The covariance $`\Sigma = \langle \mathbf{v}\mathbf{v}^{\mathsf T}\rangle`$ of $`\mathbf{v} = (\mathbf{t}, \boldsymbol{\lambda})`$ is $`6\times 6`$. Its $`3\times 3`$ blocks are the
conventional rigid-body tensors:

```math
\Sigma = \begin{pmatrix} T & S^{\mathsf T} \\ S & L \end{pmatrix}, \qquad
T = \langle \mathbf{t}\mathbf{t}^{\mathsf T}\rangle, \quad
L = \langle \boldsymbol{\lambda}\boldsymbol{\lambda}^{\mathsf T}\rangle, \quad
S = \langle \boldsymbol{\lambda}\mathbf{t}^{\mathsf T}\rangle ,
```

the translation (Å²), the libration (rad², printed in deg²), and the correlation of rotation with
translation (Å rad). Putting $`B_i = [\,1 \mid A_i\,]`$ into (3) and multiplying out the blocks gives
the **Schomaker–Trueblood** formula

```math
U_i^{\rm TLS} = T + A_i L A_i^{\mathsf T} + A_i S + S^{\mathsf T} A_i^{\mathsf T} . \qquad (5)
```

- **The origin** is the fragment's centre of mass. $`T`$ and $`S`$ depend on where it is; $`L`$ does not.
- **$`\mathrm{tr}\, S`$ is not determined.** Adding the same number $`c`$ to the three diagonal elements of
  $`S`$ adds $`c\,(A_i + A_i^{\mathsf T})`$ to every $`U_i`$, and that is zero because $`A_i`$ is antisymmetric. No
  measurement can fix it. Tonto removes that direction, which makes $`\mathrm{tr}\, S = 0`$. $`\Sigma`$ has
  21 independent elements, so 20 remain.
- **Site symmetry.** If the molecule sits on a special position, $`\Sigma`$ must carry the site symmetry.
  Tonto imposes it through the atoms:
  - each atom that is a symmetry image of another must get the symmetry-transformed U;
  - each atom on a special position must have a U unchanged by its site-symmetry operations.

  These are linear conditions on $`\Sigma`$, and the allowed $`\Sigma`$ are their solutions. Urea on its mm2 site
  keeps 8 of the 20.

### 1.5 Internal motion: normal modes

The molecule also vibrates internally. Let $`\mathbf{x}`$ be the $`3N`$ Cartesian displacements of all the
atoms from their equilibrium positions. Near a minimum of the energy $`E`$ the potential is
harmonic,

```math
E = E_0 + \tfrac12\, \mathbf{x}^{\mathsf T} H\, \mathbf{x}, \qquad H_{ab} = \frac{\partial^2 E}{\partial x_a\, \partial x_b},
```

where $`H`$ is the **Hessian**, the $`3N\times 3N`$ matrix of force constants (hartree/bohr²).

Let $`m_i`$ be the mass of atom $`i`$, and $`M`$ the $`3N\times 3N`$ diagonal matrix holding each atom's mass
three times. In **mass-weighted coordinates** $`\mathbf{q} = M^{1/2}\mathbf{x}`$ the kinetic energy is
$`\tfrac12 |\dot{\mathbf{q}}|^2`$, and the motion separates into independent oscillators, the **normal modes**:

1. **Mass-weight the Hessian:** $`H' = M^{-1/2} H M^{-1/2}`$.
2. **Remove the rigid-body motion.** For an isolated molecule the three translations and three
   rotations cost no energy; they are not vibrations. Build the six mass-weighted rigid-body
   displacement vectors ($`\sqrt{m_i}\,\mathbf{e}`$ for a translation along unit vector $`\mathbf{e}`$,
   $`\sqrt{m_i}\,\mathbf{e}\times\mathbf{r}_i`$ for a rotation about it), orthonormalise them, and project them out:
   $`H'' = P H' P`$ with $`P = 1 - \sum_{\mathbf{v}} \mathbf{v}\mathbf{v}^{\mathsf T}`$ over those six vectors $`\mathbf{v}`$. This imposes the
   **Eckart–Sayvetz conditions**: the remaining modes carry no net linear or angular momentum,
   so they are purely internal. The six become exact zero modes (five for a linear molecule).
3. **Diagonalise $`H''`$.** Each eigenvector $`\mathbf{l}_k`$ (a $`3N`$-vector) is a mode's shape; its
   eigenvalue is $`\omega_k^2`$, with $`\omega_k`$ the mode's angular frequency. $`\mathbf{l}_{ik}`$ denotes the
   three components of $`\mathbf{l}_k`$ on atom $`i`$.

In terms of the mode amplitudes $`Q_k`$ (the **normal coordinates**), atom $`i`$ moves by

```math
\mathbf{u}_i = \sum_k \mathbf{l}_{ik}\, Q_k / \sqrt{m_i},
```

which is again of the form of §1.2. Each mode is a harmonic oscillator. In quantum mechanics its
mean-square amplitude at temperature $`\Theta`$ is ($`\hbar = 1`$; $`k_B`$ Boltzmann's constant)

```math
\langle Q_k^2\rangle = \frac{1}{2\omega_k} \coth\!\left(\frac{\omega_k}{2 k_B \Theta}\right) . \qquad (6)
```

At $`\Theta = 0`$ this is $`1/(2\omega_k)`$, the zero-point motion; at high $`\Theta`$ it tends to
$`k_B\Theta/\omega_k^2`$, the classical value. Different modes are uncorrelated, so (1) gives

```math
U_i^{\rm modes} = \sum_k \mathbf{l}_{ik} \mathbf{l}_{ik}^{\mathsf T}\, \langle Q_k^2\rangle / m_i . \qquad (7)
```

**Stiff and soft modes.** A stiff mode (high ω, bond stretches and bends) is hardly affected by
the crystal, and (6) from a calculated Hessian is good. A soft mode (low ω, torsions and wags)
is sensitive to the crystal environment and to anharmonicity, and its amplitude should come from
the data. Tonto splits the modes at a cutoff $`\omega_c`$ (200 cm⁻¹ by default). $`U_i^{\rm high}`$ is (7)
summed over the stiff modes only:

```math
U_i^{\rm high} = \sum_{\omega_k > \omega_c} \mathbf{l}_{ik} \mathbf{l}_{ik}^{\mathsf T}\, \langle Q_k^2\rangle / m_i . \qquad (8)
```

A mode with $`\omega_k^2 \le 0`$ (an imaginary frequency) counts as soft. A Hessian taken at the crystal
geometry, which is not an energy minimum, can have such modes.

### 1.6 The TLS+St model: rigid-body motion plus the stiff modes

TLS+St adds the stiff internal modes to TLS, (5). The **stiff modes** are the normal modes of §1.5
with a frequency above the cutoff $`\omega_c`$ (200 cm⁻¹ by default); their contribution $`U_i^{\rm high}`$ is (8),
computed from the Hessian. Taking the two motions as uncorrelated, the ADP of atom *i* is

```math
U_i = U_i^{\rm high} + B_i\, \Sigma\, B_i^{\mathsf T} , \qquad (9)
```

**Refined:** Σ, that is $`T`$, $`L`$ and $`S`$. **Fixed:** $`U_i^{\rm high}`$. With $`U_i^{\rm high} = 0`$, TLS+St is TLS.

### 1.7 The TLS+St+So model: soft-mode amplitudes refined

TLS+St+So adds the soft modes to TLS+St, (9). The **soft modes** are the internal modes at or below
the cutoff $`\omega_c`$, imaginary ones included: the modes left out of (8). By default they are left out
of the model altogether. They can be put back with
refined amplitudes (`refine_soft_modes=`): all of them, the $`K`$ modes below the cutoff $`\omega_c`$,
imaginary ones first. Write $`\mathbf{d}_{ik} = \mathbf{l}_{ik}/\sqrt{m_i}`$ for the displacement of atom $`i`$
in mode $`k`$ per unit $`Q_k`$, and $`a_k = \langle Q_k^2\rangle`$ for the mode's mean-square amplitude. Each soft
mode adds one generalised coordinate $`Q_k`$ to $`\mathbf{v}`$ and one column $`\mathbf{d}_{ik}`$ to $`B_i`$. The modes
are taken as uncorrelated with each other and with the rigid-body motion, so only the amplitudes
enter, and (9) becomes

```math
U_i = U_i^{\rm high} + B_i\, \Sigma\, B_i^{\mathsf T} + \sum_{k=1}^{K} a_k\, \mathbf{d}_{ik}\mathbf{d}_{ik}^{\mathsf T} , \qquad (10)
```

with $`\Sigma`$ the rigid-body covariance of §1.4. **Refined:** $`T`$, $`L`$, $`S`$ and the amplitudes $`a_1 \dots a_K`$ of all
$`K`$ soft modes, each held toward its harmonic value (§2.4). **Fixed:** $`U_i^{\rm high}`$ and the mode shapes
$`\mathbf{d}_{ik}`$. With $`K = 0`$, TLS+St+So is TLS+St. The cutoff alone says
which modes are refined: raising it moves more modes from $`U^{\rm high}`$ into the refinement, and
no mode is in both terms of (10) or in neither. The cutoff is compared with the scaled frequency
(§1.10). An imaginary mode is soft at any cutoff.

**The harmonic amplitude** $`a_k^0`$ is (6) at the mode's frequency. An imaginary mode has none.

**The implied frequency** of a refined $`a_k`$ is the $`\omega`$ for which (6) gives $`a_k`$. It says what
frequency the refined amplitude corresponds to, and is printed beside it.

**A soft mode's ADP pattern can repeat the rigid-body patterns.** The Eckart–Sayvetz conditions
(§1.5) make every internal mode orthogonal to the six rigid-body motions, so as a motion no soft
mode repeats a translation or a rotation. The data, however, do not see the motions. They see
only the mean-square displacements $`U_i`$, to which soft mode $`k`$ contributes the pattern
$`a_k\,\mathbf{d}_{ik}\mathbf{d}_{ik}^{\mathsf T}`$ over the atoms, and the rigid-body motion the patterns of (4). These
patterns are quadratic in the displacements, and orthogonal displacements can have linearly
dependent squares. One atom moving in a plane shows this. With $`\hat{\mathbf x}`$ and $`\hat{\mathbf y}`$ the two
axes, and $`\mathbf{e}_\pm = (\hat{\mathbf x} \pm \hat{\mathbf y})/\sqrt2`$ the two diagonals,

```math
\mathbf{e}_+\mathbf{e}_+^{\mathsf T} + \mathbf{e}_-\mathbf{e}_-^{\mathsf T} = \hat{\mathbf x}\hat{\mathbf x}^{\mathsf T} + \hat{\mathbf y}\hat{\mathbf y}^{\mathsf T} :
```

four different motions, but only three numbers in $`U`$, so their four patterns are linearly
dependent. Symmetry does not prevent this either. A square does not change when the mode changes
sign, so a pattern has the full symmetry of the molecule even when the mode does not, and two
modes of different symmetry can have dependent patterns. If a soft mode's pattern is a
combination of the rigid-body patterns and those of the other soft modes, the data cannot tell
them apart, and the mode adds no parameter. Tonto finds such a direction as it finds
$`\mathrm{tr}\, S`$ (§1.4), and drops it.

Urea, a planar molecule, shows this. An out-of-plane motion moves every atom along the normal to
the plane, so it changes one number for each atom, the out-of-plane element of $`U_i`$. Urea has
five unique atoms, so there are five such numbers. Six patterns act on them: the out-of-plane
translation, the libration about each of the two in-plane axes, the coupling of that translation
with the libration of its symmetry, and the two NH₂ wags. Six patterns in five numbers are
linearly dependent, so the two wags add one parameter between them, not two, although as motions
they are orthogonal to the rigid-body motion and to each other.

### 1.8 The TLS+St+So+Co model: correlations refined, and keeping Σ positive

TLS+St+So, (10), takes each soft mode as independent of the rigid-body motion and of the other soft
modes. They need not be: a torsion can move with the libration about the same axis, and the data
can correct the Hessian's mode shapes by mixing two nearly degenerate soft modes. Both are put in
by making the soft-mode amplitudes $`Q_k`$ generalised coordinates in their own right, as in §1.2:

```math
\mathbf{v} = (\mathbf{t}, \boldsymbol{\lambda}, Q_1, \dots, Q_K), \qquad
B_i = [\,1 \mid A_i \mid \mathbf{d}_{i1} \cdots \mathbf{d}_{iK}\,], \qquad
U_i = U_i^{\rm high} + B_i\, \Sigma\, B_i^{\mathsf T} , \qquad (11)
```

with $`\Sigma = \langle \mathbf{v}\mathbf{v}^{\mathsf T}\rangle`$ now $`(6+K)\times(6+K)`$:

```math
\Sigma = \begin{pmatrix} T & S^{\mathsf T} & C_t^{\mathsf T} \\ S & L & C_\lambda^{\mathsf T} \\ C_t & C_\lambda & \Sigma_Q \end{pmatrix} .
```

$`C_t`$ and $`C_\lambda`$ ($`K\times 3`$) are the correlations of each mode with the translation and the
libration. $`\Sigma_Q`$ ($`K\times K`$) has the amplitudes $`a_k = \langle Q_k^2\rangle`$ on its diagonal and the
mixing of the modes off it.

**Refined:** $`T`$, $`L`$, $`S`$, all $`K`$ amplitudes $`a_k`$, and the correlations: $`C_t`$, $`C_\lambda`$ and $`\Sigma_Q`$ off its
diagonal, each held toward 0 (§2.4). **Fixed:** $`U_i^{\rm high}`$ and the mode shapes. With the correlations
zero, TLS+St+So+Co, (11), is TLS+St+So, (10); with $`K = 0`$ as well, it is TLS+St, (9).

**The four models in order:** each adds one term to the one before.

| model | eq. | adds | refined motion parameters |
|---|---|---|---|
| TLS | (5) | rigid-body motion | $`T`$, $`L`$, $`S`$ |
| TLS+St | (9) | stiff modes, $`U_i^{\rm high}`$, fixed | $`T`$, $`L`$, $`S`$ |
| TLS+St+So | (10) | $`K`$ soft modes, uncorrelated | and $`a_1 \dots a_K`$ |
| TLS+St+So+Co | (11) | correlations of the soft modes with the rigid-body motion and with each other | and $`C_t`$, $`C_\lambda`$, $`\Sigma_Q`$ off-diagonal |

In these names, normal-mode refinement (NoMoRe, §1.9) is St+So applied to the Γ-point modes of the whole
crystal cell, with no TLS term and no refined correlations.

**The correlation coefficient** of coordinates $`p`$ and $`q`$ is
$`\rho_{pq} = \Sigma_{pq} / (\Sigma_{pp}\Sigma_{qq})^{1/2}`$, between −1 and 1. The cross terms are
restrained toward zero through it (§2.4).

**Σ must be positive semidefinite**: $`\mathbf{w}^{\mathsf T}\Sigma\,\mathbf{w} \ge 0`$ for every vector $`\mathbf{w}`$, since
$`\mathbf{w}^{\mathsf T}\Sigma\,\mathbf{w} = \langle (\mathbf{w}\cdot\mathbf{v})^2\rangle`$ is a mean-square displacement. A negative soft-mode
amplitude breaks it. So does any negative eigenvalue of Σ. §2.4 says how this is kept.

### 1.9 Relation to normal-mode refinement (NoMoRe)

Normal-mode refinement, NoMoRe (Hoser and Madsen, 2016; Butkiewicz et al., 2025), also builds the
ADPs from calculated normal modes and refines only a few numbers against the diffraction data.

**The model.** A periodic DFT calculation of the whole unit cell (CRYSTAL, B3LYP, no dispersion
correction) gives the normal modes at the Γ point, the centre of the Brillouin zone: $`3n`$ modes
for the $`n`$ atoms of the cell, each with a frequency $`\omega_j`$ and a fixed shape. Let
$`\mathbf{l}_{ij}`$ be the motion of atom $`i`$ in mode $`j`$ of the cell, normalised as in §1.5.
Each frequency is multiplied by a scale factor $`s_j`$, and the ADP is (7) summed over every mode of
the cell, with $`\omega_j`$ replaced by $`s_j\omega_j`$ in (6). Different modes are uncorrelated.
The refined parameters are the scale factors of the lowest modes, symmetry-related modes sharing
one, and one common scale factor for the other modes below 500 cm⁻¹. For urea ($`Z = 2`$, 48 modes)
that is eight scale factors and the common one. The mode shapes are never refined. At the Γ
point the three acoustic modes, translations of the whole crystal, have zero frequency; they are
started at 50 cm⁻¹ and refined. In the original method the atoms are spherical; AAM_NoMoRe
(Butkiewicz et al., 2025) uses aspherical form factors computed beforehand, by HAR or from a
databank, and read from a `.tsc` file.

**In the names of §1.8, NoMoRe is St+So on the modes of the whole cell.** Its stiff modes are fixed
(St), and its low modes have refined amplitudes (So), but the modes are those of the crystal at the
Γ point, not of one molecule. There is no TLS term, because the lattice modes carry the
whole-molecule motion, with fixed shapes. There is no Co term: the coupling of internal and
whole-molecule motion is built into the periodic mode shapes and is fixed, not refined.

**What is the same.**

- **The refined numbers are mode amplitudes.** By (6), a scaled frequency $`s_k\omega_k`$ and the
  amplitude $`a_k`$ of §1.7 determine each other, so refining $`s_k`$ is refining $`a_k`$. A frequency
  keeps the amplitude positive by construction, where Tonto uses a restraint (§2.4).
- **The stiff modes are fixed by the calculation,** as $`U^{\rm high}`$ is here.
- **The hydrogen ADPs come from the motion model,** with no extra parameters for them, and come
  out close to neutron.
- **Free ADPs fit better.** For urea NoMoRe gives wR2 0.096–0.104 against 0.081 for free ADPs, both
  with spherical atoms; here free ADPs are significantly better than every motion model by
  Hamilton's test (§5).

**What differs.**

| | NoMoRe | this model |
|---|---|---|
| whole-molecule motion | lattice modes of the cell at the Γ point, with fixed shapes; acoustic modes started at 50 cm⁻¹ | TLS, refined freely: 8 parameters on urea's site |
| internal modes | from the periodic Hessian of the crystal | from a Hessian of one molecule: its own, or its block of the crystal's force constants |
| coupling of internal and whole-molecule motion | fixed by the periodic mode shapes | refined as $`C_t`$ and $`C_\lambda`$, held toward 0 (§1.8) |
| mixing of soft modes | none | refined as $`\Sigma_Q`$ |
| model, in the names of §1.8 | St+So on the cell's Γ-point modes | TLS+St to TLS+St+So+Co |
| refined motion parameters, urea | 9 | 8 (TLS+St) to 11 (TLS+St+So+Co, $`K = 3`$) |
| parameters | frequencies, not linear in the ADPs | elements of Σ, linear, with a positivity restraint |
| atoms | spherical, or fixed aspherical form factors | Hirshfeld atoms from a density recomputed as the refinement proceeds |
| derivatives | numerical; frequencies and positions refined in separate blocks in the original program, together in AAM_NoMoRe | analytic, one full matrix |
| choosing a model | wR2, R1 | GoF, Hamilton's test, AIC, BIC, $`p_{\rm eff}`$ |
| further results | heat capacity from the refined frequencies | none yet |

### 1.10 Frequency scaling

Calculated harmonic frequencies are too high, so (8) is too small. The frequencies can be
multiplied by a scale factor before (6) is used. The default is the value of Scott and Radom
(1996) for the method, when Tonto made the Hessian itself:

| method | scale factor |
|---|---|
| HF | 0.8953 |
| B3LYP | 0.9614 |
| BLYP | 0.9945 |
| other | 1 |

They were fitted for the 6-31G(d) basis and are applied whatever the basis. For a Hessian read
in from a file, the method is unknown and the default is 1.

### 1.11 A Hessian by finite differences

Without an external program, Tonto makes the Hessian from its own SCF energies by central
differences with step $`h`$ (0.01 bohr by default). Writing $`E(+a)`$ for the energy with coordinate $`a`$
moved by $`+h`$, and so on:

```math
H_{aa} = \frac{E(+a) + E(-a) - 2E_0}{h^2}, \qquad
H_{ab} = \frac{E(+a,+b) - E(+a,-b) - E(-a,+b) + E(-a,-b)}{4h^2} .
```

**Translational invariance.** Moving the whole molecule does not change E, so each atom's block
row of H sums to zero over the atoms. Tonto uses this to get the last atom's rows, so N atoms
need $`2n + 2n(n-1)`$ SCFs with $`n = 3(N-1)`$. It holds at any geometry, but not with cluster charges
or an applied field; then every coordinate is differenced.

The **gradient** $`\partial E/\partial x_a`$ comes from the same energies, $`[E(+a) - E(-a)]/2h`$, and is printed.
Rotational invariance gives a similar sum rule only where the gradient is zero. At a geometry
that is not stationary, such as a crystal geometry, the rotations are not exact zero modes of H,
and the projection in §1.5 step 2 is an approximation.


## 2. Refining against the structure factors

### 2.1 What is minimised

For each measured reflection the refinement compares the observed structure factor amplitude
$`F_{\rm obs}`$ with the calculated one, $`F_{\rm calc}`$ from (2), with weight $`w = 1/\sigma^2`$, $`\sigma`$ the
measurement's standard uncertainty. With $`\Delta F = F_{\rm obs} - F_{\rm calc}`$, it minimises

```math
\chi^2 = \sum_{\rm reflections} w\, \Delta F^2 .
```

Two numbers summarise the fit. **GoF** (goodness of fit) counts the parameters:

```math
\mathrm{GoF} = \left( \frac{\chi^2}{N_{\rm refl} - N_{\rm param}} \right)^{1/2},
```

and is 1 for a model that fits to within the measurement errors.
$`R(F) = \sum|\Delta F| \,/\, \sum|F_{\rm obs}|`$ does
not count the parameters or use the weights. **Compare models by GoF, not R**: R can hide a
worse fit. Whether a model with more parameters is significantly better is decided by
Hamilton's test.

### 2.2 Parameters and the Jacobian

The refinement's parameters $`\mathbf{p}`$ are kept explicitly. The model vector $`\mathbf{X}`$, the positions and
ADPs of all the atoms, is made from them by

```math
\mathbf{X} = \mathbf{X}_0 + J\,\mathbf{p}, \qquad J = \partial\mathbf{X}/\partial\mathbf{p} \text{ (the Jacobian).} \qquad (13)
```

- **Free ADPs:** J has one unit column per refined component of X.
- **TLS and TLS+St:** each atom keeps its three position columns. Its six ADP columns are replaced
  by columns shared by all the atoms, one per allowed $`\Sigma`$ parameter: by (9),
  $`\partial U_i/\partial\Sigma = \partial(B_i\Sigma B_i^{\mathsf T})/\partial\Sigma`$. $`\mathbf{X}_0`$ holds $`U^{\rm high}`$ on the ADP rows.
- **TLS+St+So:** one more shared column per mode, $`\partial U_i/\partial a_k = \mathbf{d}_{ik}\mathbf{d}_{ik}^{\mathsf T}`$ by (10).
  **TLS+St+So+Co:** one column per element of the larger Σ of (11).

### 2.3 Solving

From the derivatives $`\partial F_{\rm calc}/\partial\mathbf{X}`$, the change in $`\mathbf{p}`$ that best lowers $`\chi^2`$ to first
order solves the **normal equations**:

```math
D = \frac{\partial F_{\rm calc}}{\partial \mathbf{X}}\, J, \qquad A = D^{\mathsf T} W D, \qquad \mathbf{b} = D^{\mathsf T} W\, \Delta\mathbf{F}, \qquad A\, \Delta\mathbf{p} = \mathbf{b},
```

with $`W`$ the diagonal matrix of the weights. Eigenvalues of $`A`$ near zero (directions the data do
not determine) are filtered out. The covariance of $`\mathbf{p}`$ is $`C = A^{-1}`$ scaled by GoF², and the esd of
each parameter is the square root of its diagonal element. The covariance of $`\mathbf{X}`$ follows as
$`J C J^{\mathsf T}`$, which gives every atomic $`U`$ an esd even though only $`\Sigma`$ and the $`a_k`$ are refined. Each
refinement cycle starts by putting the ADPs on the model: $`\Sigma`$ is fitted to the current
$`U - U^{\rm high}`$, and $`U`$ is set to $`U^{\rm high} + B\,\Sigma\,B^{\mathsf T}`$.

### 2.4 Restraints

Some parameters are held toward a target instead of being left free. Each restraint is a linear
function $`g_j`$ of the elements of Σ, held toward a target $`g_j^0`$ with an uncertainty $`\sigma_j`$. The
refinement minimises

```math
\chi^2 + \sum_j \frac{(g_j - g_j^0)^2}{\sigma_j^2} . \qquad (14)
```

There are three kinds. Each uses a **scale** $`c_p`$ for coordinate $`p`$ of $`\mathbf{v}`$: its diagonal element
$`\Sigma_{pp}`$ for a translation or libration (at least 1/1000 of the largest diagonal element of
$`T`$ or $`L`$), and for a soft mode the harmonic amplitude (6) at its $`|\omega_k|`$.

- **Soft-mode amplitudes**, $`g = a_k`$, held toward the harmonic amplitude $`a_k^0`$ with uncertainty
  $`\sigma_k = f_a\, a_k^0`$. Here $`a_k^0`$ is (6) evaluated at the mode's harmonic frequency $`\omega_k`$: the
  restraint is on the amplitude, the quantity the ADPs are linear in, and $`\omega_k`$ fixes its target.
  $`f_a`$ is `soft_mode_restraint=`, 0.5 by default, one number for all modes. An imaginary mode
  has no $`a_k^0`$ and is not restrained.
- **Cross terms** (§1.8), $`g = \Sigma_{pq}`$, held toward 0 with uncertainty
  $`\sigma_{pq} = f_\rho\, (c_p c_q)^{1/2}`$. $`f_\rho`$ is `correlation_restraint=`, 0.5 by default, one number
  for all pairs. Since $`(c_p c_q)^{1/2}`$ is the largest value $`|\Sigma_{pq}|`$ can have, this is the same as
  holding the correlation coefficient $`\rho_{pq}`$ toward 0 with uncertainty $`f_\rho`$.
- **Positivity.** At the start of each refinement cycle Σ is diagonalised. For each eigenvector
  $`\mathbf{w}`$ with a negative eigenvalue, $`g = \mathbf{w}^{\mathsf T}\Sigma\,\mathbf{w}`$ is held toward 0 with uncertainty
  $`\sigma_w = \sum_p w_p^2 c_p / 100`$. This holds Σ on the boundary $`\Sigma \ge 0`$ while the data push
  against it. When they stop pushing, the eigenvalue comes out positive and the restraint is
  dropped at the next cycle. `use_positive_tls_sigma=` switches it, on by default.

**What a restraint means.** A restraint is an extra observation, the same as a bond-length
restraint in a conventional refinement: alongside the reflections, the fit is told "this
quantity is $`g^0`$, give or take $`\sigma`$". If the reflections determine the quantity much better than
$`\sigma`$, they win and the restraint hardly matters. If they hardly determine it, the restraint
decides it, and the quantity stays near $`g^0`$ instead of drifting to wherever the noise takes it.

For the cross terms the target is 0: TLS+St+So, (10), with the motions independent, is the
starting assumption, and the data must show a correlation before the refinement accepts one.
Each cross term adds $`(\Sigma_{pq}/\sigma_{pq})^2 = (\rho_{pq}/f_\rho)^2`$ to $`\chi^2`$. With $`f_\rho = 0.5`$ that is 1 at $`\rho = 0.5`$ and 4 at
$`\rho = 1`$. It pulls smoothly toward 0, more strongly the larger $`\rho`$; there is no threshold. The
term is small, which is what "weak" means. Whether it matters depends on how well the data fix
$`\rho`$. If they give $`\rho`$ with an esd of 0.06, moving it 0.1 away from the data's value costs
$`(0.1/0.06)^2 \approx 2.8`$ in $`\chi^2`$, against about 0.2 gained in the restraint, so the data decide.
Only a correlation the data barely determine is held near 0.

**What a correlation means.** A cross term measures a coupling between two motions. Take one
libration coordinate $`\lambda`$ and one soft mode $`Q`$. Let $`H_\lambda`$ and $`\omega^2`$ be their
force constants in the crystal, and $`h`$ the force constant that couples them, so that the
potential energy is $`\tfrac12 (H_\lambda \lambda^2 + 2h\,\lambda Q + \omega^2 Q^2)`$. In the classical limit
the covariance is $`k_B\Theta`$ times the inverse of this $`2\times2`$ force-constant matrix, and

```math
\rho = -\,\frac{h}{\sqrt{H_\lambda\, \omega^2}} . \qquad (15)
```

So $`\rho`$ is the coupling force constant measured against the geometric mean of the two force
constants. $`|\rho| < 1`$ is the condition that the coupled force-constant matrix is positive
definite, that is, that the structure is stable. The Hessian of an isolated molecule has $`h = 0`$
for every pair: its normal modes are independent, and the Eckart–Sayvetz conditions (§1.5)
separate them from the overall translation and rotation. A correlation therefore comes from what
that Hessian leaves out: the crystal around the molecule, anharmonicity, and errors in the
calculated mode shapes. This is why 0 is the target.

**Why 0.5.** The restraint is a Gaussian distribution for $`\rho_{pq}`$, centred on 0 with
standard deviation $`f_\rho`$. The only physical bound on $`\rho`$ is $`|\rho| \le 1`$. A uniform
distribution on $`[-1, 1]`$ has standard deviation $`1/\sqrt3 \approx 0.58`$, and with $`f_\rho = 0.5`$ about
95% of the Gaussian lies within $`\pm 1`$. So 0.5 says no more than "any physically allowed value".
It stops a correlation the data do not determine from drifting to an unphysical value, and says
nothing about how large the coupling is. §5 shows that the urea results do not depend on it. A
Hessian that includes the molecule's surroundings would give nonzero targets $`\rho^0_{pq}`$ from (15),
with physical content; Tonto does not do this yet (§7).

**How the restraints stay linear.** The restraint is on $`\Sigma_{pq}`$, which is linear in the parameters,
not on $`\rho_{pq}`$, which is not. Its uncertainty $`\sigma_{pq}`$ uses the scales $`c_p`$ and $`c_q`$ of the current Σ, and these are
fixed for the cycle and updated before the next. So within a cycle every restraint is an exact
linear observation and nothing is linearised. At convergence it holds $`\rho_{pq}`$ toward 0 with
uncertainty $`f_\rho`$; the change of the scales with the parameters is not differentiated, which
for a weak restraint makes no practical difference. The positivity restraint works the same way:
the eigenvector $`\mathbf{w}`$ is fixed for the cycle, and $`\mathbf{w}^{\mathsf T}\Sigma\,\mathbf{w}`$ is linear in Σ.

**Why positivity is a restraint and not Σ = C Cᵀ.** Writing Σ as $`C C^{\mathsf T}`$ with $`C`$ lower triangular
(its Cholesky factor) and refining $`C`$ makes Σ positive semidefinite by construction. Tonto does
not do this, for three reasons.
- **Site symmetry.** The symmetry conditions of §1.4 are linear in Σ, so the allowed Σ are found
  as the null space of a matrix. In $`C`$ they are quadratic, and there is no such simple answer.
- **The boundary at $`C = 0`$.** With no correlations Σ_Q is diagonal and the Cholesky form is $`a_k = c_k^2`$.
  Then $`\partial a_k/\partial c_k = 2c_k`$ is zero at $`c_k = 0`$, so the normal matrix is singular exactly
  where the data push an amplitude to zero, and the esd there is infinite. The restraint keeps the
  parameter linear and gives a finite esd on the boundary.
- **Linearity.** Σ linear in the parameters keeps the Jacobian of §2.2 constant, and the
  restraints and esds of this section unchanged.

In matrix form: the elements of Σ are a linear function of the parameters, $`\mathbf{s} = Q\,\mathbf{p}`$,
because the parameters are the combinations of them that survive §1.4 and §1.7. Each $`g_j`$ is
$`\mathbf{r}_j\cdot\mathbf{s}`$ for a fixed row $`\mathbf{r}_j`$. Stack the rows $`\mathbf{r}_j Q/\sigma_j`$ into a matrix $`G`$. Then the
added term has matrix $`R = G^{\mathsf T} G`$ in the parameters, and the normal equations of §2.3 become

```math
(A + R)\, \Delta\mathbf{p} = \mathbf{b} + G^{\mathsf T} \mathbf{e}, \qquad e_j = (g_j^0 - g_j)/\sigma_j ,
```

and the covariance is $`(A + R)^{-1}`$. A restrained parameter is only partly fitted to the data. The
**effective number of parameters** counts how much:

```math
p_{\rm eff} = \mathrm{tr}\left[(A + R)^{-1} A\right] ,
```

which is the number of parameters when $`R = 0`$, and less than it when the restraints bind. A
direction held at zero by the positivity restraint counts as almost no parameter.

### 2.5 Deciding when models overfit the data

A model with more parameters always fits at least as well. Three measures say whether the
improvement is worth the parameters. Let $`n`$ be the number of reflections and $`p`$ the
number of parameters ($`p_{\rm eff}`$ for a restrained fit).

- **Akaike's information criterion**, $`\mathrm{AIC} = \chi^2 + 2p`$.
- **The Bayesian information criterion**, $`\mathrm{BIC} = \chi^2 + p \ln n`$. It charges more per
  parameter than AIC once $`n > 7`$.

  For both, the model with the smaller value is preferred.
- **Hamilton's test**, below.

**Hamilton's test.** Model $`a`$ has $`p_a`$ parameters and model $`b`$ adds $`k`$, so $`p_b = p_a + k`$.
The ratio of their weighted R factors is $`\mathcal R = (\chi^2_a / \chi^2_b)^{1/2}`$. Model $`b`$ is
significantly better, at significance level $`\alpha`$, when

```math
\mathcal R > \left[ 1 + \frac{k}{n - p_b}\, F_{k,\, n-p_b,\, \alpha} \right]^{1/2} , \qquad (16)
```

with $`F_{k,\,n-p_b,\,\alpha}`$ the point of the F distribution exceeded with probability $`\alpha`$.
This page uses $`\alpha = 0.005`$.

Tonto prints $`n`$, $`p_{\rm eff}`$, $`\chi^2`$, GoF, AIC and BIC after a TLS refinement; the Hamilton
ratio is formed from the $`\chi^2`$ of two runs.


## 3. Keywords

On the molecule (top level):

| keyword | default | meaning |
|---|---|---|
| `force_constants= { ... }` | | the Cartesian Hessian as 3N × 3N numbers, atomic units |
| `read_g09_fchk_file` | | reads the Hessian from a Gaussian checkpoint, if it holds one |
| `fd_hessian_step=` | 0.01 | step for `make_fd_hessian`, bohr |
| `make_fd_hessian` | | the Hessian by finite differences of SCF energies (after `scf`) |
| `normal_mode_analysis` | | the normal modes, rigid-body motion projected out |
| `put_normal_modes` | | prints the Hessian and the modes |
| `internal_adp_temperature=` | 0 | the temperature Θ in (6), Kelvin; 0 gives zero-point motion |
| `soft_mode_cutoff=` | 200 | modes below this are soft; in cm⁻¹, or another unit if one follows the number |
| `frequency_scale_factor=` | see §1.10 | scales the frequencies in (6) |
| `make_internal_adps` | | makes U^high, eq. (8), and the soft modes of (10) |
| `put_internal_adps` | | prints U^high and how many modes are soft, imaginary and stiff |

In `xray_data=`:

| keyword | default | meaning |
|---|---|---|
| `adp_model=` | `free` | `free`: refine each atom's ADP; `tls`: TLS, or TLS+St when `make_internal_adps` has been run (§1.4–1.6), HAR only |
| `refine_soft_modes=` | `FALSE` | `TRUE` refines the amplitudes of all the soft modes, the $`K`$ of (10): TLS+St+So; otherwise they are left out |
| `soft_mode_restraint=` | 0.5 | $`f_a`$ in §2.4: the amplitude restraint's $`\sigma`$ as a fraction of the harmonic amplitude |
| `use_soft_mode_correlations=` | `FALSE` | `TRUE` refines the cross terms of (11): TLS+St+So+Co |
| `correlation_restraint=` | 0.5 | $`f_\rho`$ in §2.4: the uncertainty of a correlation coefficient held toward 0 |
| `use_positive_tls_sigma=` | `TRUE` | holds Σ positive semidefinite (§2.4) |

**Which modes are in the model.** `soft_mode_cutoff=` splits the internal modes, and
`refine_soft_modes=` says what happens to those below it:

| mode | `refine_soft_modes= NO` (default) | `refine_soft_modes= YES` |
|---|---|---|
| above the cutoff (stiff) | in U^high, fixed at its harmonic amplitude | the same |
| below the cutoff (soft) | **left out of the model** | amplitude refined, restrained toward its harmonic value |
| imaginary | left out of the model | amplitude refined, not restrained |

The intended model has two states: stiff modes fixed, soft modes refined. That is
`refine_soft_modes= YES`. The other settings are for diagnosis:

- With `NO`, the soft modes are dropped, and T, L and S take up only the part of their motion
  that looks rigid. Comparing with `YES` shows how much the soft modes matter.
- A cutoff below the lowest real mode puts every real mode in U^high at its harmonic
  amplitude, with nothing refined but T, L and S. This tests the Hessian alone.

A Hirshfeld atom refinement with TLS+St+So, $`K = 4`$: U^high from a Hessian, and the four softest modes refined:

```
   CIF= { file_name= urea.cif }
   process_CIF

   force_constants= { ... }          ! or: scf, then make_fd_hessian
   normal_mode_analysis
   internal_adp_temperature= 123
   frequency_scale_factor= 1         ! force constants read in
   soft_mode_cutoff= 605             ! urea: the four softest modes
   make_internal_adps
   put_internal_adps

   crystal= {
      xray_data= {
         partition_model= oc-hirshfeld
         adp_model= tls
         refine_soft_modes= YES
         ...
      }
   }
   scfdata= { ... }
   scf
   HAR_refinement
```

**On an explicit cluster.** The density can come from a cluster of whole molecules around the
central one, made by `create_cluster`. The TLS body is then the central molecule. Its stiff-mode
ADPs and soft modes are made from its own Hessian, so `make_internal_adps` goes before the
cluster is made; the other molecules' ADPs follow by symmetry:

```
   make_internal_adps
   cluster= {
      generation_method= within_radius
      radius= 2.5 Angstrom              ! urea: the six hydrogen-bonded neighbours
      defragment= true
      make_info
   }
   create_cluster
```

The tests `tests/long/urea_rhf_STO-3G_HAR_TLS`, `urea_rhf_STO-3G_HAR_TLS_soft_modes`,
`urea_rhf_STO-3G_HAR_TLS_soft_mode_correlations` and `urea_rhf_STO-3G_HAR_TLS_cluster` are
complete examples.


## 4. Where it is implemented

Each piece of the model, and the Tonto procedure that does it.

| piece | procedure |
|---|---|
| rigid-body vectors, mass-weighted, orthonormal | `VEC{ATOM}:make_rigid_body_modes` |
| P M P, projecting vectors out of a matrix | `MAT{REAL}:project_out_vectors` |
| normal modes with the projection | `MOLECULE.PROP:normal_mode_analysis` |
| Hessian by finite differences | `MOLECULE.PROP:make_FD_hessian` |
| U^high, eq. (8); its printout | `MOLECULE.PROP:make_internal_ADPs`, `put_internal_ADPs` |
| frequency scale factor | `MOLECULE.PROP:harmonic_frequency_scale` |
| U^high handed to the refinement | `MOLECULE.PROP:set_crystal_U_high`, `CRYSTAL:set_fragment_U_high` |
| ∂U_i/∂Σ for one atom | `CRYSTAL:TLS_response` |
| the elements of Σ, in order | `CRYSTAL:TLS_sigma_pairs` |
| allowed Σ and $`a_k`$, J columns, tr S, origin | `CRYSTAL:make_TLS_jacobian_columns` |
| p and X₀; ADPs put on the model | `CRYSTAL:set_refinement_parameters` |
| soft modes chosen, $`\mathbf{d}_{ik}`$ and $`a_k^0`$ | `MOLECULE.PROP:make_soft_modes`, `CRYSTAL:set_soft_modes` |
| restraints (14) | `CRYSTAL:set_TLS_restraints`, `MAT{REAL}:solve_restrained_linear_equations` |
| T, L, S with esds | `CRYSTAL:put_TLS_results` |
| refined amplitudes, implied frequencies | `CRYSTAL:put_soft_mode_results`, `CRYSTAL:frequency_for_amplitude` |
| correlation coefficients | `CRYSTAL:put_soft_mode_correlations` |
| the TLS body: the central molecule of a cluster | `CRYSTAL:n_TLS_atoms`, `MOLECULE.PROP:set_crystal_U_high` |
| $`p_{\rm eff}`$, AIC, BIC | `LEAST_SQUARES:solve_normal_equations`, `CRYSTAL:put_model_selection` |
| explicit parameters, eq. (13); the solve | `LEAST_SQUARES` (`least_squares.foo`) |


## 5. Results

The motion models compared below build on one another: from TLS down, each adds a term to the
one above it. The labels in the first column are used in every table of this section.

| label | equation | ADP of atom $`i`$ | refined motion parameters |
|---|---|---|---|
| free | — | six components of $`U_i`$ | six per atom |
| TLS | (5) | $`T + A_i L A_i^{\mathsf T} + A_i S + S^{\mathsf T} A_i^{\mathsf T}`$ | $`T`$, $`L`$, $`S`$ |
| TLS+St | (9) | TLS plus the stiff modes $`U_i^{\rm high}`$ (8), fixed by the Hessian | $`T`$, $`L`$, $`S`$ |
| TLS+St+So | (10) | TLS+St plus $`K`$ soft modes, uncorrelated | $`T`$, $`L`$, $`S`$ and the amplitudes $`a_1 \dots a_K`$ |
| TLS+St+So+Co | (11) | TLS+St+So with correlations between the soft modes and the rigid-body motion | $`T`$, $`L`$, $`S`$, $`a_1 \dots a_K`$, $`C_t`$, $`C_\lambda`$, $`\Sigma_Q`$ off-diagonal |

TLS+St+So and TLS+St+So+Co with $`K = 0`$ are both TLS+St. TLS is TLS+St with $`U_i^{\rm high} = 0`$.
The number of soft modes is given with the label where it matters, as in "TLS+St+So+Co, $`K = 3`$". Free ADPs are not of this family: they are the usual
model, with no motion assumed. Every refinement also refines the positions and a scale factor.

The density is partitioned into Hirshfeld atoms throughout, except in "Urea: TFVC atoms in place
of Hirshfeld atoms" near the end of this section, which compares the TFVC partition.

### Urea: the Hessian

The stiff modes and the soft modes of urea come from the crystal's own force constants: those of
the periodic B3LYP/6-31G(d,p) calculation of Hoser and Madsen (2016), made with CRYSTAL at its
optimised crystal geometry, at the Γ point. Write $`\mathbf{\Phi}(A\mathbf{0}; B\mathbf{R})`$ for the
second derivative of the crystal's energy with respect to the positions of an atom of molecule
$`A`$ in the origin cell and an atom of molecule $`B`$ in the cell at lattice vector
$`\mathbf{R}`$. The Hessian Tonto is given is the block of one molecule $`A`$,

```math
\mathbf{H}_{AA} = \sum_{\mathbf{R}} \mathbf{\Phi}(A\mathbf{0}; A\mathbf{R}) , \qquad (17)
```

rebuilt from the published frequencies and mode shapes. It describes molecule $`A`$ moving with
its own translated copies, among them its two hydrogen-bonded neighbours along $`c`$, while the
four molecules of the other orientation that it hydrogen-bonds to are held fixed. The block is
symmetric and has the mm2 symmetry of the site. All 18 internal modes are real; the lowest is at
517 cm⁻¹.

Holding neighbours fixed makes a molecule stiffer than it is in the crystal, where they move
too. So, in the classical limit, the harmonic amplitudes (6) from (17) are lower bounds to the
crystal's.

A Hessian computed in a cluster gives the same soft modes. The cluster is the molecule and its six
hydrogen-bonded neighbours: the four of the other orientation and its two translates along
$`c`$. It is computed with B3LYP/def2-TZVP, RI-J and COSX, in Tonto's cluster charges. The block of
the central molecule comes from central differences of gradients, with a step of 0.005 bohr and the
neighbours held fixed. The cluster is at the HAR geometry, which is not a minimum. Every bond
there would lengthen to lower the energy, the N–H bonds most, with
$`\partial E/\partial r = -0.012`$ hartree/bohr. Away from a minimum, the Cartesian Hessian has a
term that is first order in the gradient:

```math
\mathbf{H}_x = \mathbf{B}^\mathsf{T}\mathbf{H}_q\mathbf{B} + \sum_q g_q\,\frac{\partial^2 q}{\partial\mathbf{x}\,\partial\mathbf{x}^\mathsf{T}} , \qquad (18)
```

where $`q`$ are internal coordinates, $`\mathbf{B} = \partial q/\partial\mathbf{x}`$, and
$`g_q = \partial E/\partial q`$ is the gradient along each internal coordinate. For a bond of length $`r`$
the term adds $`g_r/r`$ to the curvature at right angles to the bond. It is negative for a
compressed bond, which then gives way sideways more easily. For the N–H bonds it is
$`-0.0065`$ hartree/bohr², more than the whole curvature of the lowest mode as computed. At a
minimum every $`g_q`$ is zero, so removing the term gives the Hessian at the minimum, on two
assumptions. The first is that $`\mathbf{H}_q`$ is the same there, which neglects third derivatives. The
second is that valence coordinates are the right ones in which to hold it fixed. The term was removed using redundant internal coordinates: the seven bonds, the nine bond angles and
the sines of the eight dihedrals. Their gradient is $`\mathbf{g}_q = (\mathbf{B}^\mathsf{T})^{+}\mathbf{g}_x`$,
where $`^{+}`$ is the pseudo-inverse, and their second derivatives are found by finite differences.
The internal frequencies of the three blocks, all projected at the HAR geometry, are:

| block | internal frequencies /cm⁻¹ |
|---|---|
| cluster, as computed | 253, 332, 493, 535, 571, 681 |
| cluster, gradient term removed | 521, 567, 569, 592, 622, 771 |
| cluster, term removed, with the cross terms to $`A \pm \mathbf{c}`$ | 532, 580, 585, 589, 608, 767 |
| periodic, (17) | 516, 573, 574, 579, 635, 773 |

After the gradient term is removed, the cluster's six softest modes match the periodic block's
in shape, with overlaps of 0.93–1.00. The two NH₂ wags come in the other order: in the
cluster, the wag with the two groups moving opposite is the softer one.

The same runs give the cluster's analogue of (17) along $`c`$. Each run displaces one atom of $`A`$
and gives the gradient on every atom of the cluster. So it gives the cross blocks
$`\mathbf{\Phi}(A\mathbf{0}; A\pm\mathbf{c})`$ as well as $`\mathbf{\Phi}(A\mathbf{0}; A\mathbf{0})`$. Adding them,

```math
\mathbf{H}_{AA}^{\rm cl} = \mathbf{\Phi}(A\mathbf{0}; A\mathbf{0}) - \mathbf{K}
+ \mathbf{\Phi}(A\mathbf{0}; A{+}\mathbf{c}) + \mathbf{\Phi}(A\mathbf{0}; A{-}\mathbf{c}) , \qquad (19)
```

lets the two hydrogen-bonded translates move with $`A`$, as in (17). Here $`\mathbf{K}`$ is the gradient
term of (18). The blocks of the neighbours themselves are not needed. The four molecules of the other
orientation stay fixed, as in (17). In the crystal, $`\mathbf{\Phi}(A{+}\mathbf{c}; A\mathbf{0})`$
equals $`\mathbf{\Phi}(A\mathbf{0}; A{-}\mathbf{c})`$ by translation, but in the cluster the two differ by
up to 31 % of their largest element, because each translate sits at the cluster's edge. Their sum is
symmetric to 5 % and was symmetrised. The cross terms raise the wag with the groups together from
567 to 589 cm⁻¹, further from the periodic block. So the different order of the wags does not
come from holding the translates fixed.

The stiff-mode ADPs at 123 K, all 18 internal modes in $`U^{\rm high}`$, frequencies unscaled:

| atom | U^high, U_iso /Å² |
|---|---|
| O | 0.0006 |
| N | 0.0007 |
| C | 0.0011 |
| H1, H2 (cis to O) | 0.0143 |
| H3, H4 | 0.0142 |

### Urea: the refinements compared

Hirshfeld atom refinement against the 123 K X-ray data (817 reflections), with RHF
densities in the def2-SVP and def2-TZVP basis sets. Every urea refinement on this page uses
spherical basis functions (`use_spherical_basis= TRUE`), the form the def2 sets were made for.
The atoms are Hirshfeld atoms (`oc-hirshfeld`). Three ADP models: free, TLS and TLS+St,
with $`U^{\rm high}`$ as above. The neutron bond lengths are from Swaminathan, Craven and McMullan
(1984).

For each refinement: the number of parameters, the fit, the N–H and C=O bond lengths, and the
hydrogens' U_iso.

| basis | ADP model | parameters | GoF | R(F) | N–H1 /Å | N–H3 /Å | C=O /Å | U_iso H1 / H3 /Å² |
|---|---|---|---|---|---|---|---|---|
| def2-SVP | free | 27 | 3.179 | 0.0177 | 1.024(5) | 0.983(6) | 1.2558(4) | 0.054(4) / 0.048(3) |
| def2-SVP | TLS | 17 | 3.750 | 0.0181 | 1.022(5) | 0.991(5) | 1.2562(5) | 0.0336(14) / 0.0328(12) |
| def2-SVP | TLS+St | 17 | 3.368 | 0.0178 | 1.025(5) | 0.993(5) | 1.2558(4) | 0.0508(15) / 0.0438(13) |
| def2-TZVP | free | 27 | 2.925 | 0.0166 | 1.024(4) | 0.988(5) | 1.2560(4) | 0.054(3) / 0.046(2) |
| def2-TZVP | TLS | 17 | 3.460 | 0.0168 | 1.021(4) | 0.992(5) | 1.2564(4) | 0.0344(13) / 0.0325(11) |
| def2-TZVP | TLS+St | 17 | 3.055 | 0.0164 | 1.024(4) | 0.994(5) | 1.2560(4) | 0.0520(14) / 0.0431(12) |
| neutron | | | | | 1.006 | 1.000 | | |

- **def2-TZVP fits better than def2-SVP** in every ADP model, by 0.25–0.31 in GoF.
- **The stiff modes always help:** TLS+St has a lower GoF than TLS in both basis sets.
- **Free ADPs fit significantly better than TLS+St** in both. The Hamilton ratios (16)
  for the ten extra parameters are 1.066 (def2-SVP) and 1.051 (def2-TZVP), against 1.016 needed
  at $`\alpha = 0.005`$.
- **The ADP model hardly moves the N–H bonds:** by at most 0.010 Å, two esds.
- **R(F) would mislead.** It ranks TLS+St level with free ADPs in def2-SVP (0.0178 and 0.0177)
  and ahead of them in def2-TZVP (0.0164 and 0.0166), where GoF and Hamilton's test say free is
  significantly better.
- **Cartesian functions fit worse in def2-SVP.** With six d functions in place of five the GoF
  of the free and TLS refinements in def2-SVP is higher by 0.09–0.13; in def2-TZVP the two differ
  by at most 0.01. No bond length moves by more than 0.004 Å, under one esd.

### Urea: ADPs against neutron

The neutron ADPs of urea at 123 K (Swaminathan, Craven and McMullan, 1984), scaled to the X-ray
data, are tabulated by Jayatilaka and Dittrich (2008, Table 6). The cell is tetragonal, so its
axes and Tonto's Cartesian axes coincide and the tensors compare component by component. Two
measures per atom. The first is the ratio of U_iso to the neutron U_iso, for the size. The second
is the similarity index of Whitten and Spackman (2006),

```math
S_{12} = 100 \left[ 1 - \frac{2^{3/2}\, \det(U_1^{-1} U_2^{-1})^{1/4}}{\det(U_1^{-1} + U_2^{-1})^{1/2}} \right],
```

which is 0 for identical displacement ellipsoids and grows as their shapes and orientations part.

For each refinement of the table above, its GoF and both measures for the two independent
hydrogens, H1 and H3.

| basis | ADP model | GoF | H1: U_iso ratio | H1: S12 | H3: U_iso ratio | H3: S12 |
|---|---|---|---|---|---|---|
| def2-SVP | free | 3.179 | 1.48 | 6.69 | 1.45 | 8.09 |
| def2-SVP | TLS | 3.750 | 0.93 | 1.54 | 0.98 | 2.81 |
| def2-SVP | TLS+St | 3.368 | 1.39 | 1.61 | 1.32 | 1.07 |
| def2-TZVP | free | 2.925 | 1.47 | 5.11 | 1.38 | 5.15 |
| def2-TZVP | TLS | 3.460 | 0.94 | 1.85 | 0.97 | 2.91 |
| def2-TZVP | TLS+St | 3.055 | 1.43 | 1.81 | 1.29 | 0.93 |

O, N and C agree with neutron in every refinement: U_iso ratios 0.99–1.02, S12 at most 0.03.

- **The ADP model decides the hydrogen ADPs**; the basis matters much less.
- **Free hydrogens are 38–48 % too large,** and their shapes are poor (S12 5.1–8.1).
- **TLS** gets the hydrogen sizes within 7 %, with S12 1.5–2.9.
- **TLS+St makes the hydrogens 29–43 % too large.** Their shapes are better than with TLS for
  H3 (S12 0.9–1.1 against 2.8–2.9) and alike for H1 (1.6–1.8 against 1.5–1.9).

So the model that fits the data best, free ADPs, gives the worst hydrogen ADPs. The stiff modes
of the crystal, added at their harmonic amplitudes and with no correlation to the rigid-body
motion, make the hydrogens too large.

### Urea: soft modes

The four softest internal modes of (17), with the molecular plane the mirror plane normal to
(1, −1, 0), and their harmonic amplitudes (6) at 123 K in atomic units ($`m_e^{1/2}`$ bohr)²:

| mode | ω /cm⁻¹ | motion | share of the motion in C, N and O | $`a_k^0`$ |
|---|---|---|---|---|
| 1 | 517 | NH₂ wag out of the plane, the two groups together | 0.21 | 213 |
| 2 | 573 | NH₂ wag out of the plane, the two groups opposite | 0.22 | 192 |
| 3 | 574 | in-plane N–C–N bend | 0.66 | 191 |
| 4 | 579 | in-plane C=O bend | 0.82 | 190 |

The share is the fraction of the mode's mass-weighted motion $`\sum_i |\mathbf{l}_{ik}|^2`$ carried by
the heavy atoms. The hydrogens move furthest in every mode, being lightest, so the share, not the
size of the displacements, says what kind of motion a mode is. The next mode, at 635 cm⁻¹, is an
NH₂ torsion.

The model TLS+St+So (10): the $`K`$ softest modes refined, uncorrelated, `soft_mode_restraint=`
0.5. The cutoff is 400 cm⁻¹ for $`K = 0`$, which puts every internal mode in $`U^{\rm high}`$, then
545, 574.0, 576.5 and 605 cm⁻¹ for $`K = 1`$ to 4. $`K = 0`$ is TLS+St, and "free" is the free-ADP
refinement, for comparison.

For each $`K`$: the parameter count, the effective count, the fit, AIC and BIC, and the
hydrogen ADPs against neutron (U_iso ratio, then S12).

| basis | $`K`$ | parameters | $`p_{\rm eff}`$ | GoF | $`\chi^2`$ | AIC | BIC | H1: U_iso ratio, S12 | H3: U_iso ratio, S12 |
|---|---|---|---|---|---|---|---|---|---|
| def2-SVP | 0 | 17 | 17.00 | 3.368 | 9076 | 9110 | 9190 | 1.39, 1.61 | 1.32, 1.07 |
| def2-SVP | 1 | 18 | 17.87 | 3.370 | 9076 | 9111 | 9195 | 1.38, 1.60 | 1.30, 0.98 |
| def2-SVP | 2 | 18 | 17.92 | 3.370 | 9076 | 9111 | 9196 | 1.38, 1.60 | 1.30, 0.98 |
| def2-SVP | 3 | 19 | 18.85 | 3.364 | 9030 | 9068 | 9156 | 1.36, 1.47 | 1.32, 1.12 |
| def2-SVP | 4 | 20 | 19.57 | 3.310 | 8732 | 8771 | 8863 | 1.38, 1.87 | 1.32, 1.10 |
| def2-SVP | free | 27 | 27.00 | 3.179 | 7985 | 8039 | 8166 | 1.48, 6.69 | 1.45, 8.09 |
| def2-TZVP | 0 | 17 | 17.00 | 3.055 | 7465 | 7499 | 7579 | 1.43, 1.81 | 1.29, 0.93 |
| def2-TZVP | 1 | 18 | 17.87 | 3.056 | 7463 | 7499 | 7583 | 1.41, 1.70 | 1.28, 0.85 |
| def2-TZVP | 2 | 18 | 17.92 | 3.056 | 7463 | 7499 | 7584 | 1.39, 1.70 | 1.28, 0.85 |
| def2-TZVP | 3 | 19 | 18.86 | 3.054 | 7443 | 7481 | 7569 | 1.40, 1.62 | 1.28, 0.90 |
| def2-TZVP | 4 | 20 | 19.58 | 3.013 | 7233 | 7272 | 7364 | 1.41, 1.88 | 1.28, 0.87 |
| def2-TZVP | free | 27 | 27.00 | 2.925 | 6758 | 6812 | 6939 | 1.47, 5.11 | 1.38, 5.15 |

Hamilton's test (16) at $`\alpha = 0.005`$, each model against the one before it:

| basis | from | to | added parameters | ratio $`\mathcal R`$ | needed | significant |
|---|---|---|---|---|---|---|
| def2-SVP | K = 0 | K = 1 | 1 | 1.0000 | 1.0049 | no |
| def2-SVP | K = 2 | K = 3 | 1 | 1.0025 | 1.0050 | no |
| def2-SVP | K = 3 | K = 4 | 1 | 1.0169 | 1.0050 | yes |
| def2-SVP | K = 4 | free | 7 | 1.0457 | 1.0129 | yes |
| def2-TZVP | K = 0 | K = 1 | 1 | 1.0001 | 1.0049 | no |
| def2-TZVP | K = 2 | K = 3 | 1 | 1.0014 | 1.0050 | no |
| def2-TZVP | K = 3 | K = 4 | 1 | 1.0144 | 1.0050 | yes |
| def2-TZVP | K = 4 | free | 7 | 1.0346 | 1.0129 | yes |

The refined amplitudes at $`K = 4`$, in atomic units:

| basis | mode | ω /cm⁻¹ | harmonic $`a_k^0`$ | refined $`a_k`$ | implied ω /cm⁻¹ |
|---|---|---|---|---|---|
| def2-SVP | 1 | 517 | 213 | 77(72) | 1420 |
| def2-SVP | 2 | 573 | 192 | 196(68) | 561 |
| def2-SVP | 3 | 574 | 191 | 273(92) | 409 |
| def2-SVP | 4 | 579 | 190 | 933(159) | 160 |
| def2-TZVP | 1 | 517 | 213 | 50(64) | 2215 |
| def2-TZVP | 2 | 573 | 192 | 194(61) | 569 |
| def2-TZVP | 3 | 574 | 191 | 277(83) | 403 |
| def2-TZVP | 4 | 579 | 190 | 806(144) | 176 |

- **Two wags refine as one.** $`K = 2`$ gives the same fit and parameter count as $`K = 1`$: the
  second wag's effect on the ADPs is a combination of the first wag's and the rigid-body
  motion's, although the two wags are different motions of different symmetry (§1.7). Both
  amplitudes are printed, but only one combination of them is determined.
- **Refining the wags does not help the isolated molecule.** $`K = 1`$ fits no better than
  $`K = 0`$, and the refined amplitude of the first wag, 191(129) in def2-SVP and 151(115) in
  def2-TZVP, agrees with the harmonic 213 within one esd.
- **The in-plane bends differ.** Mode 3 does not improve the fit. Mode 4 refines to four to five
  times its harmonic amplitude, an implied frequency near 170 cm⁻¹ instead of 579, and improves
  the fit significantly.
- **AIC and BIC agree with Hamilton's test.** They do not fall with the first wag and fall with
  the C=O bend. Both are lowest for free ADPs, which are still significantly better than $`K = 4`$.
- **The soft modes, uncorrelated, leave the hydrogens too large.** For every $`K`$ the U_iso
  ratios are 1.28–1.43 and S12 0.85–1.88.

So, for the isolated molecule, refining the soft modes without their correlations does not
bring the hydrogens to neutron. The next two sections add the crystal environment and the
correlations.

### Urea: the crystal environment

The density so far is that of an isolated molecule. The crystal around a molecule polarises its
density, most of all at the hydrogens, which make the hydrogen bonds. Two ways to include it:

- **cluster charges:** point charges and dipoles at the atoms of the surrounding molecules
  within 8 Å, made self-consistently from the molecule's own density (`use_SC_cluster_charges=`);
- **an explicit cluster:** the central molecule and the six it hydrogen-bonds to, all computed
  quantum mechanically (`create_cluster` with `radius= 2.5 Angstrom`). The Hirshfeld atoms of the
  central molecule are taken from the density of the whole cluster.

The first table uses def2-SVP and the Hirshfeld partition. B3LYP is the Gaussian form of the
functional (`b3lypgx`, `b3lypgc`).

For each method and environment, free ADPs and TLS+St: the fit, the N–H bond lengths, and
the hydrogen ADPs against neutron (U_iso ratio, then S12).

| method | environment | ADP model | parameters | GoF | N–H1 /Å | N–H3 /Å | H1: U_iso ratio, S12 | H3: U_iso ratio, S12 |
|---|---|---|---|---|---|---|---|---|
| RHF | isolated | free | 27 | 3.179 | 1.024(5) | 0.983(6) | 1.48, 6.69 | 1.45, 8.09 |
| RHF | isolated | TLS+St | 17 | 3.368 | 1.025(5) | 0.993(5) | 1.39, 1.61 | 1.32, 1.07 |
| RHF | cluster charges | free | 27 | 3.157 | 1.013(5) | 0.996(5) | 1.30, 3.45 | 1.27, 4.14 |
| RHF | cluster charges | TLS+St | 17 | 3.268 | 1.011(5) | 1.004(5) | 1.41, 1.69 | 1.30, 0.98 |
| RHF | 7-molecule cluster | free | 27 | 3.077 | 1.019(5) | 0.994(5) | 1.30, 2.29 | 1.26, 4.72 |
| RHF | 7-molecule cluster | TLS+St | 17 | 3.180 | 1.016(5) | 1.002(5) | 1.41, 1.78 | 1.29, 0.94 |
| B3LYP | isolated | free | 27 | 2.662 | 1.016(4) | 0.989(5) | 1.29, 3.81 | 1.34, 5.38 |
| B3LYP | isolated | TLS+St | 17 | 2.802 | 1.018(4) | 0.995(4) | 1.40, 1.66 | 1.31, 1.01 |
| B3LYP | cluster charges | free | 27 | 2.485 | 1.004(4) | 0.999(4) | 1.14, 1.70 | 1.18, 1.85 |
| B3LYP | cluster charges | TLS+St | 17 | 2.603 | 1.004(4) | 1.004(4) | 1.40, 1.67 | 1.31, 1.03 |
| B3LYP | 7-molecule cluster | free | 27 | 2.381 | 1.010(3) | 0.997(4) | 1.18, 1.99 | 1.19, 2.80 |
| B3LYP | 7-molecule cluster | TLS+St | 17 | 2.496 | 1.009(4) | 1.002(4) | 1.43, 1.87 | 1.28, 0.89 |
| neutron | | | | | 1.006 | 1.000 | 1, 0 | 1, 0 |

- **The environment brings the N–H bonds to neutron.** B3LYP with cluster charges gives N–H1
  1.004(4) and N–H3 0.999(4) Å with free ADPs, against neutron 1.006 and 1.000 Å.
- **B3LYP fits better than RHF**, by 0.5–0.7 in GoF, in every environment.
- **The explicit cluster fits better than cluster charges,** by 0.08–0.11 in GoF with both
  methods.
- **The environment brings the free hydrogen ADPs toward neutron.** S12 falls from 3.8–8.1 for the
  isolated molecule to 1.7–1.9 with B3LYP and cluster charges.
- **TLS+St gives nearly the same hydrogen ADPs in every case**: U_iso ratios 1.28–1.43,
  S12 0.89–1.87. They depend on the motion model, not on the density.
- **Free ADPs are significantly better than TLS+St in every case.** The Hamilton ratios (16)
  for the ten extra parameters are 1.040–1.066, against 1.016 needed.
- **RI-J with COSX** reproduces the exact 7-molecule RHF refinements to 0.0004 in GoF and every
  bond to 0.001 Å (checked with Cartesian functions).

**def2-TZVP in the crystal environment.** With cluster charges the integrals are exact; the
7-molecule cluster uses RI-J and COSX. For each method: free ADPs, TLS+St, and three soft
modes with their correlations (TLS+St+So+Co, $`K = 3`$); the number of parameters, the fit, the bond lengths, and the
hydrogen ADPs against neutron (U_iso ratio, then S12).

With cluster charges:

| method | ADP model | parameters | $`p_{\rm eff}`$ | GoF | N–H1 /Å | N–H3 /Å | C=O /Å | H1: U_iso ratio, S12 | H3: U_iso ratio, S12 |
|---|---|---|---|---|---|---|---|---|---|
| RHF | free | 27 | 27.0 | 2.620 | 1.013(4) | 1.000(4) | 1.2557(3) | 1.30, 3.36 | 1.19, 2.19 |
| RHF | TLS+St | 17 | 17.0 | 2.719 | 1.010(4) | 1.006(4) | 1.2556(3) | 1.45, 1.95 | 1.28, 0.85 |
| RHF | TLS+St+So+Co, K = 3 | 20 | 19.6 | 2.664 | 1.010(4) | 1.004(4) | 1.2556(3) | 1.25, 1.15 | 1.16, 0.36 |
| B3LYP | free | 27 | 27.0 | 2.038 | 0.998(3) | 0.996(3) | 1.2559(3) | 1.16, 0.91 | 1.14, 2.29 |
| B3LYP | TLS+St | 17 | 17.0 | 2.204 | 0.998(3) | 0.999(3) | 1.2557(3) | 1.46, 2.04 | 1.26, 0.81 |
| B3LYP | TLS+St+So+Co, K = 3 | 20 | 19.6 | 2.076 | 0.997(3) | 0.997(3) | 1.2558(3) | 1.18, 0.48 | 1.10, 0.17 |
| neutron | | | | | 1.006 | 1.000 | | 1, 0 | 1, 0 |

On the 7-molecule cluster:

| method | ADP model | parameters | $`p_{\rm eff}`$ | GoF | N–H1 /Å | N–H3 /Å | C=O /Å | H1: U_iso ratio, S12 | H3: U_iso ratio, S12 |
|---|---|---|---|---|---|---|---|---|---|
| RHF | free | 27 | 27.0 | 2.695 | 1.016(4) | 0.997(4) | 1.2554(3) | 1.29, 2.62 | 1.23, 2.75 |
| RHF | TLS+St | 17 | 17.0 | 2.790 | 1.013(4) | 1.003(4) | 1.2552(3) | 1.41, 1.77 | 1.30, 1.00 |
| RHF | TLS+St+So+Co, K = 3 | 20 | 19.6 | 2.742 | 1.013(4) | 1.001(4) | 1.2552(3) | 1.24, 1.09 | 1.19, 0.48 |
| B3LYP | free | 27 | 27.0 | 2.079 | 1.000(3) | 0.993(4) | 1.2556(3) | 1.16, 1.11 | 1.18, 2.99 |
| B3LYP | TLS+St | 17 | 17.0 | 2.238 | 1.000(3) | 0.996(4) | 1.2553(3) | 1.44, 1.89 | 1.29, 0.94 |
| B3LYP | TLS+St+So+Co, K = 3 | 20 | 19.6 | 2.130 | 0.999(3) | 0.994(3) | 1.2555(3) | 1.18, 0.50 | 1.13, 0.26 |
| neutron | | | | | 1.006 | 1.000 | | 1, 0 | 1, 0 |

- **B3LYP in def2-TZVP fits best of every refinement here:** GoF 2.038 with cluster charges and
  2.079 on the 7-molecule cluster, with free ADPs, against 2.485 and 2.381 in def2-SVP. Its N–H
  bonds are within 3 esd of neutron in every ADP model.
- **In def2-TZVP cluster charges fit a little better than the explicit cluster:** 2.620 against
  2.695 with RHF, 2.038 against 2.079 with B3LYP. In def2-SVP it is the other way round.
- **The basis matters as much as the environment:** for RHF on the cluster, def2-TZVP lowers GoF
  from 3.077 to 2.695 with free ADPs.
- **TLS+St+So+Co improves significantly on TLS+St in all four cases.** The Hamilton ratios for
  the three extra parameters are 1.020–1.064, against 1.0081 needed. Free ADPs are still
  significantly better than TLS+St+So+Co: 1.021–1.029 against 1.0129 needed.
- **One soft mode with its correlations is enough** for B3LYP with cluster charges. With the
  first wag alone (TLS+St+So+Co, $`K = 1`$) the GoF is 2.0825 with 18 parameters; the two further
  modes of $`K = 3`$ do not improve it significantly (Hamilton ratio 1.0044 against 1.0067
  needed).
- **The hydrogen ADPs are best with TLS+St+So+Co,** with S12 0.48 and 0.17 for B3LYP with cluster
  charges, and 0.50 and 0.26 on the cluster; 0.36–1.15 with RHF. TLS+St gives 0.81–2.04 and free
  ADPs 0.91–3.36.
- **The wags refine to more than their harmonic amplitudes.** With correlations, the first wag
  refines to 303(14)–316(20) against a harmonic 213, and the second to 369(19)–385(25) against
  192, in all four cases. These imply 358–371 and 302–313 cm⁻¹. The N–C–N bend is not determined
  with B3LYP, 12(117) and 10(120), and refines to 542(156) and 547(160) with RHF.

**The soft modes in the crystal environment,** in def2-SVP. The model TLS+St+So (10), uncorrelated,
for the same sequence of $`K`$ soft modes, with Σ held positive (§2.4). $`K = 0`$ is TLS+St. Each entry is GoF, with $`p_{\rm eff}`$ in brackets.

| method | environment | K = 0 | K = 1 | K = 2 | K = 3 | K = 4 | free |
|---|---|---|---|---|---|---|---|
| RHF | isolated | 3.368 (17.0) | 3.370 (17.9) | 3.370 (17.9) | 3.364 (18.9) | 3.310 (19.6) | 3.179 (27) |
| RHF | cluster charges | 3.268 (17.0) | 3.251 (17.0) | 3.247 (17.0) | 3.244 (17.9) | 3.223 (18.7) | 3.157 (27) |
| RHF | 7-molecule cluster | 3.180 (17.0) | 3.164 (17.0) | 3.161 (17.0) | 3.162 (17.9) | 3.143 (18.7) | 3.077 (27) |
| B3LYP | isolated | 2.802 (17.0) | 2.792 (17.0) | 2.791 (17.0) | 2.767 (17.9) | 2.759 (19.6) | 2.662 (27) |
| B3LYP | cluster charges | 2.603 (17.0) | 2.567 (17.0) | 2.557 (17.0) | 2.532 (17.0) | 2.534 (17.8) | 2.485 (27) |

- **Uncorrelated, the wags are pushed to zero.** In a crystal environment, and for the isolated
  molecule with B3LYP, the first wag's amplitude refines to zero or would be negative, against a
  harmonic 213. The positivity restraint holds it at zero, and $`p_{\rm eff}`$ stays at 17. Taking
  the wags out of the model in this way improves the fit significantly with cluster charges and
  on the cluster (Hamilton ratios 1.0067–1.0185 from $`K = 0`$ to $`K = 2`$, against 1.0049).
- **An in-plane bend is still wanted:** mode 4 with RHF, mode 3 with B3LYP. Each improves the fit
  significantly by Hamilton's test at $`\alpha = 0.005`$.

So the data do not want the wags at their harmonic amplitudes when the wags are uncorrelated
with the rigid-body motion. The next section shows they do want them, at larger amplitudes,
once the correlations are refined.

### Urea: correlations

The model TLS+St+So+Co (11): the same refinements with the soft modes' correlations refined
as well (§1.8). Its $`K = 0`$ case is TLS+St, in the tables above.

| method | environment | K | parameters | $`p_{\rm eff}`$ | GoF | H1: U_iso ratio, S12 | H3: U_iso ratio, S12 |
|---|---|---|---|---|---|---|---|
| RHF | isolated | 3 | 20 | 19.6 | 3.307 | 1.38, 2.16 | 1.32, 1.20 |
| RHF | cluster charges | 3 | 20 | 19.6 | 3.216 | 1.25, 1.14 | 1.20, 0.58 |
| RHF | 7-molecule cluster | 3 | 20 | 19.6 | 3.137 | 1.26, 1.22 | 1.18, 0.47 |
| B3LYP | isolated | 3 | 20 | 19.6 | 2.757 | 1.29, 1.08 | 1.24, 0.66 |
| B3LYP | cluster charges | 1 | 18 | 18.0 | 2.527 | 1.17, 0.57 | 1.14, 0.27 |
| B3LYP | cluster charges | 3 | 20 | 19.6 | 2.511 | 1.16, 0.42 | 1.14, 0.31 |
| B3LYP | cluster charges | 4 | 23 | 21.2 | 2.514 | 1.16, 0.38 | 1.14, 0.31 |
| B3LYP | 7-molecule cluster | 3 | 20 | 19.6 | 2.426 | 1.22, 0.63 | 1.14, 0.27 |

- **TLS+St+So+Co with $`K = 3`$ is the best motion model.** In every environment
  $`K = 3`$ with correlations is significantly better than $`K = 2`$; $`K = 4`$ is not better
  than $`K = 3`$.
- **In a crystal environment the first wag's correlations do most of the work.** With
  $`K = 1`$ the Hamilton ratio against TLS+St is 1.0308 for B3LYP with cluster charges, and
  1.0094 and 1.0087 for RHF with cluster charges and on the cluster, against 1.0049 needed. For the
  isolated molecule it is not significant.
- **B3LYP with cluster charges and $`K = 3`$ with correlations comes closest to free ADPs:** GoF
  2.511 with 20 parameters against 2.485 with 27. The Hamilton ratio is 1.0150 against 1.0129
  needed, so free ADPs are still significantly better. Its hydrogen ADPs are among the best of
  any def2-SVP refinement here: U_iso ratios 1.14–1.16, S12 0.31–0.42.
- **What the correlations say.** With one soft mode, B3LYP with cluster charges refines the
  first wag to 345(35), against a harmonic 213, correlated with the molecule's translation out of
  its plane ($`\rho = -0.39(4)`$ with $`t_x`$, $`+0.39(4)`$ with $`t_y`$) and with its tilt about the in-plane
  axis normal to C=O ($`\rho = 0.21(6)`$ with $`\lambda_x`$ and $`\lambda_y`$). The hydrogen ADPs fall
  while the wag's amplitude rises, so the wag carries the hydrogens back against the whole
  molecule's motion out of the plane, as expected when they are held by hydrogen bonds. In
  def2-TZVP with B3LYP and $`K = 3`$ the same correlations are −0.473(16) and 0.31(6) with cluster
  charges, −0.456(16) and 0.26(6) on the cluster. The second wag has the symmetry of libration
  about C=O and does not correlate with it: 0.01(2) in both.

### Urea: the crystal's own vibrations

The vibrations of crystalline urea were measured by inelastic neutron scattering (INS) and
calculated by periodic DFT by Johnson, Parlinski, Natkaniec and Hudson (2003). In the crystal:

- the lattice modes, the motion of whole molecules, reach 159 cm⁻¹ measured and about
  200 cm⁻¹ calculated; above them there are only internal modes;
- the NH₂ torsions, wags and rocks lie in two broad INS bands near 480 and 670 cm⁻¹, pushed up
  by the hydrogen bonds;
- no internal mode lies below about 416 cm⁻¹.

The harmonic amplitude (6) at 123 K is 230 at 480 cm⁻¹ and 164 at 670 cm⁻¹, in atomic units.
The wags of (17), at 517 and 573 cm⁻¹, lie between the two bands.

- **The wags refined with their correlations are larger than the crystal's harmonic NH₂
  modes.** Their implied frequencies, 300–370 cm⁻¹ in def2-TZVP, lie below both INS bands. Two
  causes act in this direction: the neighbours held fixed in (17) make the modes too stiff, and
  the anharmonic NH₂ motion of the crystal, which in a harmonic calculation lies too high
  (Johnson et al., 2003).
- **The large C=O-bend amplitude is not that bend's vibration.** Uncorrelated and for the
  isolated molecule it implies 160–176 cm⁻¹, where the crystal has lattice modes only. It stands
  for motion the model otherwise lacks.

### Urea: compared with NoMoRe

NoMoRe (§1.9) was first tested on urea at 123 K, against the X-ray data of Birkedal et al. (2004),
with the same periodic calculation from which (17) is taken.

**Urea, side by side.** With twelve refined modes, the mean similarity index of the hydrogen ADPs
to neutron is 1.00 from the B3LYP/6-31G(d,p) modes and 0.85 from B3LYP/TZP. Here it is 0.8–2.0
per hydrogen with TLS+St, and 0.17–0.63 with TLS+St+So+Co ($`K = 3`$) from B3LYP densities in a
crystal environment. The two refinements use different selections of the same measurement (1045
and 817 reflections) and different weights, so only the ADPs, not the fits, can be compared.

**The coupling of internal and whole-molecule motion.** NoMoRe's urea modes 4 and 5, at 41 and
63 cm⁻¹ in the calculation, combine the out-of-plane deformation of the NH₂ groups with libration
about the C=O axis. They refine to 72 and 91 cm⁻¹, against 71 cm⁻¹ from inelastic neutron
scattering (Lefebvre et al., 1975). NoMoRe takes this coupling from the periodic calculation.
Here it is refined, and it appears instead between the first wag and the out-of-plane
translation and tilt ("Urea: correlations").

### Urea: the rigid-body tensors

The rigid-body motion from def2-SVP, Hirshfeld, TLS+St, about the centre of mass (8
parameters on the mm2 site). The element in row $`a`$ and column $`b`$ of $`S`$ is $`S_{ab} = \langle \lambda_a t_b \rangle`$: rows go with the components of the rotation vector, columns with those of the translation.

```math
T = \begin{pmatrix} 0.01382(7) & -0.00028(9) & 0 \\ -0.00028(9) & 0.01382(7) & 0 \\ 0 & 0 & 0.00589(4) \end{pmatrix} \text{Å}^2, \qquad
L = \begin{pmatrix} 15.2(18) & 7.5(18) & 0 \\ 7.5(18) & 15.2(18) & 0 \\ 0 & 0 & 53(4) \end{pmatrix} \text{deg}^2,
```

```math
S = \begin{pmatrix} -0.12(2) & 0.06(2) & 0 \\ -0.06(2) & 0.12(2) & 0 \\ 0 & 0 & 0 \end{pmatrix} \text{Å deg}.
```

$`L`$ has eigenvalues 7.6, 23 and 53 deg², the largest about the C=O axis; the rms libration is 5.3°.
$`S`$ has zero trace.


### Urea: TFVC atoms in place of Hirshfeld atoms

The refinements of "Urea: the refinements compared" repeated with the topological fuzzy Voronoi
cell atoms of Salvador and Ramos-Cordoba, TFVC (`oc-tfvc`), in place of Hirshfeld atoms. The
partition is described in `docs/REPORT_ON_SALVADOR_MODELS.md`.

| basis | partition | ADP model | parameters | GoF | R(F) | N–H1 /Å | N–H3 /Å | C=O /Å | U_iso H1 / H3 /Å² |
|---|---|---|---|---|---|---|---|---|---|
| def2-SVP | TFVC | free | 27 | 3.461 | 0.0188 | 1.036(5) | 1.025(5) | 1.2556(4) | 0.049(4) / 0.042(2) |
| def2-SVP | TFVC | TLS | 17 | 3.815 | 0.0182 | 1.032(5) | 1.035(4) | 1.2564(5) | 0.0340(13) / 0.0331(12) |
| def2-SVP | TFVC | TLS+St | 17 | 3.555 | 0.0188 | 1.038(5) | 1.028(4) | 1.2559(4) | 0.0521(15) / 0.0433(13) |
| def2-TZVP | TFVC | free | 27 | 3.098 | 0.0170 | 1.032(4) | 1.017(4) | 1.2560(4) | 0.049(3) / 0.0399(19) |
| def2-TZVP | TFVC | TLS | 17 | 3.446 | 0.0166 | 1.027(4) | 1.024(4) | 1.2566(4) | 0.0348(12) / 0.0325(10) |
| def2-TZVP | TFVC | TLS+St | 17 | 3.175 | 0.0171 | 1.034(4) | 1.020(4) | 1.2561(4) | 0.0533(13) / 0.0423(11) |
| neutron | | | | | | 1.006 | 1.000 | | |

The same refinements against the neutron ADPs (U_iso ratio and S12, as before):

| basis | partition | ADP model | GoF | H1: U_iso ratio | H1: S12 | H3: U_iso ratio | H3: S12 |
|---|---|---|---|---|---|---|---|
| def2-SVP | TFVC | free | 3.461 | 1.36 | 3.42 | 1.26 | 1.18 |
| def2-SVP | TFVC | TLS | 3.815 | 0.93 | 1.69 | 0.99 | 2.74 |
| def2-SVP | TFVC | TLS+St | 3.555 | 1.43 | 1.85 | 1.30 | 0.96 |
| def2-TZVP | TFVC | free | 3.098 | 1.34 | 2.28 | 1.20 | 0.66 |
| def2-TZVP | TFVC | TLS | 3.446 | 0.95 | 1.81 | 0.98 | 2.82 |
| def2-TZVP | TFVC | TLS+St | 3.175 | 1.46 | 2.05 | 1.27 | 0.81 |

- **Hirshfeld atoms fit better than TFVC atoms** with free ADPs and with TLS+St. With TLS
  the two differ by less than 0.07 in GoF.
- **The ADP models rank as with Hirshfeld atoms.** TLS+St fits better than TLS, and free
  ADPs fit significantly better than TLS+St: Hamilton ratios 1.033 (def2-SVP) and 1.031
  (def2-TZVP), against 1.016 needed.
- **TFVC makes the N–H bonds 0.01–0.04 Å longer** than Hirshfeld does, further from neutron.
- **Free hydrogen ADPs have better shapes with TFVC** (S12 0.7–3.4, against 5.1–8.1 with
  Hirshfeld). With TLS and TLS+St the hydrogen ADPs are nearly the same with either
  partition: they depend on the motion model, not on the density.

### Urea: two-centre smearing

`partition_model= tc-tls`, which smears the density between two atoms by their joint motion from
this model, is compared with Hirshfeld atoms on urea in `docs/REPORT_ON_TC_TLS.md`.


## 6. Smearing the density between two atoms

The model of §1 gives the covariance of the displacements of any two atoms of the molecule, not
only each atom's own ADP. `partition_model= tc-tls` uses it to smear each product of basis
functions on two atoms by the motion of that product's own centre, with no partition of the
density into atoms. The theory, keywords, procedures and results are in
`docs/REPORT_ON_TC_TLS.md`.


## 7. What is not done yet, and directions

- The restraint-width check and the RI-J/COSX check of the correlations section, repeated with
  spherical functions.
- A molecule with a methyl torsion, where the first soft mode should be the torsion.
- T, L and S reported at the centre of reaction as well as at the centre of mass.
- An ORCA Hessian reader.
- One TLS group per fragment only; no segmented (attached-group) TLS.
- Targets for Σ from the crystal's covariance. The urea results take $`U^{\rm high}`$ and the soft
  modes from the block (17) of the periodic force constants, with the neighbours held fixed. The
  covariance of all the atoms follows from the same calculation by (6) and (7); its block for one
  molecule keeps the neighbours moving. Expressed in the coordinates
  $`(\mathbf{t}, \boldsymbol\lambda, Q_1, \dots, Q_K)`$, it gives a full harmonic $`\Sigma^0`$. Its
  off-diagonal elements would replace the target 0 of the cross-term restraint (§2.4), and the width
  $`f_\rho`$ could come from how much they change from one environment to another.
- The cluster Hessian (18) at a cluster geometry relaxed within the mm2 site symmetry, in
  place of the periodic one. The neighbours follow the central molecule by the crystal's symmetry
  and the cell stays fixed, so the gradient term is gone and the block is computed at a minimum.

**Anharmonic motion.** In a crystal the soft modes are anharmonic, and this matters most for
their amplitudes. Where the potential flattens away from the minimum, a mode's amplitude is
larger than the harmonic value (6) at the curvature. In urea a harmonic periodic calculation
places the NH₂ band near 480 cm⁻¹ too high, and displacements of 0.08 Å in the force calculation
bring it onto the measured band (Johnson et al., 2003). Anharmonic motion also makes the
displacement distribution non-Gaussian, the hydrogens moving on arcs; a U tensor takes this up
as an effective value. TLS, for its part, is the mean-square motion of a rigid molecule averaged
over all the phonons, whatever their dispersion; NoMoRe at the Γ point approximates that average
with fixed lattice-mode shapes, which its authors give as the likely reason its fit falls short of
free ADPs. The directions:

- **Target the anharmonic amplitude.** Scan the energy along each soft mode, out to two or three
  times its zero-point spread, and solve the one-dimensional Schrödinger equation on that curve.
  The thermal average at the data's temperature gives $`\langle Q_k^2\rangle`$ directly, anharmonic and
  quantum, with no frequency needed; it is finite for a double well, where the harmonic
  frequency is imaginary. A few SCFs per mode, far fewer than a Hessian.
- **Scan in the crystal environment,** with cluster charges, or with the central molecule moved
  inside the cluster and its neighbours held fixed. The hydrogen bonds should then make the NH₂
  wags single-well, as the INS shows, and give anharmonic restraint targets for them.
- **Scan wags and torsions in their angle,** not along the straight-line normal coordinate,
  which at large amplitude stretches the N–H bonds and makes the mode look stiffer. The same holds
  for a finite-difference Hessian with large Cartesian steps: a step $`h`$ measures the curvature
  averaged over $`\pm h`$, an effective force constant $`k + \gamma h^2/12`$ for a quartic term
  $`\gamma x^4/24`$, which is useful only if the steps follow the arcs the atoms move on.
- Two nearly degenerate soft modes, such as the two wags, may need a two-dimensional scan.

**Static disorder.** Defects, dislocations, strain and misoriented domains displace atoms
without motion, and add to what is measured: $`U_{\rm obs} = U_{\rm thermal} + U_{\rm static}`$. At one
temperature the two cannot be told apart. Static disorder mostly displaces or tilts whole
molecules, so in this model it goes into T and L, not into the internal modes. The X-ray and
neutron data come from different crystals, and their static parts can differ; scaling the
neutron ADPs to the X-ray data removes an overall difference only. Thermal diffuse scattering in
the X-ray data, which biases ADPs low, and extinction or absorption in the neutron data are
further experimental errors to keep in mind (Jayatilaka and Dittrich, 2008). The direction:

- **Separate them by temperature.** The static part does not change with temperature; the
  thermal part follows (6) for each mode. Refining the model against data at several
  temperatures gives both, and whatever remains at $`\Theta \to 0`$ beyond zero-point motion is
  static.


## References

- V. Schomaker and K. N. Trueblood, *Acta Cryst.* B24, 63 (1968): rigid-body motion, T, L, S.
- A. P. Scott and L. Radom, *J. Phys. Chem.* 100, 16502 (1996): harmonic frequency scale factors.
- W. C. Hamilton, *Acta Cryst.* 18, 502 (1965): significance tests on the crystallographic R factor.
- S. Swaminathan, B. M. Craven and R. K. McMullan, *Acta Cryst.* B40, 300 (1984): urea, neutron, 123 K.
- D. Jayatilaka and B. Dittrich, *Acta Cryst.* A64, 383 (2008): Hirshfeld atom refinement;
  Table 6 gives the urea neutron ADPs used here.
- A. E. Whitten and M. A. Spackman, *Acta Cryst.* B62, 875 (2006): the S12 similarity index.
- M. R. Johnson, K. Parlinski, I. Natkaniec and B. S. Hudson, *Chem. Phys.* 291, 53 (2003): INS and
  periodic DFT of crystalline urea.
- A. A. Hoser and A. Ø. Madsen, *Acta Cryst.* A72, 206 (2016): normal-mode refinement (NoMoRe),
  theory and urea; A73, 102 (2017): L-alanine, naphthalene and xylitol.
- H. Butkiewicz, M. Chodkiewicz, A. Ø. Madsen and A. A. Hoser, *IUCrJ* 12, 123 (2025): NoMoRe with
  aspherical atoms (AAM_NoMoRe).
- H. Birkedal, D. Madsen, R. H. Mathiesen, K. Knudsen, H.-P. Weber, P. Pattison and
  D. Schwarzenbach, *Acta Cryst.* A60, 371 (2004): urea, synchrotron X-ray data, 123 K.
- J. Lefebvre, M. More, P. Fouret, B. Hennion and R. Currat, *J. Phys. C* 8, 2011 (1975): urea,
  lattice dynamics from inelastic neutron scattering.
