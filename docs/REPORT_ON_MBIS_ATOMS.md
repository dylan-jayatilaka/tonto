# MBIS atoms: the partition, its rigidity, and refinement with it

Tonto can divide a molecular density into minimal-basis iterative stockholder (MBIS) atoms,
measure how rigidly such an atom follows its nucleus, and refine a crystal structure with
their form factors. This page gives the equations, the keywords, the routines, and results
for urea and L-alanine.

## 1. Summary

- **The MBIS atom is a Hirshfeld atom whose free atoms are replaced by fitted shells.** The
  shells are spherical exponentials fitted to the molecular density itself, so the atoms carry
  the charges of the molecule rather than being neutral.
- **It is slightly less rigid than the Hirshfeld atom.** A rigid MBIS hydrogen atom on nitrogen
  misses 32–33% of the change of its density when the nucleus moves, against 28–30% for the
  Hirshfeld atom. That puts it with the soft Salvador (TFVC) atoms.
- **It fits X-ray data slightly worse than the Hirshfeld atom, and gives longer N–H bonds**, by
  1 to 6 mÅ. C–H bonds and bonds between non-hydrogen atoms do not change.

## 2. Background

In Hirshfeld atom refinement the density of atom $`A`$ in the molecule is
$`\rho_A(\mathbf r) = w_A(\mathbf r)\,\rho(\mathbf r)`$, where $`\rho`$ is the molecular
density and the weights $`w_A`$ add to one. Hirshfeld's weight is the atom's share of the
promolecule, the sum of spherical free-atom densities. The free atoms are neutral, and the
Hirshfeld atoms come out with small charges.

Iterative stockholder methods replace the free atoms by spherical *pro-atoms* that are made to
agree with the atoms they define. In the MBIS method of Verstraelen *et al.* the pro-atom is a
small sum of exponential shells whose populations and widths are fitted to the molecular
density. Nielsen, Kleemiss, Iversen and Jensen refined crystal structures with MBIS atoms, and
with an ellipsoidal extension of them (EMBIS), and reported polar X–H bonds closer to neutron
values than Hirshfeld atom refinement gives, with the same R factors. The ellipsoidal extension
is not in Tonto: those authors found that it changes little.

## 3. The equations

Atom $`A`$, with its nucleus at $`\mathbf R_A`$, has $`n_A`$ shells: one for each principal
quantum number that its neutral free atom occupies (H and He one; Li to Ne two; Na to Ar
three; and so on). Shell $`i`$ has a population $`N_{Ai}`$ and a width $`\sigma_{Ai}`$, and is
a normalised exponential:

```math
\rho^0_{Ai}(\mathbf r) = \frac{N_{Ai}}{8\pi\sigma_{Ai}^3}\,\exp\!\left(-\frac{|\mathbf r-\mathbf R_A|}{\sigma_{Ai}}\right) . \qquad (1)
```

The pro-atom is the sum of its shells, and the promolecule the sum of the pro-atoms:

```math
\rho^0_A(\mathbf r) = \sum_{i=1}^{n_A} \rho^0_{Ai}(\mathbf r), \qquad \rho^0(\mathbf r) = \sum_A \rho^0_A(\mathbf r) . \qquad (2)
```

The populations and widths are those that minimise the information lost when the promolecule
stands for the molecular density,

```math
\int \rho(\mathbf r)\,\ln\frac{\rho(\mathbf r)}{\rho^0(\mathbf r)}\,d\mathbf r , \qquad (3)
```

with the populations adding to the number of electrons. Setting the derivatives to zero gives
two conditions on each shell, written with the share of the shell in the promolecule,
$`w_{Ai} = \rho^0_{Ai}/\rho^0`$:

```math
N_{Ai} = \int \rho(\mathbf r)\, w_{Ai}(\mathbf r)\, d\mathbf r , \qquad (4)
```

```math
\sigma_{Ai} = \frac{1}{3N_{Ai}} \int \rho(\mathbf r)\, w_{Ai}(\mathbf r)\, |\mathbf r-\mathbf R_A|\, d\mathbf r . \qquad (5)
```

The right-hand sides depend on the populations and widths through $`w_{Ai}`$, so eqs. (4) and
(5) are solved by iteration: the weights are made from the current shells, the integrals give
new shells, and this is repeated until no population changes by more than $`10^{-8}`$. It is
not a least-squares fit, and needs no solver. The weight of the atom is then the stockholder
weight with the MBIS pro-atoms, and its charge follows from its populations ($`Z_A`$ is the
nuclear charge):

```math
w_A(\mathbf r) = \frac{\rho^0_A(\mathbf r)}{\rho^0(\mathbf r)} , \qquad q_A = Z_A - \sum_{i=1}^{n_A} N_{Ai} . \qquad (6)
```

Everything else is as for the Hirshfeld atom: the form factor of the atom is the Fourier
transform of $`w_A\rho`$, made on the same grid.

## 4. How it works in Tonto

- **The fit** is made on the molecular integration grid (`becke_grid=`), from the restricted
  density matrix. Every shell starts with an equal part of the atom's electrons, and the
  starting inverse widths run geometrically from $`2Z_A`$ for the innermost shell to 2 for the
  outermost. A later fit starts from the shells the atoms already have. The run stops with an
  error if 20000 iterations do not converge it; urea needs about 130.
- **In a refinement** the shells are fitted again to the density before each calculation of
  the form factors, and the cluster charges and multipoles of the surroundings are made with
  the same weights.
- **In the rigidity test** the shells are fitted once, at the starting geometry, and then move
  rigidly with their nuclei while the nuclei are displaced, exactly as the free atoms of the
  Hirshfeld atom do. The change of the populations and widths with the nuclear positions is
  left out: an atom whose shells are refitted at every geometry is no longer a rigid atom.

## 5. Keywords

| keyword | where | what it does |
|---|---|---|
| `partition_model= oc-mbis` (also `mbis`) | `crystal= { xray_data= { ... } }` | Structure factors and refinement with MBIS atoms |
| `put_mbis_proatoms` | main keyword list, after `scf` | Fits the shells to the SCF density and prints each atom's charge and the population and width of each shell |
| `put_tfvc_atom_nonrigidity` | main keyword list | The rigid-atom error of every atom model; the MBIS atom is now the last model, after the Hirshfeld atom |

A refinement with MBIS atoms differs from a Hirshfeld atom refinement by one line:

```
crystal= {
   xray_data= {
      partition_model= oc-mbis
      ...
   }
}
...
scf
put_mbis_proatoms          ! optional: print the fitted shells
refine_Hirshfeld_atoms
```

The test job `tests/short/nh3_rhf_DZP_HAR_MBIS` is a complete example on ammonia.

## 6. Where it is implemented

| file | what |
|---|---|
| `types.foo` | `ATOM` components `MBIS_population` and `MBIS_width`, one entry per shell |
| `molecule.rho.foo` | `make_MBIS_proatoms` (the fit, eqs. 4 and 5); `n_MBIS_shells`; `add_MBIS_proatom` (eq. 2 at a set of points); `make_MBIS_atom_weight` (eq. 6); `put_MBIS_proatoms`; `uses_MBIS_proatoms`. Both versions of `make_stockholder_atom_weight` return the MBIS weight when `uses_MBIS_proatoms` is true, so every Hirshfeld routine serves MBIS atoms unchanged. The form-factor routine fits the shells for `oc-mbis` and then calls `make_Hirshfeld_atom_FFs` |
| `molecule.har.foo` | `put_TFVC_atom_nonrigidity` and `make_model_atom_weight`: the MBIS atom as one more model |
| `molecule.scf.foo` | `oc-mbis` in the atom information made before an SCF with cluster charges, and in the structure factors |
| `molecule.main.foo` | the keyword `put_mbis_proatoms` |
| `diffraction_data.set.foo`, `diffraction_data.read.foo`, `crystal.foo` | the partition model names `oc-mbis` and `mbis` |

## 7. Results

All with r2SCAN/def2-TZVP.

**Charges.** The MBIS charges of the isolated urea molecule are −0.72 (O), −1.01 (N), +1.06 (C),
and +0.40 and +0.44 (H): several times the Hirshfeld charges. The populations add to the number
of electrons to $`5\times10^{-5}`$.

**Rigidity.** The rigid-atom error $`\varepsilon_A`$ is the squared norm of the part of the
change of the atom's density, when its nucleus moves, that a rigid atom does not give, divided
by the squared norm of the whole change, averaged over the directions of the motion; its square
root is the fraction missed. It is defined in section 7 of
[REPORT_ON_SALVADOR_MODELS.md](REPORT_ON_SALVADOR_MODELS.md). The table gives the mean
$`\varepsilon_A`$ over the hydrogen atoms on nitrogen and on carbon, and the largest over the
other atoms, for the isolated molecule.

| crystal | atom model | H on N | H on C | largest, non-hydrogen |
|---|---|---|---|---|
| urea | Hirshfeld | 0.092 | – | 0.32 × 10⁻⁴ |
| urea | MBIS | 0.109 | – | 0.35 × 10⁻⁴ |
| L-alanine | Hirshfeld | 0.081 | 0.057 | 0.30 × 10⁻⁴ |
| L-alanine | MBIS | 0.100 | 0.069 | 0.31 × 10⁻⁴ |

The MBIS atom is a little less rigid than the Hirshfeld atom for every kind of atom. When all
the nuclei are moved by the same step the MBIS atoms translate exactly, as the Hirshfeld atoms
do.

**Refinement.** Molecule in a self-consistent cluster of charges and multipoles; deviations of
the N–H bond lengths from the neutron values.

| crystal | atom model | GoF | N–H, mean deviation / mÅ | N–H, mean absolute deviation / mÅ |
|---|---|---|---|---|
| urea | Hirshfeld | 2.006 | +0.3 | 2.7 |
| urea | MBIS | 2.053 | +3.5 | 4.6 |
| L-alanine | Hirshfeld | 1.075 | −17.4 | 17.4 |
| L-alanine | MBIS | 1.079 | −11.8 | 13.8 |

MBIS atoms fit slightly worse than Hirshfeld atoms in both crystals. They lengthen every N–H
bond, by 1 to 6 mÅ, which helps in L-alanine, where the Hirshfeld bonds are too short, and not
in urea. The C–H bonds and the bonds between non-hydrogen atoms change by at most 2 mÅ.

## 8. What is not done

- The ellipsoidal atoms (EMBIS).
- Shells refitted at each displaced geometry in the rigidity test (section 4).
- Unrestricted densities: the fit needs a restricted density matrix.
- A check of the charges against another MBIS program.
- With cluster charges, those of the first SCF are made with Hirshfeld weights, because the
  shells do not exist until a density does. Later cycles use the MBIS weights.

## References

- T. Verstraelen, S. Vandenbrande, F. Heidar-Zadeh, L. Vanduyfhuys, V. Van Speybroeck,
  M. Waroquier and P. W. Ayers, *J. Chem. Theory Comput.* **12**, 3894 (2016).
- Nielsen, Kleemiss, Iversen and Jensen, *IUCrJ* **14** (2027), doi:10.1107/S2052252526010808.
- F. L. Hirshfeld, *Theor. Chim. Acta* **44**, 129 (1977).
