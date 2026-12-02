# Task: the atom shape that minimises the rigid-atom error

**LATER (Dylan, 2026-12-02): after the TFVC paper. Not counted as open.**

Working document: the idea, why it is cheap to test, and the first steps. It came out of
reading Section 5.3 of the TFVC paper, where a TFVC atom has one cut plane per bond and its
own and neighbour errors seem tied to each other.

## 1. The rigid-atom error depends only on the atom at rest

Let $`\rho`$ be the molecular density and $`w_A`$ the weight of atom $`A`$, with
$`\sum_A w_A = 1`$, so that the atom's density is $`\rho_A = w_A\rho`$. When nucleus $`A`$
moves, the whole density changes by $`\mathbf{d}_A = \partial\rho/\partial\mathbf{R}_A`$. That
change is fixed by the wavefunction and is the same for every partition. The paper splits it
into the change of atom $`A`$ itself, $`\mathbf{D}_A = \partial\rho_A/\partial\mathbf{R}_A`$, and
the change of its neighbours, $`\mathbf{D}_{\neq A} = \sum_{B\neq A}\partial\rho_B/\partial\mathbf{R}_A`$.
Because the weights sum to one,

```math
\mathbf{D}_A + \mathbf{D}_{\neq A} = \mathbf{d}_A \qquad (1)
```

exactly, whatever the weights. The rigid atom moves its static density, so its change is
$`\mathbf{m}_A = -\nabla\rho_A`$, and the rigid-atom error of the paper is

```math
\varepsilon_A = \frac{\int |\mathbf{d}_A + \nabla\rho_A|^2\, d\mathbf{r}}{\int |\mathbf{d}_A|^2\, d\mathbf{r}} \qquad (2)
```

So the partition affects $`\varepsilon_A`$ only through $`\rho_A`$, the atom at rest. How the
walls move when $`A`$ moves cancels out of the total. It only moves error between the own part
$`\varepsilon_A^{\rm own}`$ (from $`\mathbf{D}_A - \mathbf{m}_A`$) and the neighbour part
$`\varepsilon_A^{\rm nb}`$ (from $`\mathbf{D}_{\neq A}`$), which is why those two do not add up to
$`\varepsilon_A`$ and seem tied together. The split is a diagnostic; only $`\varepsilon_A`$ is
something a partition can lower.

## 2. The question

A TFVC atom has one cut plane per bond, softened by the stiffness $`k`$. Can a richer boundary
give a hydrogen atom a smaller $`\varepsilon_A`$? Two results in the paper suggest so:

- the hydrogen error falls as the wall softens, from $`k = 4`$ to $`k = 1`$, and the best wall lies
  between the density and potential minima;
- the Hirshfeld hydrogen atom, smooth and overlapping its neighbours, is the most rigid of the 13
  models.

Both point to a wider, probably asymmetric, boundary than one plane gives.

## 3. What to test

1. **Two cut planes per bond.** The weight falls from one to zero between two planes, so the
   position and the width of the boundary, and its asymmetry, are set independently. Also try a
   single plane with $`k < 1`$, which has not been scanned.
2. **The lowest error any partition can reach.** Minimise eq. (2) directly over the shape of
   $`w_A`$, with $`0 \le w_A \le 1`$ and $`\sum_A w_A = 1`$. This is the optimum wall
   $`r^{\rm opt}_A`$ discussed for the paper. The weights are coupled, so lowering the hydrogen
   error can raise its neighbour's: minimise a sum over atoms, or the ADP-weighted error, and
   check that the heavy atoms stay nearly rigid.

## 4. Why it is cheap

$`\mathbf{d}_A`$ comes from the finite-difference SCFs and does not depend on the partition.
`MOLECULE.HAR:put_TFVC_atom_nonrigidity` already computes it on the molecular grid (`dd`). Once it
is stored, each candidate weight costs only $`\rho_A = w_A\rho`$, its gradient and the two integrals
of eq. (2), with no new SCFs. Start with isolated urea, B3LYP/def2-TZVP, on its N–H bonds; the
wall-scan machinery (`put_tfvc_wall_scans`) already moves one wall along a bond.

## 5. Cautions

- The paper's point stands: the rigid-atom model is best judged by its own criterion. A smaller
  $`\varepsilon_A`$ need not bring the refined structure closer to neutron.
- Compare over the data as well as in real space ($`\tilde\varepsilon_A`$, paper Section 2.9).
- Any new partition must still be usable for the whole molecule in one refinement.
