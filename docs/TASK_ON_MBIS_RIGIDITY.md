# Task: MBIS atoms in Tonto, their rigidity first, then their form factors

Working document (plan and log). Branch `mbis-rigidity`, worktree `~/tonto-wt/mbis-rigidity`, made from
`develop` 610e560b on 9 Dec 2026.

## Why

Nielsen, Kleemiss, Iversen & Jensen, *IUCrJ* **14** (2027), doi:10.1107/S2052252526010808
(`~/Dropbox/manuscripts/Nielsen_2027_IUCrJ_pen5015.pdf`), refine with minimal-basis iterative
stockholder (MBIS) atoms (Verstraelen *et al.*, *J. Chem. Theory Comput.* **12**, 3894 (2016)) and an
ellipsoidal extension (EMBIS). They report:
- polar X–H bonds closer to neutron than HAR (RMS deviation 17.6 against 21.3 mÅ);
- larger atomic charges than Hirshfeld;
- R factors identical to HAR;
- an ellipsoidal pro-atom changes nothing that matters (17.5 mÅ).

The TFVC paper now cites them (Introduction, and the Discussion paragraph "Atomic charges and the
polar X–H bonds"). Dylan wants to know first **how rigid an MBIS atom is**, by the paper's rigid-atom
error $`\varepsilon_A`$, beside the 12 TFVC atoms and the Hirshfeld atom; then to refine with MBIS
form factors.

## Decisions (Dylan, 9 Dec 2026)

1. **Rigidity of the frozen MBIS atom only.** The MBIS pro-atom parameters are fitted once, to the
   density at the reference geometry, and carried rigidly with the nuclei in the finite differences,
   exactly as the free atoms of the Hirshfeld atom are carried. This is the rigid-atom test of the
   paper.
2. **Refitting the pro-atoms at each displaced geometry is out of scope.** That would include the
   response of the pro-atoms to the motion. It belongs with the tc-tls averaging work (atoms whose
   density changes as the nuclei move), a later and wider scope.
3. **MBIS form factors are wanted** (stage 3). In a refinement MBIS is defined by fitting the
   pro-atoms to the current density, so they are refitted at each SCF. That is not the same as
   refitting at displaced geometries in decision 2.
4. EMBIS (ellipsoidal shells) is not planned: Nielsen *et al.* find it adds nothing over MBIS.

## The MBIS atom

Each atom $`A`$ at $`\mathbf{R}_A`$ has $`n_A`$ shells, one for each principal quantum number of its
occupied orbitals (H, He: 1; Li to Ne: 2; Na to Ar: 3). Shell $`i`$ is a normalised exponential of
population $`N_{Ai}`$ and width $`\sigma_{Ai}`$:

```math
\rho^0_{Ai}(\mathbf{r}) = \frac{N_{Ai}}{8\pi\sigma_{Ai}^3}\,\exp\!\left(-\frac{|\mathbf{r}-\mathbf{R}_A|}{\sigma_{Ai}}\right) \qquad (1)
```

The pro-atom is $`\rho^0_A = \sum_i \rho^0_{Ai}`$, and the promolecule is
$`\rho^0 = \sum_A \rho^0_A`$. The parameters minimise the Kullback–Leibler loss
$`\int \rho \ln(\rho/\rho^0)\,d\mathbf{r}`$ with $`\sum_{Ai} N_{Ai} = N`$, the number of electrons.
The stationarity conditions give a fixed-point iteration. With the shell weight
$`w_{Ai} = \rho^0_{Ai}/\rho^0`$, evaluated with the current parameters:

```math
N_{Ai} \leftarrow \int \rho\, w_{Ai}\, d\mathbf{r} \qquad (2)
```

```math
\sigma_{Ai} \leftarrow \frac{1}{3N_{Ai}} \int \rho\, w_{Ai}\, |\mathbf{r}-\mathbf{R}_A|\, d\mathbf{r} \qquad (3)
```

These are iterated until the largest change in any $`N_{Ai}`$ falls below a threshold (say
$`10^{-8}`$). This is not a least-squares fit; no solver is needed. The atom weight used for form
factors and for $`\varepsilon_A`$ is the stockholder weight with MBIS pro-atoms:

```math
w_A(\mathbf{r}) = \frac{\rho^0_A(\mathbf{r})}{\rho^0(\mathbf{r})} \qquad (4)
```

The MBIS charge is $`q_A = Z_A - \sum_i N_{Ai}`$; $`\int \rho\, w_A = \sum_i N_{Ai}`$ at
convergence, which is a check.

**Starting values**, from Verstraelen *et al.*: the shell populations of the neutral free atom
filled by shells (H: 1; C: 2, 4; N: 2, 5; O: 2, 6), and widths spread geometrically from about
$`1/(2Z)`$ bohr for the core shell to about 1 bohr for the valence shell. Check the paper's
initialisation before coding; convergence can be slow (hundreds of iterations) but each one is
cheap.

## Plan

### Stage 1: fit the MBIS pro-atoms

- Two components on `ATOM` (`types.foo`, a line each): `MBIS_population :: VEC{REAL}@` and
  `MBIS_width :: VEC{REAL}@`, one entry per shell, as Dylan suggested.
- `MOLECULE.RHO:make_MBIS_proatoms`: the iteration (2)–(3) on the molecular Becke grid, from
  `.make_ED_grid_r` on that grid. It puts the shell populations and widths, the charges, the
  number of iterations and the final change.
- `MOLECULE.RHO:make_MBIS_atom_weight(W,a,pt)`: eq. (4) at points `pt`, from the stored
  parameters and the current nuclear positions. Copy the shape of `make_stockholder_atom_weight`.
- Checks:
  - $`\sum_{Ai} N_{Ai} = N`$;
  - $`\int \rho\, w_A = \sum_i N_{Ai}`$;
  - the grid level changes the charges by less than $`10^{-4}`$;
  - the charges of water or urea against an outside MBIS code. The PySCF venv
    (see the libxc notes in TASKS_AND_HISTORY.md) could take Verstraelen's `denspart` package, but **ask Dylan
    before installing anything**.
- A keyword to run it alone and print the table (`put_MBIS_charges` or similar), for testing.

### Stage 2: the rigid-atom error of the frozen MBIS atom (the main goal)

`MOLECULE.HAR:put_TFVC_atom_nonrigidity` (molecule.har.foo, about line 980 on develop) already does
six SCFs per atom with the nucleus moved by ±0.01 bohr, and evaluates every atom model's $`\varepsilon_A`$
from the same SCFs through `make_model_atom_weight(W,a,pt,q,chis,stiffs)`, whose last model is the
Hirshfeld atom.

- Add the frozen MBIS atom as one more model (`n_mod + 1`). Fit the pro-atoms once at the reference
  geometry, before the displaced SCFs, and keep the parameters fixed. `make_model_atom_weight` calls
  `make_MBIS_atom_weight` for that model. Because the weight reads the current nuclear positions,
  the shells move with the nuclei, as the Hirshfeld free atoms do.
- Name it "MBIS atom" in `put_TFVC_atom_nonrigidity_tables`.
- **Checks:**
  - the translation sum rule (`put_translation_sum_rule`) must hold for the frozen MBIS atom as it
    does for the Hirshfeld atom, since rigidly carried pro-atoms translate exactly;
  - the TFVC and Hirshfeld numbers must be unchanged.
- **Runs:** the same inputs as the paper's `tab:eps` (`~/tonto-runs/2026-11-28_atom_nonrigidity_all/r2scan/*`:
  r²SCAN/def2-TZVP, isolated molecule at the refined TFVC(ρ,4) geometry), urea first, then L-alanine,
  xylitol and GlyAla. New run folder `~/tonto-runs/<date>_mbis_rigidity` with a README.
- **Result to report:** $`\varepsilon_A`$ of the MBIS hydrogen and heavy atoms against the Hirshfeld
  atom (polar H about 0.30, the most rigid so far) and the soft TFVC atoms. Also the MBIS charges
  against the Hirshfeld and TFVC charges (SI table of charges). Nielsen *et al.* link the better X–H
  bonds to the larger charges; the paper's new Discussion paragraph links bond length to charge,
  not rigidity.

### Stage 3: MBIS form factors and refinement

- Partition model `oc-mbis` in the form-factor dispatch (molecule.rho.foo, the
  `select case (.crystal.xray_data.partition_model)` near line 5920). The form factors are those of
  the Hirshfeld atom with eq. (4) as the weight, so copy `make_Hirshfeld_atom_FFs` and swap the
  weight.
- Refit the MBIS pro-atoms after every SCF of the refinement (decision 3), starting from the last
  parameters so that few iterations are needed.
- Checks:
  - $`f_A(\mathbf{0}) = \sum_i N_{Ai}`$;
  - a urea refinement converges;
  - with every pro-atom fixed at its free-atom density the form factors reduce to the Hirshfeld
    ones (a useful code check, if cheap to arrange).
- Add the MBIS atom to the paper's refinement comparison if the result is worth it (Dylan
  decides). Use the final-rerun settings (the TFVC paper tracker, stage 2 settings).

### Out of scope

- Refitting at displaced geometries (decision 2): later, with tc-tls.
- EMBIS (decision 4).
- MPI: run serial first; check for `PARALLEL_*` reductions only if the fit is put inside one.

## House rules for this branch

- Ask Dylan before every `make` or `ctest`. Release build in this worktree only, one writer
  (`pgrep -fl "make|ctest|tonto"` first). Jobs with `OPENBLAS_NUM_THREADS=1 OMP_NUM_THREADS=1`.
- No two names in one procedure differing only in case (rule 1 of CLAUDE.md): `N`/`n`, `W`/`w`,
  `S`/`s` are tempting here.
- Atomic units inside; convert only on output.
- Short suite before any merge to `develop`; re-bless only intended output changes, on achari2.

## Log

- 2026-12-09: task written; worktree made from develop 610e560b. Nothing built yet.
- 2026-12-09: stages 1 to 3 coded (uncommitted): `ATOM` components `MBIS_population`, `MBIS_width`;
  `MOLECULE.RHO:make_MBIS_proatoms`, `n_MBIS_shells`, `add_MBIS_proatom`, `make_MBIS_atom_weight`,
  `put_MBIS_proatoms` (keyword `put_mbis_proatoms`), `uses_MBIS_proatoms`; the frozen MBIS atom is model 14 of
  `put_TFVC_atom_nonrigidity`; `partition_model= oc-mbis` (alias `mbis`) goes through the Hirshfeld routines, with
  `make_stockholder_atom_weight` (both versions) giving the MBIS weight. Starting shells as in HORTON: electrons
  shared equally, inverse widths from 2Z to 2. Release build needs `-DLIBXC=ON` for r2SCAN.
  Results in `~/tonto-runs/2026-12-09_mbis_rigidity/README.md`: urea H eps_A 0.106-0.113 against Hirshfeld
  0.091-0.093; refinements of urea and L-alanine fit slightly worse than Hirshfeld (GoF 2.053 against 2.006; 1.0786
  against 1.0749) and lengthen the N-H bonds by 1-6 mA.
  Not done: short suite, outside check of the MBIS charges, docs page entry for oc-mbis, MPI check. With oc-mbis
  the first cycle's cluster charges use Hirshfeld weights.
- 2026-12-09 (later): L-alanine rigidity done (N-H hydrogens 0.093-0.106 against Hirshfeld 0.077-0.083; C-H
  0.064-0.073 against 0.056-0.058). `docs/REPORT_ON_MBIS_ATOMS.md` written and indexed; test job
  `tests/short/nh3_rhf_DZP_HAR_MBIS` added (85 iterations, N charge -1.13). TFVC paper: a footnote in the
  Introduction and SI Section S16 (Table S35) carry the urea and L-alanine results; no MBIS numbers in the main
  tables (Dylan: a full study would otherwise be needed). GlyAla refinements (Hirshfeld, MBIS) started in
  `ref/gly_ala`; xylitol and GlyAla rigidity still running.
