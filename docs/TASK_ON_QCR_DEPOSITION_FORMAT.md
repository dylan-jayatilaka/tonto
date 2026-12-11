# Task: make Tonto write, read and check the quantum crystallography deposit

Working document (plan and log). The format is described in
[REPORT_ON_QCR_DEPOSITION_FORMAT.md](REPORT_ON_QCR_DEPOSITION_FORMAT.md). Started 10 Dec 2026 in the
`develop` worktree; nothing is coded or committed yet.

## Why

The TFVC paper is to deposit its refinements in the new format, and the report is to go to the
community (COMCIFS, the Commission on Quantum Crystallography, checkCIF) as a template for discussion.
A format nobody has written a file in is not a proposal. Tonto writes the first files, and reads them
back, so that every data name in the report has been exercised.

## Decisions so far (Dylan, 9 and 10 Dec 2026)

1. Deposit: covariance matrix, basis set, grids, point charges and dipoles, orbitals and density matrix
   in every kind (restricted, unrestricted, general spinorbital; real or complex).
2. Molecular or natural orbitals are the preferred deposit, viewable as text like a Molden file, in a
   fixed form for degenerate sets. The density matrix is optional beside them.
3. Existing crystallographic data names stay as they are. Units are fixed by the dictionary. A
   crystallographic quantity given in bohr takes the suffix `_au`; purely quantum-chemical names are in
   atomic units with no suffix.
4. The structure is deposited in Cartesian ångström as well, tied to the cell by the core-CIF
   `_atom_sites_Cartn_tran_matrix_*` items Tonto already writes.
5. Large arrays go in an HDF5 companion file.
6. The checks are written as checkCIF alerts. Comparison between deposits is to be made easy.
7. Acceptance by journals and repositories goes through the IUCr committees; it is not Tonto's problem.
8. The format must cope with more than one molecule in the asymmetric unit, and with refinements whose
   density comes from a periodic program (Crystal, CP2K, GPAW).

## Two things the format must settle before any code

Decision 8 changes the shape of the format, not only its contents. The report as it stands assumes one
molecular calculation. Both changes below are to be written into the report first (stage 0).

### A. More than one calculation in a deposit

A crystal with two independent molecules, a salt, a hydrate, a disordered molecule, or a large molecule
cut into pieces is refined from several wavefunction calculations. So:

- **A calculation is a row, not the file.** A loop category `QCR_CALCULATION` (key `.id`) holds the
  method, charge, multiplicity and surroundings of each calculation. Every wavefunction item (orbital,
  density matrix, grid, surrounding site) carries a `.calculation_id`.
- **Each calculation lists its atoms.** A loop `QCR_CALCULATION_ATOM`:

  | item | meaning |
  |---|---|
  | `.calculation_id`, `.index` | key; the index fixes the order of the basis functions |
  | `.atom_site_label`, `.symmetry` | the parent atom and the operation that makes this copy |
  | `.Cartn_x`, `.Cartn_y`, `.Cartn_z` | position, Å |
  | `.basis_id` | the basis set on this atom |
  | `.gives_form_factor` | whether the form factor of the parent atom is taken from this copy |
  | `.role` | `fragment`, `cap` (an atom added to close a cut bond), `neighbour` (present only to polarise) |

  `.gives_form_factor` is the important one. An atom may appear in several calculations (a capping
  atom, a neighbour, the overlap of two pieces), but its form factor comes from exactly one, or from a
  stated average. The checker tests that every atom of the asymmetric unit gets its form factor
  exactly once (per disorder part).
- **Basis sets are given per kind of atom, not per atom.** `QCR_BASIS_SHELL` is keyed by `.basis_id`
  and holds the shells of one element in one basis set; atoms point to it. A 50-atom deposit then
  repeats nothing.
- **Disorder.** One calculation for each disorder component, with `.disorder_group` and the occupancy
  taken from the atom sites.
- **The covariance matrix is unchanged**: it is over the parameters of the asymmetric unit, however
  many calculations there were.

Tonto's own state: one whole-molecule fragment is routine; fragment refinement with surroundings is
merged; a crystal with two independent molecules treated as two calculations has not been run through
the deposit path. The four multi-component crystals of the X-ray and neutron test set (oxalic acid
dihydrate, NAC monohydrate, 8-hydroxyquinolinium hydrogen maleate, BIPa) are the test cases; oxalic
acid dihydrate is the smallest.

### B. Densities from periodic programs

Crystal has Gaussian basis functions with Bloch sums; CP2K has Gaussians with an auxiliary plane-wave
grid, usually at one k-point; GPAW (used in XHARPy by Ruth, Herbst-Irmer and Stalke, *IUCrJ* 2022) has
projector-augmented waves on a real-space grid, with plane waves or numerical atomic orbitals as
alternatives. No one description of "the wavefunction" serves all three. What they share is what the
refinement actually used: the form factor of each atom. So the deposit has three levels, and a
periodic deposit may stop at the level its program can reach.

| level | what is deposited | who can write it | what it allows |
|---|---|---|---|
| 1. Form factors | the complex form factor of every atom of the asymmetric unit at every measured reflection (and, optionally, on a finer set) | every program; it is the `.tsc` table, as an array | the refinement repeated exactly; structure factors recalculated (check 9, first half) |
| 2. Density or wavefunction | one of the representations below | depends on the program | the form factors recalculated from the density and the stated partition (check 9, second half) |
| 3. Recipe | the full input of the program as text, program and version, and the identity and digest of every pseudopotential or PAW data set | every program | the calculation repeated (check 10) |

Level 1 and level 3 are required of every deposit. Level 2 is required where a representation exists.

Representations at level 2, named in `_qcr_calculation.density_representation`:

| value | content | programs |
|---|---|---|
| `gaussian-molecular` | the report's sections 5.3 and 5.4 | Tonto, ORCA, Gaussian, PySCF, NoSpherA2 workflows |
| `gaussian-periodic` | the same basis-set description; a k-point list (`QCR_K_POINT`: fractional coordinates and weight); orbitals carry `.k_point_id`; or the density matrix as blocks $`\mathbf{P}(\mathbf{g})`$ between the reference cell and the cell at lattice vector $`\mathbf{g}`$, each block with `.lattice_vector` | Crystal, CP2K, PySCF |
| `density-grid` | the all-electron (or valence, stated) density on a regular grid over the unit cell: an array $`n_1 \times n_2 \times n_3`$ with the grid origin and axes | GPAW, plane-wave programs |
| `native` | the program's own restart file, with program, version and digest, where nothing above can express the state | any |

Things to think through before writing these into the report:

- **PAW and pseudopotential programs do not hold the all-electron density near the nuclei on their
  grid.** GPAW reconstructs it from the atomic data sets. A `density-grid` deposit must say whether the
  core is included, and on what grid the core was added; otherwise level 2 cannot reproduce the form
  factors of level 1. This is the main reason level 1 is required.
- **The partition is still stated** (`.partition`): Hirshfeld and TFVC atoms are defined for a periodic
  density as for a molecular one, with the neighbours being the periodic images.
- **`.embedding_method` gets the value `periodic`**, and there are then no surrounding sites.
- **The density matrix in direct space is large and sparse.** Each block is an array in the HDF5 file;
  the list of blocks is a loop in the CIF.
- **Spin, complex and general kinds carry over**; a periodic orbital is complex in general.
- **People to consult before fixing names:** the XHARPy authors (GPAW), the NoSpherA2 authors (their
  periodic interfaces and `.tsc`), a Crystal author, a CP2K author.

Tonto has no periodic SCF. Its part at this level is to read a level-1 deposit from another program
and refine or check with it, and to write level 1 itself so that others can do the same with Tonto's
form factors.

## What Tonto has now

- `MOLECULE.PUT:put_CIFs` writes `<name>.cartesian.cif2` through `put_CIF_banner`, `put_CIF_basics`,
  `put_CIF_wavefunction` (the `_QCr_*` names: method, basis-set name, grid settings, program version)
  and `CRYSTAL:put_fragment_CIF`.
- `DIFFRACTION_DATA.PUT:put_CIF_covariance_mx` writes a Cartesian $`9N \times 9N`$ covariance matrix in
  bohr as one CIF2 list, with the parameter order given in comments. It is called only under
  `use_CIF2`; the files of 9 Dec 2026 do not contain it, so find out which path calls it.
- The Cartesian frame items and `_atom_site_Cartn_*` loops. Non-standard spellings to change:
  `_atom_site_Cartn_label`, the `_esu` suffix, `_atom_site_Cartn_ADP2_U_*`.
- No basis-set exponents, orbitals, density matrix, grid points or surrounding sites in any CIF.
- No HDF5 and no SHA-256 in the build. C code is reached through one file each (`csrc/tonto_libxc.c`,
  `csrc/tonto_fftw.c`).
- `.cif2` restart is accepted by `hart` and untested end to end (TASKS_AND_HISTORY, item H4).

## Plan

Each stage ends with something that can be shown. Ask Dylan before every `make` and `ctest`.

### Stage 0: settle the format on paper

- Write A and B above into the report: `QCR_CALCULATION`, `QCR_CALCULATION_ATOM`, basis sets per kind
  of atom, the three levels, the four representations.
- Check the exact dotted spellings against the dictionary files on github.com/COMCIFS (`cif_core`,
  `cif_img`, mmCIF for the Cartesian ADPs), and the reference list against the papers.
- Write down Tonto's own conventions in the report's notation: the order of its Cartesian and its
  spherical functions for each angular momentum as `c`/`s` strings, the sign of each, and the
  normalisation of primitives, contractions and Cartesian functions. Check them by a calculation, not
  by reading: build the overlap matrix from the deposited description with an outside program (the
  PySCF environment) and compare with Tonto's.
- Dylan reviews the report before stage 1.

### Stage 1: the text deposit for one molecule (urea), no new library

- A new writer, `put_QCr_CIF`, producing `<name>.qcr.cif2`: the standard blocks as now, then the CIF2
  block with `_qcr_calculation`, `_qcr_calculation_atom`, `_qcr_basis`, `_qcr_basis_shell`,
  `_qcr_orbital` (coefficients in the text), `_qcr_grid` (description only), `_qcr_embedding_site`,
  `_qcr_parameter` and `_qcr_covariance` (in the text: urea has about 40 parameters).
- A routine that puts orbitals in the fixed form (order, degenerate sets, phase). Test it on urea
  ($`C_{2v}`$: no degeneracy) and on ammonia or benzene (degenerate pairs): two runs from different
  starting orbitals must give files that agree to the printed figures.
- Keep `<name>.cartesian.cif2` unchanged until stage 3 replaces it.
- A short test job (`tests/short`), ammonia, compared in the usual way.
- Shown at the end: a urea deposit a person can read top to bottom.

### Stage 2: the HDF5 companion and the digests

- CMake option `-DHDF5=ON`, off by default, as `-DLIBXC=ON` is. One C file, `csrc/tonto_hdf5.c`, with
  three calls: open or create a file, write a named array of doubles with its dimensions, read one
  back. HDF5's Fortran modules are not used: they are tied to the compiler version that built them.
- Decide where the library comes from: the system package (`libhdf5-dev`, Homebrew `hdf5`) or a pinned
  source build as for libxc. A pinned build is slower to make and reproducible; CI must build with it.
- SHA-256 of the finished companion file, by a small C routine in `csrc/` (public-domain code, checked
  against `shasum -a 256`).
- Arrays written: orbitals, density matrix, covariance, grid points and weights (optional), form
  factors (level 1).
- Without `-DHDF5=ON` Tonto still writes the stage 1 text deposit, and says the arrays were left out.
- Shown at the end: `urea.qcr.cif2` and `urea.qcr.h5`, the second listed in the first with its digest.

### Stage 3: read it back

- A reader for the new block: structure, basis set, orbitals, surroundings, grid description.
- The round trip, which is the real test of completeness: from the deposit alone, with no `stdin`
  settings beyond "read this file", Tonto reproduces the calculated structure factors and the goodness
  of fit to the tolerance of the checker. Anything Tonto has to be told that is not in the file is a
  gap in the format, and goes back into the report.
- The new file replaces `<name>.cartesian.cif2` as the restart file; closes item H4.
- Read a level-1 deposit (form factors only) and refine with it. This is also the way in for form
  factors from periodic programs.

### Stage 4: the checker

- Class A checks from the deposit alone, as a Python script in `scripts/` first (it needs only a CIF2
  reader and h5py), each reporting its alert in the report's wording: digests, recomputed statistics,
  covariance sanity, orbital orthonormality and trace, residual tests, rigid-bond test.
- Checks 9 and 11 through Tonto (stage 3 gives 9; 11 needs the least-squares matrix rebuilt from the
  deposit).
- The fingerprint of the reflection list for comparison between deposits; try it on the same urea
  data deposited by different authors, and on the Acta E cases if their structure factors can be had.
- Thresholds from a survey of genuine deposits: start with the paper's own refinements.
- Later, and Dylan's call: where this lives in checkCIF.

### Stage 5: several calculations

- Writer and reader loop over calculations; `.gives_form_factor` filled from Tonto's fragment
  bookkeeping.
- Run oxalic acid dihydrate two ways (one calculation of acid and waters together; separate
  calculations with surroundings) and deposit both.
- Then one of the larger multi-component crystals.

### Stage 6: periodic densities

- Fix the `gaussian-periodic` and `density-grid` names with the people listed in B.
- Tonto: read level 1 and `density-grid` deposits; partition a deposited grid density into Hirshfeld
  or TFVC atoms and compare with the deposited form factors (check 9, second half, for a periodic
  deposit).
- An outside test file: a GPAW or CP2K urea density, from a collaborator or made with the PySCF
  environment's periodic code.

### Stage 7: the paper

- Every refinement of the final rerun writes the deposit (the rerun protocol in the TFVC tracker).
- The SI section on the format is written from a real urea file.
- Deposit with a DOI.

## Order and size

Stages 0 to 3 are what the paper needs, in that order; stage 1 alone already gives the SI its example.
Stage 4 can start as soon as stage 1 has produced a file. Stages 5 and 6 can follow the paper, but
their format changes (A and B) must be in the report before stage 1, or the names will have to change
under everyone's feet.

## House rules for this work

- Ask Dylan before every `make` or `ctest`; one writer per build tree.
- No two names in one procedure differing only in case.
- Atomic units inside Tonto; convert only on output. The Cartesian ångström items are converted in the
  writer.
- Short suite before any merge; new references blessed on achari2.
- The format's spherical-harmonic conventions are checked by calculation against an outside program,
  never taken from reading the code.

## Log

- 2026-12-10: research done (three searches: quantum chemistry formats, CIF2 and imgCIF, fabricated
  data); report drafted and revised with Dylan's decisions 1 to 7; this plan written. Not yet done:
  changes A and B in the report; the citation check; anything in code.
- 2026-12-10 (later): changes A and B written into the report, with a full catalogue of data names
  (section 5 rewritten: levels; defining and redundant items; `QCR_DEPOSIT`, `QCR_SOFTWARE`, `QCR_PROGRAM_INPUT`,
  `QCR_CALCULATION`, `QCR_CALCULATION_ATOM`, `QCR_BASIS`, `QCR_BASIS_SHELL`, `QCR_ORBITALS`, `QCR_ORBITAL`,
  `QCR_DENSITY_MATRIX`, `QCR_GRID`, `QCR_SURROUNDINGS_SITE`, `QCR_ATOMIC_FORM_FACTOR_TABLE`, `QCR_REFINEMENT`,
  `QCR_PARAMETER`, `QCR_COVARIANCE`, `QCR_REFLECTION_SOURCE`, and for periodic work `QCR_K_POINT`,
  `QCR_DENSITY_MATRIX_BLOCK`, `QCR_PSEUDOPOTENTIAL`, `QCR_DENSITY_GRID`). Dylan asked for everything needed to
  reproduce the calculation plus useful redundant items. Left of stage 0: the spelling and citation
  checks, Tonto's own function order and signs checked by calculation, and Dylan's review.
- 2026-12-11: Dylan sent Fňukal, Chalupná and Hušák, Acta Cryst. B82, 569 (2026) (checkCIF-DFT; PDF and
  supporting files in ~/Dropbox/manuscripts as Fnukal_2026_Acta_Cryst_B_82_p569-84*; renamed from B_26, where "26" in the
  name should be the volume, 82). Taken into section 8 of the report: checks 13 (items that say the
  same thing twice), 14 (completeness: valence, voids, space group, disorder) and 15 (geometry against a
  periodic optimisation, with their thresholds from their Table 4); alerts QCR_120 to QCR_143; the rule
  for setting thresholds (reference population, percentiles 90/95/99, bootstrap, two control sets); four
  verdicts including "could not be judged"; a table of numbers per deposit; cheap checks first. Not
  taken: their threshold values as ours for anything but check 15; a check-15 implementation (it needs
  CASTEP or Quantum ESPRESSO, outside Tonto; stage 4 would call their program or leave it to checkCIF).
  For stage 4: the nine X-ray + neutron crystals are our "known right" control set.
- 2026-12-11 (names): Dylan's review of the names. The category is the head of every name
  (`_qcr_calculation.total_energy`), which he found helps. Renamed in the report: `.representation` to
  `.density_representation`; `.method` to `.electronic_structure_method` (his suggestion was
  `calculation_method`, which repeats the category); DFT items take a `DFT_` prefix; `.relativity` to
  `.relativistic_method`; `.spin_kind` to `.spinorbital_kind` (he wrote `spinorbital_info`; mine, to be
  confirmed); `.energy` to `.total_energy` and the parts to `..._energy`; `.partition*` to
  `.atomic_partition*`; `.surroundings*` to `.embedding_*` and `QCR_SURROUNDINGS_SITE` to
  `QCR_EMBEDDING_SITE` (the 2026-12-10 log entry above uses the old name). Vectors and tensors are
  single items (`.electric_dipole` as `[x y z]`, Cartesian ADPs as `_atom_site_aniso.matrix_U_Cartn`);
  magnetic moments later by the same pattern. Added: role `ghost`; `.basis_name` in the atom loop;
  section 5.13 for ELMO, Invariom and TAAM with `QCR_LIBRARY`, `.library_entry`, `.library_match`,
  `_qcr_orbitals.orthogonal`; MBIS and iterative Hirshfeld named among the partitions. fragHAR: one row
  of `QCR_CALCULATION` per fragment, each with its own total energy, so no array. Section 5.13 is
  written from memory of those methods and needs checking against their papers and against `cif_rho`.
- 2026-12-11 (COD count): Dylan wants the number of structures with d <= 0.8 A and no or minimal disorder
  (every floppy group has one conformation above 2/3 occupancy). COD first. Its rsync, archive, web and
  SQL services all refused connections on 2026-12-11; Dylan said to try rsync again on 2026-12-12
  (rsync://www.crystallography.net/cif/ to achari2, 3.4 TB free). CSD itself needs a licence and the
  Python API, not installed here.
- 2026-12-11 (later): Dylan: `scf` stays, written `SCF` (CIF data names ignore case, so capitals are for
  the reader only); check 15 withdrawn and Fňukal et al. cited as a complementary check (too costly),
  their rule for setting thresholds kept; "Ruth" is P. N. Ruth of XHARPy. Degenerate orbitals: Dylan
  knows no established scheme and recalled one for degenerate vibrations. What Tonto has (develop and
  tls-torsions): order by eigenvalue; sign by largest element with a relative tie tolerance, lowest
  index winning (`VEC{REAL}:canonicalise_sign`, `VEC{CPX}:canonicalise_phase`); the zero rigid-body
  modes replaced by the rigid-body vectors themselves (`molecule.prop.foo`). No routine rotates a
  general degenerate set; the comment in `MAT{REAL}` says so. The report's sign rule is now Tonto's,
  with the tie tolerance; the rule for degenerate sets is new and untested (stage 1 must test it, for
  example on benzene's e orbitals and on an atom's p shell). `.gives_form_factor` renamed `.used_for_form_factor` (Dylan).
- 2026-12-11 (basis): Dylan asked for general contraction, within blocks of one angular momentum, with the
  contraction matrix deposited. `QCR_BASIS_SHELL` is now such a block: `.angular_momentum` (one value),
  `.exponents`, `.contraction_matrix` (contractions x primitives). SP shells become two blocks, a
  departure from IOData. `_qcr_basis.contraction_scheme` says whether a general basis set was written
  whole or expanded into segmented blocks. Tonto has no general contraction yet (it may come), so stage 1
  writes `segmented`; the reader of stage 3 must take both.
