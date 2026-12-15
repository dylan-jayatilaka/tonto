# A deposition format for quantum crystallographic refinements

A proposal, for discussion, of what a refinement with quantum-mechanical atoms should deposit and
how: a CIF2 file for the description and the small tables, companion binary files for the large
arrays, and a checking program in the manner of checkCIF. It records the existing conventions the
format follows, the new data names it needs, and the checks that make fabricated data hard to
pass off.

## 1. Summary

- **A refinement with quantum-mechanical atoms cannot be reproduced from what is deposited
  today.** The CIF holds the structure and the fit. The basis set, the density matrix, the
  integration grid, the charges and dipoles standing for the surrounding molecules, and the
  covariance matrix of the parameters are not in it.
- **No CIF dictionary covers these.** The core dictionary has no item for a covariance matrix or
  for a file checksum. The electron density dictionary covers the multipole model only. A draft
  computational chemistry dictionary names the method and the basis set, and no more.
- **Most of the conventions needed already exist outside crystallography** and are followed
  here: the description of a basis set and of the order and sign of its functions (IOData,
  TREXIO, QCSchema), the description of a grid (TREXIO), and the pointer from a CIF to an array
  in another file (imgCIF).
- **Five things are new:** the covariance matrix with the list of parameters it refers to;
  orbitals and density matrices over the basis functions in any of their kinds, the orbitals in
  a fixed form so that files can be compared; point dipoles; a digest of every companion file;
  and a declared source for the reflections, so that reuse of a measurement can be told from
  fraud.
- **The computed half of a deposit can be verified by repeating the calculation.** The measured
  half cannot be proved genuine by any file format, and can only be made expensive to fake.

## 2. What is deposited now, and what is missing

| quantity | deposited now | needed to repeat the refinement |
|---|---|---|
| structure, ADPs, standard uncertainties | yes | yes |
| merged reflections | usually | yes |
| unmerged reflections | rarely | for the checks of section 8 |
| method, basis set name, program version | as free text, if at all | yes, as data |
| basis set: exponents and coefficients | no | yes |
| order, sign and normalisation of the basis functions | no | yes, or the density matrix cannot be read |
| orbitals, density matrix | no | yes |
| atom partition (Hirshfeld, TFVC and its settings) | no | yes |
| integration grid | no | its full description; the points themselves optionally |
| surrounding charges and dipoles | no | yes |
| covariance matrix of the refined parameters | no | yes, for the uncertainty of any derived quantity |

Tonto's `<name>.cartesian.cif2` file carries the method, the name of the basis set, the grid
settings and the program version under `_QCr_*` names. It is the starting point for the format
below.

## 3. Existing conventions

**Crystallographic.**

| source | what it gives | used here for |
|---|---|---|
| CIF2 (Bernstein *et al.*, 2016) | lists, tables, UTF-8 | a shell's exponents and coefficients as lists |
| DDLm dictionaries (Spadaccini and Hall, 2012) | dotted names `_category.object`; the unit of every item fixed in the dictionary; an `_su` item for each measured value | all new names |
| `cif_core` | `COMPUTING`, `AUDIT`, `AUDIT_CONFORM`, `_refine_ls.matrix_type`, `_refine_ls.number_parameters` | program, provenance, refinement; reused unchanged |
| `cif_core`: `_atom_site_aniso.matrix_U` | a small matrix as one item, typed `Matrix`, `[3,3]` | the model for matrix-valued items |
| imgCIF (`cif_img`) | `ARRAY_STRUCTURE`, `ARRAY_STRUCTURE_LIST` (element type, byte order, any number of dimensions) and `ARRAY_DATA_EXTERNAL_DATA` (`.uri`, `.format`, `.path`) | pointing from the CIF to an array in another file |
| `cif_rho` | the multipole model | nothing; left unchanged |
| draft `cif_compchem` (CCDC-led) | `COMPCHEM`, `DFT`, `WAVEFUNCTION`: method, functional, program | method and functional names, to be extended with its authors |
| TCOD `cif_tcod` | `TCOD_FILE`: name, role, MD5 and SHA-1 sums of a related file | the model for the file digests |
| SHELXL | `_shelx_hkl_checksum`, `_shelx_res_checksum`, embedded `.hkl` and `.res` | precedent for embedding data and summing it |

**Quantum chemical.**

| source | what it gives | used here for |
|---|---|---|
| IOData, of the HORTON authors (Verstraelen *et al.*, 2021) | a shell as centre, angular momenta, kind, exponents, coefficient columns; the order and sign of the functions of each angular momentum written out as strings; density matrices named by level and spin; surrounding point charges | the shell record, the ordering strings, the density matrix names |
| TREXIO (Posenitskiy *et al.*, 2023) | shells with explicit normalisation factors; a group for integration grids; HDF5 | normalisation, the grid description |
| QCSchema (Smith *et al.*, 2021) | basis and wavefunction as JSON; basis functions in the CCA order | the default order |
| CCA standard (Kenny *et al.*, 2008), as fixed in libint | Cartesian functions in lexicographic order; pure functions from $`m=-l`$ to $`+l`$ | the default order |
| NOMAD and the CECAM Electronic Structure Library (Scheffler *et al.*, 2022; Ghiringhelli *et al.*, 2023; Oliveira *et al.*, 2020) | principles: a common vocabulary, a defined unit for every quantity, program name and version, the full input kept, large arrays in HDF5 | the principles |
| Bosoni *et al.* (2024); Lejaeghere *et al.* (2016) | the same calculation in different programs must agree within a stated measure | the recalculation checks of section 8 |

Three facts decide how these are combined.

- The CECAM common data format (ESCDF) specifies plane waves, real-space grids and wavelets. Its
  section for atom-centred basis functions is empty, so it cannot yet hold a Gaussian basis set.
- TREXIO holds density matrices over molecular orbitals only, and has no surrounding charges.
- No format found has point dipoles, and none records a digest of its arrays.

So the format takes its principles from NOMAD and CECAM, the layout of the basis set and the grid
from TREXIO and IOData, and the ordering strings and the names of the density matrices from
IOData.

## 4. Design

- **It is a CIF.** The standard blocks (cell, atom sites, refinement, reflections) stay valid
  CIF1 with their established names, so that present deposition and checking work unchanged. The
  new items need CIF2 lists and are in a second data block.
- **Dotted names, one registered prefix.** New categories are written `_qcr_<category>.<item>`.
  The prefix is to be reserved with COMCIFS. When a category is adopted into an official
  dictionary the draft name is kept as an alias.
- **Units are fixed by the dictionary, and are not written in the file.**
  - Existing crystallographic names stay as they are, with the CIF units: ångström, Å², electrons.
  - Names that belong to quantum chemistry alone (exponents, coefficients, density matrices,
    energies) are in atomic units, as every program and every published basis set has them, and
    need no mark.
  - A quantity that crystallography gives in ångström may also be given in bohr, under the same
    name with `_au` appended: `.Cartn_x` in ångström, `.Cartn_x_au` in bohr. A name always means
    one thing, and the dictionary holds the conversion.
- **Small tables in the text, large arrays outside it.** An array of more than a few thousand
  numbers is put in a companion file and described in the CIF by its element type, byte order,
  dimensions, order of indices and digest.
- **Everything needed to repeat the work, and useful redundant values besides.** An energy, a
  count or a charge that follows from the rest is deposited too: it is what a reader looks for
  first, and what a check compares.
- **Several calculations, and any program.** A deposit may hold many calculations, molecular or
  periodic (section 5.1).
- **Names a person can read.** A data name is written out in words: `number_of_basis_functions`,
  not `nbf`. The only short forms kept are those already fixed in CIF (`Cartn`, `su`, `id`, `doi`)
  and `scf`.
- **Nothing is stated by a program's name.** "Order as in program X" is not a description. The
  order, sign and normalisation of the basis functions are written out.

The sizes that decide what goes where, for $`n`$ basis functions, $`p`$ refined parameters and
$`g`$ grid points:

| array | size in numbers | urea, def2-TZVP | a 30-atom molecule |
|---|---|---|---|
| covariance matrix | $`p(p+1)/2`$ | about 1 000 | about 40 000 |
| density matrix, restricted | $`n^2`$ | about 30 000 | about 500 000 |
| density matrix, general complex | $`8n^2`$ | about 250 000 | about 4 000 000 |
| grid points and weights | $`4g`$ | about 500 000 | about 2 000 000 |

## 5. The data

### 5.1 Levels, and the two kinds of item

A deposit has three levels. The first and third are required of every deposit, whatever program
made it; the second wherever a representation exists for the program.

| level | what is deposited | what it allows |
|---|---|---|
| 1. Form factors | the form factor of every atom of the asymmetric unit at every reflection (section 5.9) | the structure factors, the agreement statistics and the uncertainties recalculated exactly, with any program |
| 2. Density or wavefunction | the basis set and orbitals of a molecular or periodic calculation, or the density on a grid (sections 5.5, 5.6, 5.12) | the form factors recalculated |
| 3. Recipe | every setting of sections 5.2 and 5.4, and the program's input in full | the calculation repeated |

Items are of two kinds. A **defining** item is needed to repeat the work. A **redundant** item,
marked R in the tables, follows from the defining ones: an energy, a count, a charge, a sum. It
costs a line to deposit, and it is what a reader looks for first and what a checking program
compares after it has repeated a step. A deposit carries as many as the program can give.

### 5.2 Programs, inputs and the deposit itself

Reused from the core dictionary: `_audit.creation_date`, `_audit.creation_method`,
`_audit_conform.dict_name` and `.dict_version`, the `COMPUTING` items, `_audit_link` for the
related blocks.

`QCR_DEPOSIT` (one for the file):

| item | meaning |
|---|---|
| `.format_version` | version of this format |
| `.levels` | the levels present, for example `[1 2 3]` |
| `.number_of_calculations` | R |
| `.completeness_note` | free text: what could not be deposited, and why |

`QCR_SOFTWARE` (loop; one row for each program that took part):

| item | meaning |
|---|---|
| `.id` | key |
| `.name`, `.version` | as the program reports them |
| `.source_revision` | the revision of the source it was built from, if known |
| `.role` | `wavefunction`, `form-factors`, `refinement`, `data-reduction`, `driver` |
| `.citation_doi`, `.website` | |
| `.compiler`, `.compiler_version`, `.build_type` | how it was built |
| `.linear_algebra_library` | name and version |
| `.libraries` | table of further libraries and versions, for example `{'libxc':'7.0.0'}` |
| `.platform` | operating system and processor |
| `.number_of_threads`, `.number_of_processes` | results can differ in the last figures with these |

`QCR_PROGRAM_INPUT` (loop; the input of each program, in full):

| item | meaning |
|---|---|
| `.id`, `.software_id` | key, and the program it was given to |
| `.file_name` | as it was called |
| `.content` | the whole input, as a text field |
| `.digest_algorithm`, `.digest` | of the content |

### 5.3 The structure in Cartesian ångström

The CIF2 block gives the atoms of each calculation in Cartesian axes, in ångström: the form every
quantum chemistry program reads, and the frame of every other item in this section. The standard
block keeps the fractional coordinates of the asymmetric unit. The two are tied by the
transformation that the core dictionary already provides, which Tonto writes:

| CIF1 name | name in the current core dictionary | meaning |
|---|---|---|
| `_atom_sites_Cartn_tran_matrix_11` ... `_33` | `_atom_sites_Cartn_transform.mat_11` ... `.mat_33`, or `.matrix` as one item | the matrix $`\mathbf{M}`$ of eq. (1) |
| `_atom_sites_Cartn_tran_vector_1` ... `_3` | `_atom_sites_Cartn_transform.vec_1` ... `.vec_3`, or `.vector` | the vector $`\mathbf{t}`$ of eq. (1) |
| `_atom_sites_Cartn_transform_axes` | `_atom_sites_Cartn_transform.axes` | the choice of Cartesian axes, in words |
| `_atom_site_Cartn_x`, `_y`, `_z` | `_atom_site.Cartn_x`, `.Cartn_y`, `.Cartn_z`, each with `_su` | Cartesian coordinates, Å |

The same items exist in mmCIF as `_atom_sites.Cartn_transf_matrix[1][1]` and
`_atom_site.Cartn_x`. A fractional position $`\mathbf{x}`$ and its Cartesian position
$`\mathbf{r}`$ are related by

```math
\mathbf{r} = \mathbf{M}\,\mathbf{x} + \mathbf{t} . \qquad (1)
```

The core dictionary gives the ADPs $`U^{ij}`$ on the reciprocal crystal axes only, as six items
or as the one matrix `_atom_site_aniso.matrix_U`. mmCIF has Cartesian ones as six items,
`_atom_site_anisotrop.U[1][1]` and so on. Here the Cartesian ADPs are one matrix,
`_atom_site_aniso.matrix_U_Cartn`, a name to be proposed for the core dictionary. With
$`\mathbf{N}`$ the diagonal matrix of the reciprocal cell lengths, the Cartesian $`\mathbf{U}`$
is $`\mathbf{M}\mathbf{N}\,\mathbf{U}^{\rm cif}\,\mathbf{N}\mathbf{M}^{\mathrm T}`$.

Standard uncertainties are given in the frame in which they were refined, and are not
transformed: the covariance matrix of section 5.10 carries them to any other frame.

### 5.4 The calculations

A crystal with two independent molecules, a salt, a hydrate, a disordered molecule, or a large
molecule cut into pieces is refined from several calculations. A calculation is therefore a row,
and every item of sections 5.5 to 5.9 names the calculation it belongs to.

`QCR_CALCULATION` (loop):

| item | meaning |
|---|---|
| `.id` | key |
| `.software_id`, `.program_input_id` | the program and its input (section 5.2) |
| `.density_representation` | how the density is held: `gaussian-molecular`, `gaussian-periodic`, `density-grid`, `multipole-pseudoatoms`, `native` (sections 5.12, 5.13) |
| `.electronic_structure_method` | `hf`, `ks-dft`, `mp2`, `ccsd`, `casscf`, `fitted` (a wavefunction fitted to the data), `elmo-library`, `multipole-databank` (section 5.13), ... |
| `.DFT_functional_name` | the usual name, for example `r2SCAN` |
| `.DFT_functional_components` | list of the libxc identifiers and their weights, which fix the functional exactly |
| `.DFT_exact_exchange_fraction` | R |
| `.DFT_dispersion_correction` | name and parameters, or `none` |
| `.relativistic_method` | `none`, `x2c`, `dkh2`, `zora`, ... |
| `.nuclear_model` | `point` or `gaussian` |
| `.spinorbital_kind` | `restricted`, `restricted-open`, `unrestricted`, `general` |
| `.orbital_number_type` | `real` or `complex` |
| `.charge`, `.multiplicity` | of the atoms of the calculation |
| `.number_of_atoms`, `.number_of_electrons`, `.number_of_alpha_electrons`, `.number_of_beta_electrons` | R |
| `.number_of_shells`, `.number_of_basis_functions`, `.number_of_orbitals` | R; fewer orbitals than functions means linear dependence was removed |
| `.linear_dependence_tolerance` | the threshold for removing it |
| `.density_fitting` | `none`, `ri-j`, `ri-jk`, `cosx`, with the auxiliary basis set by name |
| `.integral_threshold` | smallest two-electron integral kept |
| `.initial_guess` | `atomic-densities`, `core`, `previous-cycle`, ... |
| `.SCF_algorithm` | for example `diis`, with level shift or damping as a table |
| `.SCF_energy_tolerance`, `.SCF_gradient_tolerance` | the convergence asked for |
| `.SCF_converged`, `.SCF_iterations` | R; what was reached |
| `.SCF_final_energy_change`, `.SCF_final_gradient` | R |
| `.total_energy` | R; hartree; of this calculation, so a refinement from several fragments has one in each row |
| `.nuclear_repulsion_energy`, `.kinetic_energy`, `.exchange_correlation_energy`, `.embedding_energy` | R |
| `.virial_ratio` | R |
| `.electric_dipole` | R; a vector `[x y z]`; of the atoms of the calculation, e Å, about the origin of the Cartesian frame |
| `.atomic_partition` | the atom model: `hirshfeld`, `iterative-hirshfeld`, `mbis`, `tfvc-rho`, `tfvc-phi`, `pseudoatom` (the density is already a sum of atoms), ... |
| `.atomic_partition_details` | its settings, as a table, for example `{'stiffness':4}` |
| `.atomic_partition_free_atoms` | for Hirshfeld atoms: how the free-atom densities were made (method, basis set, spin state) |
| `.embedding_method` | how the rest of the crystal is represented: `none`, `charges`, `charges-and-dipoles`, `explicit-cluster`, `periodic` |
| `.embedding_radius` | distance within which surrounding molecules are included, Å |
| `.embedding_self_consistent` | whether the charges and dipoles were iterated with the wavefunction |
| `.embedding_cycles` | R; how many times |
| `.disorder_group` | the disorder component this calculation is for, if any |

`QCR_CALCULATION_ATOM` (loop; the atoms of each calculation, in the order of the basis functions):

| item | meaning |
|---|---|
| `.calculation_id`, `.index` | key |
| `.atom_site_label`, `.symmetry` | the parent atom, and the operation that makes this copy |
| `.Cartn_x`, `.Cartn_y`, `.Cartn_z` | position, Å (`_au` for bohr) |
| `.nuclear_charge` | differs from the atomic number with an effective core potential |
| `.basis_id` | its basis set (section 5.5); atoms of one element may point to different ones |
| `.basis_name` | R; the name of that basis set, so that the loop can be read alone |
| `.role` | `fragment`; `cap`, an atom added to close a cut bond; `neighbour`, present only to polarise; `ghost`, basis functions with no nucleus and no electrons, `.nuclear_charge` zero |
| `.used_for_form_factor` | whether the form factor of the parent atom is taken from this copy |
| `.number_of_basis_functions` | R |
| `.atomic_electron_count` | R; electrons in the atom, which is its form factor at zero angle |
| `.atomic_charge` | R |
| `.atomic_electric_dipole` | R; a vector `[x y z]`, e Å, about the nucleus |

An atom may appear in several calculations, but its form factor comes from exactly one copy, the
one marked `.used_for_form_factor`. Every atom of the asymmetric unit must be so marked once in each
disorder component. A ghost atom has no parent, gives no form factor, and takes its label from
the program.

**Vectors and tensors are single items.** A dipole is one item holding `[x y z]`, not three
items, as the core dictionary already does for the ADPs with `_atom_site_aniso.matrix_U`. A
quadrupole is then a 3 × 3 matrix under one name, and a magnetic moment can be added later as
`.magnetic_dipole` without a new pattern. Names already in the dictionaries, such as
`_atom_site.Cartn_x`, stay as they are.

### 5.5 Basis set

A basis set is given once for each kind of atom, and the atoms point to it.

`QCR_BASIS` (loop):

| item | meaning |
|---|---|
| `.id` | key |
| `.name` | the published name, as in the Basis Set Exchange |
| `.source` | where the numbers were taken from: a library and its version, or a DOI |
| `.element` | |
| `.purpose` | `orbital`, or `auxiliary` for density fitting |
| `.contraction_scheme` | `general` or `segmented`: how the shells below are written |
| `.primitive_normalisation` | whether the coefficients refer to normalised primitives |
| `.contraction_normalisation` | whether each contraction is normalised |
| `.cartesian_normalisation` | `axis-aligned` (only $`x^l`$, $`y^l`$, $`z^l`$ are normalised) or `uniform` (every function) |
| `.order` | a table from angular momentum and kind to the list of functions, in IOData's notation: `xx xy xz yy yz zz` for Cartesian d; `s2 s1 c0 c1 c2` for pure d, where `c` and `s` are the cosine and sine real harmonics and a leading `-` is a change of sign |
| `.number_of_shells`, `.number_of_primitives`, `.number_of_basis_functions` | R |
| `.core_potential` | name of an effective core potential, with `.core_electrons` replaced |

`QCR_BASIS_SHELL` (loop; one row is a block of functions of one angular momentum that share
their exponents), after the IOData shell:

| item | meaning |
|---|---|
| `.basis_id`, `.index` | key |
| `.angular_momentum` | one value for the block: 0 for s, 1 for p, ... |
| `.kind` | `cartesian` or `pure` |
| `.exponents` | list, bohr⁻² |
| `.contraction_matrix` | a matrix, contractions × primitives: one row of coefficients for each contraction |
| `.number_of_primitives`, `.number_of_contractions` | R; the two dimensions of the matrix |

**General contraction.** A block holds any number of contractions over its exponents, as the
rows of its contraction matrix. A generally contracted basis set is then one block for each
angular momentum of an atom. The s functions of carbon in cc-pVDZ, for example, are one block
with nine exponents and a 3 × 9 contraction matrix, a zero standing where a contraction does
not use a primitive. A segmented contraction is a block whose matrix has one row. The basis
functions of a block are ordered contraction by contraction, and within a contraction by
`.order`.

- A program that holds only segmented contractions may write a generally contracted basis set
  as several blocks of the same angular momentum that repeat the exponents. The two forms give
  the same functions in the same order, and a reader must accept both. `QCR_BASIS` records
  which was written in `.contraction_scheme`, `general` or `segmented`.
- An SP shell, in which s and p functions share exponents, is written as two blocks, one of
  each angular momentum. IOData's shell can hold both in one; a block here holds one angular
  momentum only, which keeps the matrix a plain matrix.

The default order is the CCA order. The table is written in full all the same.

### 5.6 Orbitals and density matrix

The orbitals are the preferred deposit: molecular orbitals with their energies for a
self-consistent-field wavefunction, natural orbitals with their occupation numbers for any other,
including a wavefunction fitted to the data. They say more than the density matrix, which follows
from them by eq. (2), and they are what the Molden and formatted-checkpoint files of quantum
chemistry carry. The density matrix may be deposited as well.

`QCR_ORBITALS` (one for each calculation) and `QCR_ORBITAL` (loop, one row for each orbital):

| item | meaning |
|---|---|
| `_qcr_orbitals.calculation_id` | |
| `_qcr_orbitals.set` | `molecular` or `natural` |
| `_qcr_orbitals.degeneracy_tolerance` | energies or occupations closer than this are one degenerate set |
| `_qcr_orbitals.tie_tolerance` | coefficients whose magnitudes agree within this relative tolerance count as equal in the fixed form below |
| `_qcr_orbitals.array_id` | the coefficients as one array, if they are not in the text |
| `_qcr_orbitals.number_of_occupied_orbitals`, `.highest_occupied_energy`, `.lowest_virtual_energy` | R |
| `_qcr_orbital.index` | key, from 1, in the order fixed below |
| `_qcr_orbital.kind` | `restricted`, `alpha`, `beta`, `general` |
| `_qcr_orbital.k_point_id` | for a periodic calculation (section 5.12) |
| `_qcr_orbital.energy` | hartree; for molecular orbitals |
| `_qcr_orbital.occupation` | number of electrons in the orbital |
| `_qcr_orbital.symmetry_label` | irreducible representation, if the program has it |
| `_qcr_orbital.coefficients` | a list over the basis functions; each element of a complex orbital is a pair `[re im]`; a `general` orbital lists all alpha functions, then all beta |

In the text the coefficients are given to at least twelve significant figures.

With $`\mathbf{c}_i`$ the coefficients of orbital $`i`$ and $`n_i`$ its occupation, the density
matrix is

```math
\mathbf{P} = \sum_i n_i\, \mathbf{c}_i \mathbf{c}_i^{\dagger} . \qquad (2)
```

**A fixed form for the orbitals.** An orbital may be multiplied by any phase, and orbitals of the
same energy (or the same occupation) may be mixed among themselves, without changing anything
that can be observed. Two programs, or two runs of one, then give coefficients that differ for no
reason, and files cannot be compared line by line. The deposited orbitals are therefore put in a
fixed form, by three rules applied in order.

1. *Order.* Molecular orbitals by rising energy; natural orbitals by falling occupation; alpha
   before beta.
2. *Degenerate sets.* Orbitals whose energies (or occupations) agree within the tolerance form a
   set of $`g`$ orbitals. The set is replaced by the combination of its members, by a unitary
   matrix, for which the $`g \times g`$ block of coefficients on $`g`$ chosen basis functions is
   lower triangular. The functions are chosen in turn: the first is the basis function on which
   the set has the largest summed squared coefficient; the first orbital is the combination that
   carries all of the set's coefficient on that function; the second function is chosen in the
   same way from the remaining $`g-1`$ orbitals, and so on.
3. *Phase.* Each orbital is multiplied by the phase that makes its chosen coefficient real and
   positive. For an orbital not in a degenerate set the chosen coefficient is the one of largest
   magnitude.

Wherever a largest value is chosen, values within the tie tolerance of the largest count as
equal, and the lowest index among them is taken. Without the tolerance two coefficients equal
to rounding error would be chosen differently on different computers, and the whole orbital
would change sign.

The self-consistent-field natural orbitals are all of one occupation and so one degenerate set;
for that wavefunction the molecular orbitals are deposited. The fixed form is for the reader and
for comparing files. The checking program does not depend on it: it compares only what the mixing
cannot change, the density matrix of eq. (2) and the energies and occupations.

`QCR_DENSITY_MATRIX` (loop, one row for each matrix deposited):

| item | meaning |
|---|---|
| `.id`, `.calculation_id` | key, and the calculation |
| `.level` | `scf` or `post-scf` |
| `.kind` | `restricted`, `unrestricted-alpha`, `unrestricted-beta`, `general` |
| `.number_type` | `real` or `complex` |
| `.dimension` | $`n`$ for the first three kinds, $`2n`$ for `general` |
| `.trace_with_overlap` | R; the number of electrons it holds |
| `.array_id` | the array, section 6 |

The matrix is over the basis functions in the order of the atoms of the calculation, with the
order and normalisation of section 5.5, a `general` matrix with all alpha functions first. It is
stored in full, not as a triangle, so that no packing rule is needed. A restricted matrix is the
total density matrix. A complex matrix is stored as real and imaginary parts in a last index of
length two, which avoids the need for a complex element type.

### 5.7 Integration grid

The grid is deposited as its description, from which a program regenerates it. The points and
weights may be deposited as well, as an array, and then serve as a check on the description.

`QCR_GRID` (loop):

| item | meaning |
|---|---|
| `.id`, `.calculation_id` | key, and the calculation |
| `.purpose` | `form-factors`, `exchange-correlation`, or both |
| `.name` | a published name, if it has one: `SG-1`, or a program's level |
| `.radial_scheme`, `.radial_points` | the radial rule, and the number of points for each element, as a table |
| `.radial_mapping_parameters` | the constants of the rule, for each element |
| `.angular_scheme`, `.angular_order` | for example Lebedev, and the largest order for each element |
| `.pruning` | the angular order on each range of radial shells |
| `.atom_weight` | the weight that joins the atomic grids: for the form factor of an atom, the atom's own partition weight on its own grid; for the energy, for example, Becke's |
| `.atom_weight_details` | its settings: the sharpness of Becke's function, the radii used |
| `.density_cutoff`, `.basis_function_cutoff` | values below which points or functions are dropped |
| `.number_of_points` | R; in total and for each atom |
| `.integrated_electrons` | R; the density summed over the grid, which shows the accuracy of the grid at a glance |
| `.array_id`, `.array_id_au` | optional: points (Å, or bohr) and weights |

The purpose is stated because the two uses differ: a form factor is integrated on one atom's
grid with that atom's weight, the energy on all the atomic grids joined by a partition.

### 5.8 Surrounding charges and dipoles

`QCR_EMBEDDING_SITE` (loop):

| item | meaning |
|---|---|
| `.calculation_id`, `.index` | key |
| `.atom_site_label`, `.symmetry` | the atom of the asymmetric unit it is an image of, and the operation |
| `.Cartn_x`, `.Cartn_y`, `.Cartn_z` | position, Å, in the Cartesian frame of section 5.3 (`_au` for bohr) |
| `.charge` | in electrons |
| `.electric_dipole` | a vector `[x y z]`, e Å (`_au` for e bohr) |

The position and charge are IOData's `extcharges`. The dipole is new. Higher multipoles, when
used, are further items of the same kind: `.electric_quadrupole`, a 3 × 3 matrix. Redundant items, in `QCR_CALCULATION`:
`.embedding_number_of_sites`, `.embedding_number_of_molecules` and `.embedding_total_charge`, which is
zero for a neutral crystal.

### 5.9 The table of atomic form factors

Level 1. The form factor of each atom of the asymmetric unit at each reflection, calculated at
the deposited positions: the Fourier transform of the atom's static density, without its thermal
motion and without anomalous scattering.

**Definition.** For atom $`A`$ with static density $`\rho_A`$ and nucleus at the Cartesian
position $`\mathbf{r}_A`$, the form factor at the reflection with indices $`\mathbf{h}`$ is

```math
f_A(\mathbf{h}) = \int \rho_A(\mathbf{r})\,
   \exp\left[\,i\,\mathbf{k}\cdot(\mathbf{r}-\mathbf{r}_A)\right] d\mathbf{r} ,
   \qquad \mathbf{k} = 2\pi\,(\mathbf{M}^{-1})^{\mathrm T}\mathbf{h} , \qquad (3)
```

where $`\mathbf{M}`$ is the matrix of eq. (1) and $`\mathbf{k}`$ is the scattering vector in
the Cartesian axes. The exponent has the positive sign, as the structure factor has in
*International Tables for Crystallography*. The phase is measured from the atom's own nucleus,
so the value does not change when the atom is moved without being rotated.

**Symmetry equivalents.** The structure factor needs each atom's form factor at the symmetry
images of a reflection as well as at the reflection itself. For the symmetry operation $`S`$
with rotation matrix $`\mathbf{R}_S`$ and translation $`\mathbf{t}_S`$ on the crystal axes,

```math
F(\mathbf{h}) = \sum_A o_A \sum_S f_A(\mathbf{R}_S^{\mathrm T}\mathbf{h})\;
   T_{A,S}(\mathbf{h})\,
   \exp\left[\,2\pi i\,\mathbf{h}\cdot(\mathbf{R}_S\mathbf{x}_A+\mathbf{t}_S)\right] , \qquad (4)
```

where $`\mathbf{x}_A`$ is the fractional position of the atom, $`o_A`$ its occupancy, with the
factor for a special position, and $`T_{A,S}`$ the thermal factor of its image under $`S`$. The
table holds $`f_A`$ and nothing else of eq. (4): the program that reads it supplies the
positions, the occupancies and the thermal factors. The reflections $`\mathbf{R}_S^{\mathrm
T}\mathbf{h}`$ are in general not in the list of measured reflections, so a table for
refinement carries them as a further dimension of the array.

`QCR_ATOMIC_FORM_FACTOR_TABLE`:

| item | meaning |
|---|---|
| `.array_id` | the array, in electrons: atoms × reflections × 2 (real and imaginary parts), or atoms × reflections × symmetry operations × 2 |
| `.atom_site_labels` | list: the order of the atoms in the array |
| `.reflection_order` | `as-refln-loop`, or the name of an array of indices $`h\,k\,l`$ |
| `.symmetry_expanded` | `yes`: the array has the dimension of symmetry operations, and the entry for operation $`S`$ is $`f_A(\mathbf{R}_S^{\mathrm T}\mathbf{h})`$; `no`: the values are at $`\mathbf{h}`$ only, allowed for spherical atoms or a table of every atom in the cell |
| `.symmetry_operation_ids` | list, when expanded: the order of the operations in the array, as `_space_group_symop.id` of the standard block |
| `.phase_origin` | `atom`, as in eq. (3); or `cell`, where $`\mathbf{r}_A`$ is left out of eq. (3) and the phase factor of the unmoved atom is already in the value |
| `.frame` | `cartesian` (section 5.3) or `crystal`: the orientation of the atom the values refer to |
| `.includes_core` | `yes`; or `no` with the core source named, for a valence-only density |
| `.number_of_atoms`, `.number_of_reflections`, `.number_of_symmetry_operations` | R |

**When the table need not be expanded.** The value `no` is allowed in two cases only. For a
spherical atom, $`f_A(\mathbf{R}_S^{\mathrm T}\mathbf{h}) = f_A(\mathbf{h})`$, and the
dimension of symmetry operations would repeat the same numbers; this covers spherical atoms
other than the independent atoms, whose form factors are tabulated and need no table. For a
table that lists every atom of the unit cell, each symmetry image is an atom of its own, and the
sum over $`S`$ in eq. (4) is already the sum over atoms. An aspherical table of the asymmetric
unit must be expanded: its values at $`\mathbf{h}`$ alone cannot give those at
$`\mathbf{R}_S^{\mathrm T}\mathbf{h}`$. A table whose reflection list already holds every
symmetry equivalent, as a `.tsc` file does, is written with `.reflection_order` naming that
list.

**The form factors belong to the deposited structure.** In a refinement the densities are made
at the positions of one cycle and the atoms are then shifted, so the form factors of the last
cycle belong to positions that differ, by the last shift, from those in the CIF. A deposit does
not hold such a table. After the last cycle the program calculates the densities and the form
factors once more at the final positions, and with them the structure factors, the agreement
statistics, the least-squares matrix and the covariance of section 5.10, without shifting the
parameters again. Everything deposited then refers to one structure. The shifts that this last
calculation would have made are deposited as `_refine_ls.shift_over_su_max`, and show that the
refinement had converged.

**What the table allows.** With the deposited positions, thermal parameters and form factors,
any program can recalculate the structure factors by eq. (4) and must find the deposited
agreement statistics, covariance and shifts. The form factors are held fixed in this. A
refinement that moves the atoms further needs new densities, and so level 2 or level 3.

**Why the table is deposited, although it can be recalculated.** The form factors follow
from the density of level 2, but recalculating them needs the basis set, the density matrix,
the integration grid and the partition of the density, each as the original program
implemented them. With the table, a checking program needs no quantum-chemical code: eq. (4)
alone recalculates the structure factors and the deposited statistics, in seconds, the same
way for every method. The table also lets a later study refine again with the form factors
fixed, with other weights, another extinction or thermal model, or a subset of the
reflections, at no quantum-chemical cost.

**Its size.** The array holds atoms × reflections × symmetry operations × 2 numbers. For 30
atoms, 10 000 reflections and the 4 operations of $`P2_1/c`$ that is 19 MB in double
precision; for 50 atoms and 50 000 reflections, 160 MB. Single precision, seven significant
figures, is ample for form factors and halves these. A million deposits of 10 to 20 MB need 10
to 20 TB, which is modest: a single set of raw diffraction images is 1 to 10 GB. The table is
nevertheless the largest item of a deposit, about ten times the density matrix or the
molecular orbitals of the same molecule.

The same values as text, without the items above, are what Olex2, DiSCaMB and Jana exchange as
a `.tsc` file. Such a file may be deposited beside the array as a convenience; the array and
its items are the record.

### 5.10 Refinement, parameters and covariance

Reused from the core dictionary: `_refine_ls.structure_factor_coef`, `.matrix_type`,
`.weighting_scheme`, `.weighting_details`, `.hydrogen_treatment`, `.extinction_method`,
`.extinction_coef`, `.number_reflns`, `.number_parameters`, `.number_restraints`,
`.number_constraints`, `.goodness_of_fit_ref`, the R factors, `.shift_over_su_max`;
`_reflns.threshold_expression`; the restraints dictionary for any restraint.

`QCR_REFINEMENT`:

| item | meaning |
|---|---|
| `.software_id`, `.program_input_id` | the program and its input |
| `.wavefunction_cycles` | R; how many times the wavefunction was recalculated |
| `.wavefunction_convergence` | the largest shift over uncertainty at which recalculation stopped |
| `.least_squares_convergence` | the same, within one set of form factors |
| `.singular_value_threshold` | below which combinations of parameters are not refined |
| `.anharmonic_atoms` | list of labels, with the order refined |
| `.scale_factor`, `.scale_factor_su` | |
| `.largest_d_spacing`, `.smallest_d_spacing` | of the reflections used, Å |
| `.chi_squared` | R |
| `.residual_density_highest`, `.residual_density_lowest`, `.residual_density_rms` | R; e Å⁻³ |

`QCR_PARAMETER` (loop; the refined parameters in the order of the matrix):

| item | meaning |
|---|---|
| `.index` | key, from 1 |
| `.atom_site_label` | the atom, or `.` for a parameter of the whole crystal |
| `.kind` | `position`, `U`, `anharmonic-3`, `anharmonic-4`, `scale`, `extinction`, ... |
| `.component` | `x`, `y`, `z`; `11`, `22`, `33`, `12`, `13`, `23`; ... |
| `.value`, `.value_su` | the refined value and its standard uncertainty |
| `.last_shift_over_su` | R |

`QCR_COVARIANCE`:

| item | meaning |
|---|---|
| `.coordinate_system` | `cartesian` or `fractional`: the frame of the positions and ADPs it refers to |
| `.scaled_by_goodness_of_fit` | whether it has been multiplied by the squared goodness of fit |
| `.dimension` | R; the number of parameters |
| `.smallest_eigenvalue`, `.largest_eigenvalue` | R; their ratio shows how well the parameters are determined |
| `.largest_correlation` | R; with the two parameter indices |
| `.array_id` | the array, stored in full; or `.matrix`, the matrix as a list of lists in the text, for a small structure |

The matrix is

```math
\mathbf{C} = S^2 \left(\mathbf{A}^{\mathrm T}\mathbf{W}\mathbf{A}\right)^{-1} , \qquad (5)
```

where $`\mathbf{A}`$ holds the derivatives of the calculated structure factors with respect to
the parameters, $`\mathbf{W}`$ the weights, and $`S`$ the goodness of fit (or one, if
`.scaled_by_goodness_of_fit` is false). A constrained parameter, fixed by symmetry or by the user, is left
out of the list and of the matrix. The standard uncertainty of parameter $`i`$ is
$`\sqrt{C_{ii}}`$.

### 5.11 Reflections

Merged reflections with the calculated values, as now. The unmerged intensities are deposited as
well, in the same file or a companion: they are needed for the checks of section 8, and a
deposit without them is marked as not checkable in that respect.

`QCR_REFLECTION_SOURCE`:

| item | meaning |
|---|---|
| `.source_doi` | the publication or data set the intensities come from |
| `.source_relation` | `this-work`, `same-measurement`, `reprocessed-frames` |
| `.raw_data_doi` | the frames, if deposited |
| `.merging` | what was merged: equivalents, Friedel pairs |
| `.corrections` | list of corrections already applied: absorption, extinction, anomalous dispersion, thermal diffuse scattering |
| `.number_of_measured_reflections`, `.number_of_unique_reflections`, `.number_of_reflections_used`, `.mean_redundancy` | R |
| `.fingerprint` | R; added by the repository (section 8) |

### 5.12 Periodic calculations

Programs for periodic systems share no one description of the wavefunction. Crystal has Gaussian
functions summed over the lattice; CP2K has Gaussians with an auxiliary plane-wave grid; GPAW has
projector-augmented waves on a real-space grid. What they share is level 1, the form factors,
which is why that level is required. At level 2 a calculation names one of five representations; the fifth is in section 5.13.

| `.density_representation` | content | programs |
|---|---|---|
| `gaussian-molecular` | sections 5.5 and 5.6 | Tonto, ORCA, Gaussian, PySCF, Psi4 |
| `gaussian-periodic` | the same basis-set description, with k-points, or with the density matrix as blocks between cells | Crystal, CP2K, PySCF |
| `density-grid` | the density on a regular grid over the unit cell | GPAW, plane-wave programs |
| `native` | the program's own restart file, as a companion file with its digest, where nothing above can hold the state | any |

Further items of `QCR_CALCULATION` for a periodic calculation:

| item | meaning |
|---|---|
| `.k_point_mesh`, `.k_point_shift` | for example `[4 4 4]` and `[0 0 0]` |
| `.occupation_smearing` | scheme and width, or `none` |
| `.plane_wave_cutoff`, `.density_cutoff` | hartree |
| `.real_space_spacing` | Å |
| `.core_treatment` | `all-electron`, `pseudopotential`, `paw` |
| `.lattice_sum_tolerances` | the thresholds that truncate the sums over cells |
| `.cell_used` | the cell of the calculation as a matrix on the crystal axes, if it is not the unit cell |

`QCR_K_POINT` (loop): `.calculation_id`, `.id`, `.fract_x`, `.fract_y`, `.fract_z` (on the
reciprocal axes), `.weight`. An orbital names its k-point.

`QCR_DENSITY_MATRIX_BLOCK` (loop), for a density matrix in direct space: `.density_matrix_id`,
`.lattice_vector` (the cell of the second function, as three integers), `.array_id`.

`QCR_PSEUDOPOTENTIAL` (loop), for each pseudopotential or projector-augmented-wave data set:
`.calculation_id`, `.element`, `.name`, `.library`, `.version`, `.valence_electrons`,
`.digest_algorithm`, `.digest`.

`QCR_DENSITY_GRID`:

| item | meaning |
|---|---|
| `.calculation_id` | |
| `.content` | `all-electron`, `valence`, `pseudo-valence` |
| `.core_added` | how the density near the nuclei was restored, and on what grid, for a pseudopotential or projector-augmented-wave program |
| `.number_of_points` | list of three |
| `.origin`, `.axes` | on the crystal axes |
| `.integrated_electrons` | R |
| `.array_id` | the array, in electrons per Å³ (`_au` for per bohr³) |

A program that does not hold the density near the nuclei on its grid cannot reproduce its form
factors from the grid alone. `.core_added` must then say enough for another program to do the
same.

### 5.13 Densities taken from a library

Three methods build the density of the crystal from pieces computed beforehand, with no
calculation on the crystal itself. All three give a table of atomic form factors, so level 1 is
unchanged. They differ at levels 2 and 3.

| method | what is transferred | `.electronic_structure_method` | `.density_representation` | `.atomic_partition` |
|---|---|---|---|---|
| ELMO (Genoni) | extremely localised molecular orbitals of atoms, bonds and functional groups, rotated onto the molecule | `elmo-library` | `gaussian-molecular` | any, usually `hirshfeld` |
| Invariom (Dittrich) | multipole pseudoatoms, chosen by the atom's bonded neighbours | `multipole-databank` | `multipole-pseudoatoms` | `pseudoatom` |
| TAAM (Warsaw: the UBDB and MATTS databanks) | multipole pseudoatoms, chosen by atom type | `multipole-databank` | `multipole-pseudoatoms` | `pseudoatom` |

`QCR_LIBRARY` (loop; the library or databank used):

| item | meaning |
|---|---|
| `.id` | key |
| `.name`, `.version` | for example `MATTS`, `Invariom database`, `ELMO library` |
| `.source` | a DOI or address from which that version can be had |
| `.level_of_theory` | the method and basis set with which the library was made |

Further items for these methods:

| item | meaning |
|---|---|
| `_qcr_calculation.library_id` | the library |
| `_qcr_calculation_atom.library_entry` | the entry assigned to this atom: an atom type, an invariom name, or the fragment whose orbitals it takes |
| `_qcr_calculation_atom.library_match` | `exact`, `nearest` (no exact entry existed), or `none` (the atom was treated in another way, which `.atomic_partition_details` describes) |
| `_qcr_orbitals.orthogonal` | `no` for ELMOs, which are not orthogonal to each other |

- *ELMO.* The transferred orbitals make an ordinary wavefunction over Gaussian functions, and
  sections 5.5 and 5.6 hold it. The orbitals are not orthogonal, so eq. (2) does not give the
  density matrix from them; the density matrix is deposited as well and is the defining item.
  An ELMO region joined to a region treated by an ordinary calculation is two rows of
  `QCR_CALCULATION`.
- *Invariom and TAAM.* Level 2 is the multipole populations, the expansion and contraction
  parameters and the local axes of each atom, for which the electron density dictionary
  (`cif_rho`) already has names. They are used unchanged. Level 3 is the library, its version,
  and the entry given to each atom.

## 6. Arrays in companion files

An array is described in the CIF with the imgCIF categories, which already allow any number of
dimensions and 64-bit real elements:

- `_array_structure.id`, `.encoding_type` (`signed 64-bit real IEEE`), `.byte_order`
  (`little_endian`), `.compression_type` (`none`);
- `_array_structure_list.array_id`, `.index`, `.dimension`, `.precedence` (which index runs
  fastest);
- `_array_data_external_data.id`, `.uri`, `.format`, `.path`.

A new category `QCR_FILE` lists every companion file:

| item | meaning |
|---|---|
| `.id` | key |
| `.uri` | the file, relative to the CIF, or a DOI |
| `.role` | what it holds |
| `.size` | in bytes |
| `.digest_algorithm`, `.digest` | `SHA-256` and its value |

The container is **HDF5**: one companion file holds every array, each at a path named in
`_array_data_external_data.path`. The reasons:

- It is established in crystallography. Diffraction frames from current detectors are written in
  it (NeXus, NXmx), the "Gold Standard" for diffraction metadata pairs it with imgCIF (Bernstein
  *et al.*, 2020), and it is the only general container that imgCIF's `.format` lists.
- The electronic-structure formats of section 3 (TREXIO, the CECAM common data format) use it.
- Each array carries its own element type, byte order and dimensions, and can carry a check sum.

Two additions are asked of the imgCIF dictionary: a 64-bit complex element type, and digest
items in `ARRAY_DATA_EXTERNAL_DATA`. Until the first exists, a complex array is stored as real
and imaginary parts (section 5.6).

## 7. A sketch of the file

```
#\#CIF_2.0
data_urea_model
_qcr_deposit.format_version          0.1
_qcr_deposit.levels                  [1 2 3]

loop_
_qcr_software.id
_qcr_software.name
_qcr_software.version
_qcr_software.role
 s1  Tonto  26.12.10  [wavefunction form-factors refinement]

loop_
_qcr_calculation.id
_qcr_calculation.software_id
_qcr_calculation.density_representation
_qcr_calculation.electronic_structure_method
_qcr_calculation.DFT_functional_name
_qcr_calculation.spinorbital_kind
_qcr_calculation.charge
_qcr_calculation.multiplicity
_qcr_calculation.number_of_electrons
_qcr_calculation.number_of_basis_functions
_qcr_calculation.total_energy
_qcr_calculation.atomic_partition
_qcr_calculation.atomic_partition_details
_qcr_calculation.embedding_method
_qcr_calculation.embedding_radius
 c1  s1  gaussian-molecular  ks-dft  r2SCAN  restricted  0  1  32  172  -225.123456789
     tfvc-rho  {'stiffness':4}  charges-and-dipoles  8.0

loop_
_qcr_calculation_atom.calculation_id
_qcr_calculation_atom.index
_qcr_calculation_atom.atom_site_label
_qcr_calculation_atom.symmetry
_qcr_calculation_atom.Cartn_x
_qcr_calculation_atom.Cartn_y
_qcr_calculation_atom.Cartn_z
_qcr_calculation_atom.basis_id
_qcr_calculation_atom.role
_qcr_calculation_atom.used_for_form_factor
_qcr_calculation_atom.atomic_charge
 c1  1  O1  1_555  0.000000  2.789000  2.794148  b_O  fragment  yes  -0.31
 c1  2  C1  1_555  0.000000  2.789000  1.535321  b_C  fragment  yes   0.22
 ...

loop_
_qcr_basis.id
_qcr_basis.name
_qcr_basis.element
_qcr_basis.primitive_normalisation
_qcr_basis.cartesian_normalisation
_qcr_basis.order
 b_H  def2-TZVP  H  yes  uniform  {'1p':[s1 c0 c1]}
 b_O  def2-TZVP  O  yes  uniform  {'1p':[s1 c0 c1]  '2p':[s2 s1 c0 c1 c2]  '3p':[s3 s2 s1 c0 c1 c2 c3]}
 ...

loop_
_qcr_basis_shell.basis_id
_qcr_basis_shell.index
_qcr_basis_shell.angular_momentum
_qcr_basis_shell.kind
_qcr_basis_shell.exponents
_qcr_basis_shell.contraction_matrix
 b_H  1  0  pure  [34.0613410 5.1235746 1.1646626]  [[0.0060252 0.0450211 0.2018973]]
 b_H  2  0  pure  [0.3272304]                       [[1.0]]
 ...

_qcr_orbitals.calculation_id         c1
_qcr_orbitals.set                    molecular
_qcr_orbitals.degeneracy_tolerance   1.0e-6
loop_
_qcr_orbital.index
_qcr_orbital.kind
_qcr_orbital.energy
_qcr_orbital.occupation
_qcr_orbital.coefficients
 1  restricted  -19.163345678901  2.0  [0.995123456789 0.021234567890 ...]
 2  restricted  -14.371234567890  2.0  [0.000000000000 0.000000000000 ...]
 ...

loop_
_qcr_density_matrix.id
_qcr_density_matrix.calculation_id
_qcr_density_matrix.level
_qcr_density_matrix.kind
_qcr_density_matrix.number_type
_qcr_density_matrix.dimension
_qcr_density_matrix.array_id
 1  c1  scf  restricted  real  172  dm_1

loop_
_qcr_parameter.index
_qcr_parameter.atom_site_label
_qcr_parameter.kind
_qcr_parameter.component
_qcr_parameter.value
_qcr_parameter.value_su
 1  O1  position  z   2.7903  0.0002
 2  O1  U         11  0.0197  0.0001
 ...
_qcr_covariance.coordinate_system    cartesian
_qcr_covariance.scaled_by_goodness_of_fit        yes
_qcr_covariance.array_id             cov_1

loop_
_qcr_file.id
_qcr_file.uri
_qcr_file.role
_qcr_file.size
_qcr_file.digest_algorithm
_qcr_file.digest
 f1  urea.arrays.h5  'density matrix, covariance, grid'  5120000  SHA-256  9f2c...e1
```

The numbers in the sketch are for illustration.

## 8. The checking program, and fabricated data

**What is known of fabrication.** In the cases found in *Acta Crystallographica* E in 2009 and
2010, one measured data set was reused for several "new" structures: atoms were replaced by
others, the cell altered by a few per cent, some reflections removed. They were found by the
rigid-bond test and unusual bond lengths, and confirmed by comparing the deposited structure
factors of different papers (Harrison, Simpson and Weil, 2010). The editors noted that without
the structure factors the fraud could not have been found. In 2022 nearly a thousand entries of
the Cambridge Structural Database were tied to papers from a paper mill. In macromolecular
crystallography, data calculated from a model were detected by what they lacked: no solvent
contribution, and errors too regular to be measured (Janssen *et al.*, 2007; Rupp, 2012).

**Errors that the usual checks pass.** Fňukal, Chalupná and Hušák (2026) optimised the geometry
of 895 deposited molecular crystals with a periodic density functional calculation (r2SCAN with
a dispersion correction) and compared each with its deposited structure. The five fabricated
structures of 2010 that they tested were all found. So were errors that checkCIF and the
comparison with database geometry (Mogul) had passed: missing hydrogen atoms, two atoms with
their elements exchanged, disorder refined as one position, temperatures probably recorded
wrongly, and
a stated wavelength that disagreed with the refinement instructions in the same file. Of the
124 structures with a serious flag from one of the two usual tools only 13 had one from both,
and the calculation flagged a further 16 that both had passed. The three kinds of check find
different errors. The calculation is costly (each structure was given a 128-core computer for up to
six days), and it is not one of the checks of this document: it is a complementary check, to be
run with that program where a structure is in doubt. Four points of method from that work are
taken up below.

- *The calculation is an outside standard.* A database of deposited structures contains the
  errors it is used to find. A physical model does not, and its own errors are measured against
  neutron structures.
- *Thresholds come from a reference population*, not from judgement.
- *Cheap checks run first*, and a structure that fails them is not sent to an expensive one.
- *"Could not be judged" is a result*, kept apart from "passed".

**What a file format can and cannot do.**

- A digest shows that a file has not changed since the digest was taken. It does not show who
  made the file, nor that anything was measured. A person who fabricates the data computes the
  digest of the fabrication.
- A signature by a key the author does not hold (the instrument's, or the repository's with the
  time of deposit) would show origin. No diffractometer maker signs its frames at present, and
  frames can themselves be synthesised.
- A calculation is deterministic. A density matrix, a set of calculated structure factors or a
  covariance matrix that does not follow from the deposited inputs is exposed by repeating the
  calculation. The computed half of a deposit can therefore be verified.
- Measured data always carry some systematic error. Calculated values with random noise added are
  too clean, and tests of the residuals show it.

**The checks**, in three classes: A needs the deposit alone, B needs a calculation, C needs
the raw frames.

| | check | class | catches | misses |
|---|---|---|---|---|
| 1 | Every companion file has its stated size and digest | A | damage and later alteration | anything done before the digest |
| 2 | R factors, weights and goodness of fit recomputed from the deposited reflections | A | edited statistics | fabricated observations |
| 3 | The reflection list compared with every earlier deposit, allowing for a changed cell and removed reflections | A | one data set reused for several structures | new synthetic data |
| 4 | Residuals: normal probability plot, variation with intensity and resolution, fractal dimension of the residual density, the tests of Henn and Meindl; "too clean" is reported as well as "too poor" | A | calculated values plus random noise | a realistic simulation of errors |
| 5 | Unmerged data: the scatter of equivalent reflections agrees with their stated uncertainties and with the merging statistics; intensities respect the limit that counting statistics set | A | invented uncertainties; a merged list with no measurement behind it | simulated unmerged data with a proper error model |
| 6 | Rigid-bond test, ADP ratios, residual density at atoms, unusual distances | A | a replaced element | a consistent fabrication |
| 7 | Covariance matrix: symmetric, positive definite, plausible condition number; its diagonal reproduces the stated uncertainties; correlations required by symmetry are present | A | invented uncertainties | a matrix from another refinement |
| 8 | Orbitals and density matrix: orbitals orthonormal over the overlap; eq. (2) reproduces a deposited density matrix; eqs. (6) and (7) below | A | a damaged matrix; a matrix read in the wrong basis-function order | a valid matrix from another method |
| 9 | Structure factors recalculated from the density matrix, basis set, partition and grid | B | calculated values or R factors that do not follow from the model | fabricated observations |
| 10 | The wavefunction calculation repeated from the geometry, method, basis set and surroundings; energy and density matrix compared within a stated tolerance | B | a method or basis set other than the one stated | nothing of the measured half |
| 11 | The least-squares matrix rebuilt and inverted, eq. (5), and compared with the deposited covariance | B | uncertainties that do not follow from the data | |
| 12 | The frames integrated again and compared with the deposited intensities | C | intensities not derived from the frames | synthetic frames |
| 13 | Items that say the same thing twice agree: the wavelength with the dispersion corrections and with any embedded refinement instructions; the temperature with the size of the ADPs; the cell volume with the temperature; the formula with the list of atoms; the electrons and charge of each calculation with its atoms | A | a temperature or wavelength recorded wrongly; a file assembled from two refinements | values that are wrong consistently |
| 14 | Completeness of the model: every atom has a chemically possible number of bonded neighbours; no empty space large enough for a solvent molecule (40 Å³) is left unexplained; no higher space group fits the atoms; disorder is declared | A | missing hydrogen atoms; solvent left out; a space group that is too low | a complete model of the wrong compound |

For a restricted density matrix $`\mathbf P`$ with overlap matrix $`\mathbf S`$ and
$`N`$ electrons, check 8 is

```math
\mathrm{tr}\,(\mathbf{P}\mathbf{S}) = N , \qquad \mathbf{P}^{\mathrm T} = \mathbf{P} , \qquad (6)
```

and, for a matrix from a single determinant,

```math
\mathbf{P}\mathbf{S}\mathbf{P} = 2\,\mathbf{P} . \qquad (7)
```

For an unrestricted matrix eq. (7) holds for each spin without the factor two, and for a general
matrix for the whole $`2n \times 2n`$ matrix, which is Hermitian. A matrix that is not from a
single determinant has occupation numbers between zero and two instead.

A comparison after recalculation is made within a stated tolerance, never digit for digit:
programs, grids and linear-algebra libraries differ in the last figures.

**How thresholds are set.** Every threshold in the alerts below that is not exact is to be set
as Fňukal *et al.* (2026) set theirs:

1. *A reference population* of genuine deposits, from which known errors, and deposits with a
   serious alert from another check, have been removed.
2. *Levels from percentiles*: C above the 90th, B above the 95th, A above the 99th.
3. *The uncertainty of each percentile* from resampling the population. The 99th is the least
   certain.
4. *Two control sets*: deposits known to be right, which give the error of the check itself,
   and deposits known to be wrong, all of which must be flagged.

**What the program reports.** For every check one of four verdicts: serious alert, minor alert,
clean, or could not be judged, with the reason (data not deposited, calculation failed, outside
the scope of the check). Every number behind a verdict is written to a table, one row per
deposit, with defined column names, so that a survey of many deposits needs no reading of
messages.

**As checkCIF alerts.** Each check is written as checkCIF writes its tests: an identifier, a
level (A: serious, to be answered by the author; B: potentially serious; C: to be checked;
G: information) and the message shown. Thresholds marked `<x>` are not yet set.

| alert | check | level | message |
|---|---|---|---|
| QCR_001 | 1 | A | Companion file `<name>` is missing, or its size or digest differs from the value in the CIF |
| QCR_002 | 1 | B | No digest given for companion file `<name>` |
| QCR_010 | 2 | A | Recalculated goodness of fit `<x>` differs from the reported value `<y>` |
| QCR_011 | 2 | C | Reported weights cannot be reproduced from the stated weighting scheme |
| QCR_020 | 3 | A | Reflection data match those of deposit `<id>`, which reports a different compound, and no link to it is declared |
| QCR_021 | 3 | G | Reflection data match those of deposit `<id>`, declared as the same measurement |
| QCR_030 | 4 | B | Residuals show no systematic error: closer to pure random noise than `<x>`% of genuine deposits |
| QCR_031 | 4 | C | Residuals vary systematically with intensity or resolution |
| QCR_040 | 5 | B | No unmerged reflections deposited: the measurement cannot be checked against its uncertainties |
| QCR_041 | 5 | A | Scatter of equivalent reflections disagrees with their stated uncertainties by a factor `<x>` |
| QCR_042 | 5 | A | Intensities exceed the precision that counting statistics allow |
| QCR_050 | 6 | B | Rigid-bond test fails for bond `<A>`–`<B>`: difference `<x>` Å² |
| QCR_060 | 7 | A | Covariance matrix is not positive definite |
| QCR_061 | 7 | A | Standard uncertainty of parameter `<i>` disagrees with the covariance matrix |
| QCR_062 | 7 | C | Parameters `<i>` and `<j>` are correlated above `<x>` |
| QCR_070 | 8 | A | Trace of the density matrix over the overlap is `<x>`; the fragment has `<N>` electrons |
| QCR_071 | 8 | A | Orbitals are not orthonormal: the basis-function order or normalisation may not be as stated |
| QCR_072 | 8 | B | Density matrix from the orbitals differs from the deposited one by `<x>` |
| QCR_073 | 8 | G | Orbitals are not in the fixed form of section 5.6 |
| QCR_080 | 9 | A | Recalculated structure factors differ from the deposited ones: weighted R between them `<x>` |
| QCR_090 | 10 | A | Repeated calculation gives energy `<x>`; deposited `<y>` |
| QCR_091 | 10 | B | Repeated calculation gives a density matrix differing by `<x>` |
| QCR_100 | 11 | A | Rebuilt covariance matrix differs from the deposited one: largest ratio of uncertainties `<x>` |
| QCR_110 | 12 | A | Intensities integrated again from the frames differ from the deposited ones |
| QCR_111 | 12 | G | No raw frames deposited or linked |
| QCR_120 | 13 | B | Stated wavelength `<x>` Å disagrees with the dispersion corrections, or with the embedded refinement instructions (`<y>` Å) |
| QCR_121 | 13 | C | ADPs are those expected at about `<x>` K; the stated temperature is `<y>` K |
| QCR_122 | 13 | A | Calculation `<id>` has `<x>` electrons; its atoms and charge give `<y>` |
| QCR_123 | 13 | B | The chemical formula disagrees with the list of atoms |
| QCR_130 | 14 | B | Atom `<A>` has `<n>` bonded neighbours, which is not possible for `<element>`: a hydrogen atom may be missing |
| QCR_131 | 14 | B | Unexplained empty space of `<x>` Å³ in the cell |
| QCR_132 | 14 | B | The atoms fit the higher space group `<name>` |

**Comparison between deposits.** Check 3 is the only one that needs other deposits: it
needs every earlier one, and so the repository. It is the check that confirmed the cases of 2009
and 2010, and the format is arranged to make it easy.

- *A fingerprint, taken by the repository.* The reflections are put on the reduced cell and in
  the standard asymmetric unit of the Laue group, and scaled to unit mean intensity in shells of
  resolution. Two deposits are compared by the correlation of these intensities over the indices
  they share, after a search among those of similar reduced cell (within 5% in every length).
  An exact digest of the reflection list would not serve: in the known cases the cell had been
  altered and reflections removed, and either changes a digest completely.
- *Fingerprints can be exchanged without the data*, so that repositories can compare with each
  other, and a journal with a repository, before publication.
- *Honest reuse is declared.* The same measurement is often refined many times, with different
  models and by different people. A deposit states its source with
  `_qcr_reflection_source.source_doi` (the publication or data set the intensities come from) and
  `_qcr_reflection_source.source_relation` (`this-work`, `same-measurement`, `reprocessed-frames`). A match
  to a declared source is information (QCR_021); a match with no declaration and a different
  compound is the serious alert (QCR_020).

**Recommended policy.**

- Structure factors, unmerged where they exist, are required: every past detection depended on
  them.
- The repository takes the digests at deposit and signs them with the time, so that what was
  deposited cannot later be exchanged.
- The reflections are deposited in the form this document defines. Fňukal *et al.* could not
  run the reflection checks on 50 of 1100 deposits, because the intensities were in a form that
  no program could pass on.
- Checks of class A run on every deposit; checks 9 and 11 are cheap and run on every deposit
  too. Check 10 is expensive: it runs on request or on a sample, and only on a deposit that has
  passed checks 13 and 14.
- Raw frames are deposited where the journal provides for it.

## 9. Open points

- The prefix: whether `qcr` is free in the COMCIFS register.
- Names for the method and basis set, to be agreed with the authors of the draft computational
  chemistry dictionary.
- The names for periodic calculations (section 5.12) are a first sketch, to be agreed with the
  authors of programs that would write them.
- The reference population and the two control sets for the thresholds of section 8. For
  refinements with quantum-mechanical atoms the crystals measured with both X-rays and neutrons
  are the natural set of deposits known to be right.
- The fixed form for degenerate orbitals (section 5.6) has not been tried on real
  wavefunctions.

## 10. Route to adoption

This document is a proposal. Acceptance of a CIF2 block and companion files by the IUCr journals
and the repositories, and the place of the checks of section 8 in checkCIF, are to be settled
through the IUCr committees.

COMCIFS asks for a working group of subject experts, program authors, journal editors and
repositories, formed where possible through the relevant IUCr commission, here the Commission on
Quantum Crystallography. The group delivers a DDLm dictionary, a guide with examples, and a plan
for adoption and maintenance; COMCIFS reviews and approves. The second edition of
*International Tables* G notes the interest of quantum crystallography in such definitions.

## References

- H. J. Bernstein, J. C. Bollinger, I. D. Brown, S. Gražulis, J. R. Hester, B. McMahon,
  N. Spadaccini, J. D. Westbrook and S. P. Westrip, *J. Appl. Cryst.* **49**, 277 (2016).
- N. Spadaccini and S. R. Hall, *J. Chem. Inf. Model.* **52**, 1907 (2012).
- Dictionaries `cif_core`, `cif_img`, `cif_rho`, `cif_restr`, and the draft `cif_compchem`:
  https://github.com/COMCIFS
- T. Verstraelen *et al.*, *J. Comput. Chem.* **42**, 458 (2021); https://iodata.readthedocs.io
- E. Posenitskiy *et al.*, *J. Chem. Phys.* **158**, 174801 (2023).
- D. G. A. Smith *et al.*, *WIREs Comput. Mol. Sci.* **11**, e1491 (2021).
- J. P. Kenny, C. L. Janssen, E. F. Valeev and T. L. Windus, *J. Comput. Chem.* **29**, 562
  (2008).
- M. Scheffler *et al.*, *Nature* **604**, 635 (2022).
- L. M. Ghiringhelli *et al.*, *Sci. Data* **10**, 626 (2023).
- M. J. T. Oliveira *et al.*, *J. Chem. Phys.* **153**, 024117 (2020);
  https://escdf-specifications.readthedocs.io
- E. Bosoni *et al.*, *Nat. Rev. Phys.* **6**, 45 (2024).
- K. Lejaeghere *et al.*, *Science* **351**, aad3000 (2016).
- F. Kleemiss *et al.*, *Chem. Sci.* **12**, 1675 (2021).
- W. T. A. Harrison, J. Simpson and M. Weil, *Acta Cryst.* E**66**, e1 (2010).
- A. L. Spek, *Acta Cryst.* E**76**, 1 (2020).
- F. Fňukal, S. Chalupná and M. Hušák, *Acta Cryst.* B**82**, 569 (2026).
- B. J. C. Janssen, R. J. Read, A. T. Brünger and P. Gros, *Nature* **448**, E1 (2007).
- B. Rupp, *Acta Cryst.* F**68**, 366 (2012).
- S. C. Abrahams and E. T. Keve, *Acta Cryst.* A**27**, 157 (1971).
- K. Meindl and J. Henn, *Acta Cryst.* A**64**, 404 (2008); J. Henn and K. Meindl,
  *Acta Cryst.* A**70**, 499 (2014).
- H. J. Bernstein *et al.*, *IUCrJ* **7**, 784 (2020).
- L. M. J. Kroon-Batenburg, J. R. Helliwell, B. McMahon and T. C. Terwilliger, *IUCrJ* **4**, 87
  (2017).
