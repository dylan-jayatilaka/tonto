# Tonto documentation

Everything lives in this repository, versioned with the code it describes.

## Building

| | |
|---|---|
| [**Linux**](BUILDING_ON_LINUX.md) | Ubuntu/Debian, the best-supported platform |
| [**macOS**](BUILDING_ON_MACOS.md) | via Homebrew |
| [**Windows**](BUILDING_ON_WINDOWS.md) | via WSL2, and the four traps it adds |
| [**With MPI**](BUILDING_WITH_MPI.md) | a parallel build on any platform: the matching MPI, the build, the checks, running |

Each page is self-contained: prerequisites, build, tests, the build types and
parallel (MPI) builds for that platform.

## Running the programs

| | |
|---|---|
| [**Running Tonto**](RUNNING_TONTO.md) | the main program, its options and input conventions |
| [**Running `hart`**](RUNNING_HART.md) | standalone Hirshfeld atom refinement |
| [**Running `rgbi`**](RUNNING_RGBI.md) | Roby-Gould bond indices and their pictures |
| [**Installing the RGBI picture tools**](INSTALLING_RGBI.md) | LaTeX, Open Babel, mol2chemfig |
| [**Known issues and limits**](TONTO_KNOWN_ISSUES.md) | what Tonto does not do, or does wrongly, that you may meet in ordinary use |

## Methods

| | |
|---|---|
| [**The X-ray constrained SCF: convergence and the choice of lambda**](REPORT_ON_XCW_CONVERGENCE.md) | Why the constrained SCF blows up, the stiffness of the data per reflection, the effective number of parameters, AIC, BIC, GCV and leave-one-out from one run, leverage, the halting methods, and the cure |
| [**ADPs from rigid-body motion and internal modes**](REPORT_ON_MODE_FITTING.md) | TLS refinement against F, stiff-mode ADPs from a Hessian, and results on urea |
| [**Smearing the density between two atoms: `tc-tls`**](REPORT_ON_TC_TLS.md) | Two-centre thermal smearing from the rigid-body and mode model, its refinement, and results on urea and glycyl-L-alanine |
| [**Smearing the density between two atoms: the averages beyond first order**](REPORT_ON_TC_TLS_AVERAGES.md) | Numerical averages over the stiff modes and the rigid-body motion, and the average over the rigid-body rotation by formula |
| [**How each atom's electron density responds when the nuclei move**](REPORT_ON_ATOMIC_ED_RESPONSE.md) | The response of the density to nuclear displacement and electric fields, divided into atoms; rigid following and deformation; charge and dipole fluxes; uses in thermal smearing, force fields and optical properties; the literature |
| [**Embedding the molecule of a HAR in its crystal**](REPORT_ON_CRYSTAL_EMBEDDING.md) | The Coulomb embedding by the neighbours' density rotated from the molecule's own, fragment HAR, the later exchange and orthogonality (Shukla; Manby et al.), the literature; keywords, example input, checks, the routines |
| [**Pair stabilisers in two-centre structure factors**](REPORT_ON_PAIR_STABILIZERS.md) | The weight of each pair of atoms when a fragment's structure factor is summed over the space group; the petite list |
| [**Angular decomposition of electron density maps**](REPORT_ON_L_DECOMPOSITION_MAPS.md) | Local-moment maps from structure factors, the expansion about a centre, Hirshfeld atoms by angular character and their populations; keywords, code, checks, urea and gly-L-ala |
| [**The multipole Salvador atoms: `tfvc-l0` to `tfvc-l3`**](REPORT_ON_LN_TFVC.md) | The Salvador atom kept to its spherical harmonics up to l = n, nothing fitted; why the spherical atom fails; results on urea, L-alanine and glycyl-L-alanine with RHF, B3LYP and PBE0 in def2-SVP and def2-TZVP |
| [**Spherically averaged atom models and their form factors**](REPORT_ON_SAMS.md) | The `sph-` models, the form factor and its fit to four Gaussians, the SHELX, table and BUSTER formats, the least squares and the eigensolver behind a refinement, what is not done |
| [**The atomic density table: `INTERPOLATOR`**](REPORT_ON_INTERPOLATOR.md) | The octave table every kind of atom is kept on, the lookup without a search, how each atom fills it, the keywords, the cluster radius, the routines |
| [**MBIS atoms: the partition, its rigidity, and refinement with it**](REPORT_ON_MBIS_ATOMS.md) | Minimal-basis iterative stockholder atoms: the equations of the fit, how Tonto uses them, the keywords `oc-mbis` and `put_mbis_proatoms`, the routines, and results on urea and L-alanine against the Hirshfeld atom |
| [**A deposition format for quantum crystallographic refinements**](REPORT_ON_QCR_DEPOSITION_FORMAT.md) | A proposal for discussion: a CIF2 file with companion binary files holding the basis set, density matrix, integration grid, surrounding charges and dipoles, and covariance matrix; the existing conventions it follows; and the checks that make fabricated data hard to pass off |
| [**Relativity: the scalar X2C Hamiltonian**](REPORT_ON_RELATIVITY.md) | The equations and how they relate to Dyall's elimination of the small component; keywords, Gaussian nuclei, the routines, the checks against PySCF, what is left out |
| [**Integration grids for DFT and COSX**](REPORT_ON_GRID_OPTIMIZATION.md) | How the XC and COSX grids are built from one set of parameters, how their error is measured on a fixed density, the partition, the test systems, and the results |
| [**A sum of Gaussians for 1/r: where it wins**](REPORT_ON_GAUSSIAN_1_ON_R_FIT.md) | What a Gaussian expansion of the Coulomb kernel buys and costs: analytic integrals, grids, tensor hypercontraction, COSX, periodic systems |

## Learning

| | |
|---|---|
| [**Workshop**](../workshop/WORKSHOP.md) | four worked exercises: HAR, bond indices, XCW fitting, deformation density |
| [**Workshop answers**](../workshop/WORKSHOP_ANSWERS.md) | answers to the questions in the workshop |
| [**`workshop/examples/`**](../workshop/examples) | the input files those exercises run |
| [**`workshop/`**](../workshop) | the workshop, its answers, and the slides and notes as PDFs |

## Developing

| | |
|---|---|
| [**Source and executable layout**](TONTO_LIBRARY_STRUCTURE.md) | what lives where, and the module structure |
| [**The Foo language**](FOO_GRAMMAR_DOCUMENTATION.md) | the language and its translation to Fortran |
| [**Foo compared with Fortran**](FOO_LANGUAGE_VS_FORTRAN.md) | for readers who know Fortran |
| [**Continuous integration**](TONTO_CONTINUOUS_INTEGRATION.md) | what each workflow runs, and what each badge means |
| [**Running the tests, and blessing**](TONTO_BLESSING_TESTS.md) | the loose criterion, why two machines differ in the last bits, and how to bless by hand |
| [**Call graphs**](TONTO_CALL_GRAPHS.md) | call/use graphs and dead-code elimination |
| [**Repository branches**](TONTO_REPOSITORY_BRANCHES.md) | what is live, what was archived, and how to recover it |
| [**Editing with vim**](TONTO_EDITING_WITH_VIM.md) | tags, folding, completion |

## Work in progress

These cover items still in flight. They are long on purpose — what was measured, what was
ruled out, what was decided — and **each is deleted when its item closes**, its durable
residue moving into the pages above.

| | |
|---|---|
| [**Tasks and history**](../TASKS_AND_HISTORY.md) | the live work: the handover, then every open issue by theme |
| [**Developer reference**](TONTO_DEVELOPER_INFO.md) | writing parallel (MPI) code in Foo, and build and test traps |
| [**Deblurring density maps with a benchmarked prior**](TASK_DEBLURRING_WITH_A_PRIOR.md) | a science idea filed for later: the arguments, the relation to density modification, the protein case, and the first test |
| [**Tonto and MPI**](TASK_MPI.md) | the parallel build's numerics and its defect register |
| [**A shared frame for plots and cell maps**](TASK_PLOT_AXES.md) | the `PLOT_AXES` type, the local-frame moments, and cube files that VESTA reads as whole molecules |
| [**Options and data apart, for plots and cell maps**](TASK_PLOT_OPTIONS.md) | `PLOT_OPTIONS`, `CELL_MAP_OPTIONS` and `SCF_OPTIONS` as what a user types; `PLOT_GRID` and `CELL_MAP` as the light data types; the plan |
| [**Dispersion corrections**](TASK_DISPERSION_CORRECTIONS.md) | anomalous dispersion, Bijvoet pairs, and the residual density map |
| [**DFT standardisation**](TASK_DFT_STANDARDISATION.md) | the DFT machinery, its silent defects, and the libxc plan |
| [**Extinction correction**](TASK_EXTINCTION_CORRECTION.md) | why it has been dormant, its defect register, and the plan to bring it back |
| [**GoF², not chi2**](TASK_GOF2_NOT_CHI2.md) | the misnamed goodness of fit, and reporting GoF in place of its square |
| [**Nearest-neighbour HAR**](TASK_NN_HAR_REACTIVATION.md) | HAR on a covalent network solid, and where the sus go wrong |
| [**Bader basin analysis**](TASK_BADER_BASIN_PORT.md) | the `archive/Bader` port, and the two defects found by running it |
| [**MP2 teaching lab**](TEACHING_MP2.md) | the two non-default MP2 programs, and how they were validated |
| [**cctbx into Tonto**](TASK_CCTBX_INTO_TONTO.md) | the refinement capabilities Tonto lacks, and the plan to write them in Foo |
| [**gfortran-16 debug builds**](TASK_GFORTRAN16_PORT.md) | a compiler bug, and the build workaround |
| [**Project history**](PROJECT_HISTORY.md) | why the ANTLR4 translator exists, and what the milestones found |
