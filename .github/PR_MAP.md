# PR map: MPAS-Dev/MPAS-Model ↔ NCAR/MPAS-Model-CI

Update this file when a PR opens, changes shape, or closes. Status as of 2026-12-02.
Branches that head an open PR must not be deleted or renamed (that closes the PR).

## CI pull requests to MPAS-Dev

| Upstream PR | Head branch (this repo) | Status | Notes |
|---|---|---|---|
| #1469 CPU compilers + ECT | `feature/ci-cpu-testing` | Merged 2026-10-05, then removed from `develop` | Merge `1195a98f7` is not in `develop` history (no revert commit). ECT variant preserved on `feature/ci-build-test`. |
| #1524 CPU build tests (GNU, OneAPI, NVHPC) | `feature/ci-cpu-testing` | Open | Replaces #1469. Source of truth for files in `.github/shared-paths.list`. |
| #1518 PT-Scotch build test | `feature/ci-scotch-build` | Closed | Continued as fork PR #86. Related: #1472 (build option). |
| #1443 Nsight profiling | — | Closed | NCAR-only; `profile-gpu-nsight.yml` on master. |

## GPU optimization pull requests (from the 2026 hackathon)

| Kernel (line) | Upstream PR | Fork branch |
|---|---|---|
| advance_acoustic_step 3964 | #1477 | `hack26_advance_acoustic_step_3964` |
| advance_acoustic_step 3976 | #1512 | `hack26_advance_acoustic_step_3976` |
| divergence_damping_3d 4160 | #1488 | `hack26_divergence_damping_4160` |
| advance_scalars 4760 / 4857 | #1492, #1521 (#1476 closed) | — |
| advance_scalars_mono 5481 | #1493 | `hack26_advance_scalars_mono_5481` |
| advance_scalars_mono 5555 | #1494 | `hack26_advance_scalars_mono_5555` |
| compute_dyn_tend 6480 | #1530 | `atmosphere/opt_dyn_tend_6480` (PR head) |
| compute_dyn_tend 6652 | #1491 | `hack26_dyn_tend_6652` |
| compute_solve_diagnostics 7134 | #1490 | `hack26_compute_solve_7134` |
| compute_solve_diagnostics 7313 | #1489 | `hack26_compute_solve_diagnostics_7313` |
| compute_solve_diagnostics 7418 | #1484 | `hack26_compute_solve_diagnostics_7418` |
| halo-exchange data transfers | #1471 | — |
| **recover_large_step_variables 4484** | **none** | `hack26-largeStepVar4484` |
| **compute_dyn_tend theta 6812** | **none** | `hack26_compute_dyn_tend_work_6812` |
| **solve_diagnostics ke 7276** | **none** | `hack26` (fork PR #57) |
| **NVTX ranges** (`-DMPAS_NVTX_RANGES`) | **none** | `hack26` family |

Bold rows exist only in this repo. Full hackathon backup: `hack26`, `cherry-hotfix-8.4.2-dyntend`.

## Open fork pull requests

| Fork PR | Branch | Topic |
|---|---|---|
| #30 | `atmosphere/deep_cam_cesm` | Deep atmosphere (upstream #1415) with CI |
| #47 | `feature-ci-nsys-cuda-aware-mpi` | CUDA-aware MPI for Nsight profiling |
| #70 | `hack26_diagnostics_work_7134` | D. Howard diagnostics opts (compare with #1490) |
| #77 | `perf-cpu-vs-gpu-on-hack26` | Perf workflow on hack26 (perf already on master) |
| #86 | `feature/ci-scotch-build` | PT-Scotch build test |
| #88 | `ci-ect-cases-lean` | ECT case registry, NOAA/GSL BFB regression |
