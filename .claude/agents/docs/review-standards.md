# hprcc review standards

A ratchet (see haemProcessR ADR-0016): add a defect class when one bites, with
its incident; fix or delete an entry that has gone stale, and say so in the
commit. Keep it short. A rule that can become a test or check should become one.

## 1. Gate sequence

1. `R -q -e "pkgload::load_all('.'); testthat::test_local()"` passes. Run it
   with `TESTTHAT_PARALLEL=false` on the cluster: the parallel runner hung
   with no output in the gemini container (2026-12-18).
2. `rcmdcheck::rcmdcheck(args = "--no-manual")`: no new ERROR or WARNING.
3. Open a PR to `main`. Required checks: R-CMD-check on ubuntu devel, release
   and oldrel-1, and test-coverage. Branch protection is strict (up to date
   with main).
4. Copilot reviews after the PR opens, when it has quota. A zero-comment
   review can mean it did not run. Review the diff yourself regardless.
5. Version bump and NEWS in the same PR or a release PR. Tag `vX.Y.Z` and
   create the GitHub release after merging. Users pin versions.

## 2. Never touch

- Rulesets and branch protection, and never force-push (user instruction,
  2026-12-18). Other labs' pipelines build from this repo.

## 3. Defect checklist

- **Raw SLURM states.** Never compare a raw squeue/sacct string. Branch only
  on `check_slurm_status()`'s vocabulary, and extend `slurm_state_map` in
  `R/slurm_status.R` when SLURM shows a new state. Incident: `squeue` states
  leaked unmapped and sacct's `OUT_OF_MEMORY` was "unknown", so
  `get_result_path()` polled an OOM-killed job until timeout
  (haemProcessR #380, #194; fixed in 0.3.0).
- **"unknown" is not a branch to fall through.** Every status switch handles
  `"unknown"` explicitly, and never as success. Incident: `dispatch_with_deps()`
  ran the downstream function with no dependency when an upstream was
  unknown (fixed in 0.3.0).
- **Tests never reach the real scheduler.** A test that gets as far as
  `sbatch` must fake `system2` (it is mockable: `R/utils.R` binds it).
  Incident: "run_slurm_job returns script path if script exists" kept its
  pre-#39 premise and called the real `sbatch` whenever it was on PATH (found
  2026-12-18, rewritten in 0.3.0).

## 4. Verify, never assume

A green suite says the code honours what the tests assumed. Check behaviour
that depends on SLURM against real `squeue`/`sacct` output, and keep that
output in the test as the fixture (see `tests/testthat/test-slurm_status.R`).
