# CI execution time

## One conditional saving

In `ci.yml`, group pull request runs by workflow and PR number and cancel superseded runs. Keep master pushes independent by using a unique run ID for each. Both Emacs jobs currently continue on a superseded revision.

If cancellation reaches both jobs before the suite starts, the avoided test work alone is estimated at **5.456 s of runner time** per obsolete matrix, using two times the local 31.1 median of 2.727870 s. With one suite left the estimate is 2.728 s. With no overlap the saving is zero. Snapshot timing is unmeasured. These are conditional VM estimates and exclude queue time, setup, cancellation overhead and lint. Parallel jobs can overlap in wall time.

## Other checks

- CI has no explicit job timeout. A limit such as 30 minutes bounds stalled jobs with zero savings on normal runs. Check snapshot tail times before adopting a limit.
- Both workflows use release tags. purcell/setup-emacs v8.0 installs Emacs through Nix with a binary cache. Neither workflow configures a persistent runner cache for the Nix store or versioned .keg dependencies. There is no Cargo step, single-job restriction or explicit source build of CI tools.
- Three fresh Cloud clones using `git clone --depth 1 https://github.com/conao3/keg.el.git DEST` took 0.792680, 0.569007 and 0.530588 s at revision `361ef1a182aaeb4bc92307870e31de0fa15ec9a0`. A cache would save at most the clone cost before restore and validation. Keg and the Makefile vow install follow moving revisions. No net cache saving is established.
- Each matrix job runs make check once. Make shares the deps prerequisite between lint and build. The two versions cover distinct compatibility targets.
- The manual release workflow serializes releases and caps check, tag and publication at 30, 10 and 10 minutes. The check verifies the version commit and the tag job validates the bundle under separate permissions. Keep those jobs separate.

Workflow and action lock changes are unnecessary for this report.
