# CI execution time

One conditional saving applies to .github/workflows/test.yml. Group
pull request runs by workflow and PR number and cancel superseded runs.
Keep master pushes independent. A stale job cancelled just before Cort
avoids one test invocation, locally 3.542630 s at the median. Seven such
jobs represent 24.798410 runner-seconds using the same local estimate.
The four sequential output cases alone request 15.4 runner-seconds
across seven jobs. These are scenario estimates excluding queue time,
setup, cancellation overhead and lint. A run without overlap saves 0 s.
Hosted runner timings and overlap frequency are unknown.

The seven Emacs versions exercise distinct compatibility targets.
`make -n lint test` shows a shared Cask install and one byte compilation
per job. No Nix, Cargo, forced serial jobs or explicit CI tool compilation
appears. There is no explicit dependency cache or job timeout. Measure
cold and restored installs before caching version-specific .cask trees.
A timeout limits hangs and has no expected saving on successful runs.

All four action references use release tags. Workflow and lock file
remain unchanged. WORKFLOW_ACTIONS_LOCK_NEEDED: no
