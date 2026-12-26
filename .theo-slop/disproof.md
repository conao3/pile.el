# Stage 2 independent disproof

Audit commit `7336c51be32c43980cf05836820ef8a558995c4a`

Survived 3 / Disproved 2 / Vetoed 1

Counts include three audit findings, the performance and CI leads, and one explicit sleep veto. Emacs 30.1 with baseline dependency versions passed all 17 unchanged Cort cases. Preserve every symbol in api-surface.before.txt, key binding, section behavior and promise shape. No external consumer changes assumed.

## S1 (survived) Replace timing assumptions with observed output

`pile-tests.el:107-124`

The four cases request 0.60, 0.40, 0.60 and 0.60 seconds on their respective longest child paths. Sleeping cannot force separate reads. In a 0.264 s combined probe I launched two cat processes and one sh -c 'cat; exit 1' over pipes. I sent A1 C1 B1 C2 A2 B2 A3, waiting for each section's line count before the next write. Red started on A1 and reset before A3. Only A1 and A2 were colored. After EOF and marker detachment the codes were 0, 0, 1. This demonstrates the mechanism, not a measured suite speedup. Keep all four expectations, real concurrent routing, early completion of peers and both reset positions. Never just shrink the delays.

## S2 (survived) Fail on an unfinished child

`pile-tests.el:32-54,79-88,128-134`

Calling pile-tests--outputs with sh -c 'echo a1; echo a2; read x' returned (("a1" "a2")) after the ten-second deadline, matching the first output test. The child had no input. The run helper snapshots a running heading, then cleanup kills the buffer. The projection drops status and face. Full status assertions would catch this. Signal on remaining run headings before returning, retaining cleanup and the pre-launch deadline. Sharing polling code alone would not fix it. Allow intentional nonzero exits.

## S3 (disproved) Keep the invocation fallback and directory property

`pile.el:65-80,192-231,292-296`

New processes receive pile-invocation before publication and failed starts retain the pair. But ancestor 4e7e360 stores only pile-directory for a process. I loaded that revision in memory, ran echo legacy from /tmp/, waited for exit and reloaded the pinned pile.el without killing *pile*. The existing root survived. pile-copy-command copied echo legacy and pile-rerun stored the same argv and /tmp/. Removing the fallback loses both for existing sections. The sentinel does not migrate them.

## 10WH1 (survived) Skip unnecessary carriage motion for dense plain lines

`pile.el:113-141`

Using the 10wh.md loop with both functions byte-compiled in memory, all 12 paired ratios exceeded 10x. Each arm checked 1 MiB of inserted text. The guard must examine ANSI-decoded output for backspace or CR and the preceding character for comint-must-overwrite. The section heading ensures a preceding character. With no pending overwrite, LF only advances the scan. Raw promise output, ANSI state, markers and window handling must stay intact. The guarded filter passed all 17 cases including fragmented ANSI and backspace, and separate chunks old\r then new\n displayed only new. The Comint function text matched across upstream emacs-28.1, 28.2, 29.1, 29.4, 30.1, emacs-31 and master. Only 30.1 was executed. The property is internal. Keep a split overwrite regression test. No whole-command speedup is claimed.

## CI1 (disproved) Reject speculative cancellation savings

`.github/workflows/test.yml:1-32`

PR cancellation saves zero on isolated runs. No measured overlap or hosted costs support extrapolating seven local medians. The seven matrix entries cover distinct targets. make -n lint test shows a shared install and one compile. Neither caching nor timeout changes have measured successful-run savings. Keep workflow and lock intact.

## V1 (vetoed) Protect the interruption and cleanup victim

`pile-tests.el:169-190`

The original exec sleep 30 must remain alive for k. Its rerun must still be live when the buffer is killed. Natural expiry can invalidate both assertions. This is a separate safety exclusion from S1.

The JSON records the original and guarded timings in nanoseconds, in execution order. Fixed ordering can bias the estimate.

WORKFLOW_ACTIONS_LOCK_NEEDED: no
