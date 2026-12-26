# Stage 1 audit

All 17 Cort cases passed in each of ten fresh Emacs sessions. The median
wall time was 3.542630 s. The full source and test review covers the files
in audit.json. All three findings require independent verification.

## S1. Four output cases depend on elapsed time

At pile-tests.el lines 107-124 the longest child delays in successive
cases total 2.20 s, about 62% of the local median. Concurrent child
delays overlap. Sleep intervals cannot guarantee separate filter calls
under load. Check whether explicit child handshakes or filter calls like
those in pile-tests--chunk-boundaries preserve the intended ordering.
Keep coverage for real subprocess routing and independent color state.
The lifecycle child at line 169 is an interrupt and cleanup target and
is excluded.

## S2. Two polling loops differ on timeout

At pile-tests.el lines 37-46 and 128-134 both loops service process
events for up to 50 ms per iteration with a ten-second deadline.
The first starts its clock before launching commands and returns a
snapshot on expiry. An output-only assertion discards the running
status and can therefore miss a hung child that printed all expected
lines. Verify this case before sharing the helper and preserve the
launch deadline. No timeout occurred in the baseline.

## S3. The invocation fallback has no current producer

At pile.el lines 292-296 a process receives the command and directory
together before it becomes the section value. Startup failures keep
the pair directly. Only the fallback at lines 192-198 reads the extra
directory property. Check compatibility with sections created before
a package reload. Both copy and rerun depend on the original arguments.

No confirmed runtime defect, unconditional pass, redundant wrapper or
code-restating comment emerged. The output helper projects actual lines
and the face checks independently verify that the faces exist.
