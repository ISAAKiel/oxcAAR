## Submission

This is a small bug-fix release addressing the vignette ERROR on the CRAN
check page (deadline 2027-01-11).

When the OxCal distribution could not be downloaded, re-building the
vignette failed with "no 'restart' 'muffleWarning' found". The download
error handler re-signalled the warning object via `message(e)`.

- Download failures are now handled gracefully; `quickSetupOxcal()`
  returns `FALSE` instead of failing.
- The vignette does not evaluate OxCal-dependent code when OxCal is
  unavailable.
- The test that needs the download is skipped when the server is
  unreachable.

The release also contains a bug fix in `parseFullOxcalOutput()`.

## URL check

URLs under https://c14.arch.ox.ac.uk may currently time out. The OxCal
server has been taken down for announced maintenance (December 2026);
the URLs are valid and will be reachable again after the maintenance.

## Test environments

- Local: macOS (Apple Silicon), R 4.5.3
- win-builder: R-devel
- R-hub: linux, windows, macos-arm64 (R-devel)

## R CMD check results

0 errors | 0 warnings | 0 notes
