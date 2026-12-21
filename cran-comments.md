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

- Local: macOS 27 (Apple Silicon), R 4.5.3
- R-hub (R-devel): linux, macos-arm64, windows, gcc16, ubuntu-clang
- win-builder: R-devel

## R CMD check results

Local: 0 errors | 0 warnings | 3 notes

- Possibly invalid URLs (timeouts) for https://c14.arch.ox.ac.uk, caused by
  the OxCal server maintenance described above.
- "unable to verify current time" and the skipped HTML Tidy validation are
  specific to the local setup.

R-hub: all platforms OK.
win-builder (R-devel): 1 NOTE, only the URL timeouts described above.

## Reverse dependencies

We checked 4 reverse dependencies (c14, nimbleCarbon, palimpsestr,
stratigraphr), comparing R CMD check results across the CRAN and dev
versions of this package.

- We saw 0 new problems.
- We failed to check 0 packages.

c14 and stratigraphr each show one ERROR with both the CRAN and the dev
version. Both come from their own tests/vignettes calling OxCal without
checking availability while the OxCal server is down; they are not caused
by this release. We have informed the maintainer.
