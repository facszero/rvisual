## Resubmission: rvisual 0.3.1

rvisual 0.3.0 was removed from CRAN on 2026-12-06 because its tests tried to
access the macOS keychain on the M1mac check machine, which opened a modal
dialog and blocked the check run (reported by Prof. Brian Ripley). I
apologise for the trouble. This version fixes that:

* The operating system keyring (optional 'keyring' package, in Suggests) is
  now only ever used in interactive sessions. In non-interactive sessions
  (R CMD check, Rscript, tests, examples, vignettes) the package never
  calls 'keyring'. It can also be disabled with
  options(rvisual.keyring = FALSE).
* The test that caused the problem called the real configuration code with
  a dummy API key. All tests now run with the keyring disabled (the keyring
  logic is tested with mocks only) and with R_USER_CONFIG_DIR pointing to a
  temporary directory, so they no longer read or write anything under
  tools::R_user_dir("rvisual") of the user running the checks.
* No other changes with respect to 0.3.0.

## R CMD check results

<!-- Completar con los resultados de los chequeos antes de enviar -->

0 errors | 0 warnings | 0 notes

## Test environments

<!-- Completar con lo que efectivamente se corrio -->

* Windows, R 4.5.3 (local): devtools::check(cran = TRUE)
* win-builder R-devel: devtools::check_win_devel()
* R-hub (GitHub Actions): linux, macos, windows

## Notes for CRAN

* The package never accesses the system keyring unless the session is
  interactive and the user has chosen to save an API key in the app settings.
* The package does not write to the user's home directory, the working
  directory or the global environment unless the user asks for it in the
  app (exporting files, choosing a working directory with an explicit
  button, or running generated code in the console after a confirmation
  dialog). Configuration is stored under tools::R_user_dir("rvisual").
* launch_rvisual() raises shiny.maxRequestSize while the app is open and
  restores the user's value on exit.
* Examples are wrapped in \dontrun{} because launch_rvisual() opens an
  interactive Shiny gadget.

## Downstream dependencies

None.
