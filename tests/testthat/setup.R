# Aislamiento de los tests: nada de esto debe tocar la maquina de quien los
# corre (politica de CRAN).
#
# * La configuracion va a un directorio temporal, no a
#   tools::R_user_dir("rvisual") del usuario.
# * El llavero del sistema operativo queda desactivado: en macOS, escribir
#   en el llavero abre un dialogo modal que bloquea el chequeo. Los tests que
#   prueban la logica del llavero lo simulan con local_mocked_bindings().
withr::local_envvar(
  R_USER_CONFIG_DIR = tempfile("rvisual-config-"),
  .local_envir = testthat::teardown_env()
)
withr::local_options(
  rvisual.keyring = FALSE,
  .local_envir = testthat::teardown_env()
)
