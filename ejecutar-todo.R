# Ejecuta el análisis completo y genera el informe HTML.
# En una terminal abierta en la raíz del repositorio, ejecuta Rscript ejecutar-todo.R.
# local() mantiene las variables de control del maestro en su propio entorno.
local({
  # file.exists() devuelve TRUE o FALSE según si existe la ruta desde la carpeta actual.
  # ! invierte ese valor y || significa «o». Si falta un archivo, stop() detiene el script.
  if (!file.exists("renv.lock") || !file.exists("analisis_inicial.qmd")) {
    stop("Ejecuta Rscript ejecutar-todo.R desde la raíz del repositorio.", call. = FALSE)
  }

  # Usa la ruta indicada en QUARTO_PATH. Si no está definida, busca Quarto en el PATH.
  # Sys.getenv() lee esa variable. Sys.which() devuelve la ruta del ejecutable que encuentra.
  # unname() quita la etiqueta del resultado y conserva la ruta. nzchar() detecta texto no vacío.
  quarto <- Sys.getenv("QUARTO_PATH", unset = unname(Sys.which("quarto")))
  if (!nzchar(quarto) || !file.exists(quarto)) {
    stop("Instala Quarto y agrégalo al PATH o configura QUARTO_PATH con la ruta al ejecutable.",
         call. = FALSE)
  }

  # Configura UTF-8 para leer los scripts con tildes. Quarto hereda esta configuración.
  # l10n_info() devuelve información del entorno y [["UTF-8"]] extrae ese dato por nombre.
  # Sys.setlocale() ajusta R y Sys.setenv() deja el valor disponible para Quarto.
  if (!l10n_info()[["UTF-8"]]) {
    locale_utf8 <- if (.Platform$OS.type == "windows") ".UTF-8" else "C.UTF-8"
    suppressWarnings(Sys.setlocale("LC_CTYPE", locale_utf8))
    if (!l10n_info()[["UTF-8"]]) {
      stop("Configura una locale UTF-8 para ejecutar los scripts de R.", call. = FALSE)
    }
    Sys.setenv(LC_ALL = locale_utf8)
  }

  # .Rprofile suele activar renv al arrancar R. Aquí se activa también al omitir ese perfil.
  # La restauración instala en la biblioteca del proyecto las versiones fijadas en renv.lock.
  # isNamespaceLoaded() comprueba si R ya cargó el paquete. source() ejecuta un archivo R.
  # options() configura la sesión. renv::restore() llama a restore() del paquete renv.
  if (!isNamespaceLoaded("renv")) source("renv/activate.R")
  options(renv.config.pak.enabled = FALSE)
  if (.Platform$OS.type == "windows") {
    # Para R 4.4, el repositorio de binarios de CRAN conserva las versiones del lockfile.
    options(pkgType = "binary", renv.config.ppm.enabled = FALSE)
  }
  renv::restore(prompt = FALSE)

  # lockfile_read() lee el archivo y $Packages extrae la lista de paquetes que contiene.
  registros <- renv::lockfile_read("renv.lock")$Packages
  # vapply() aplica una función a cada elemento. character(1L) exige un texto por elemento.
  # Aquí toma $Version de cada registro y devuelve un vector con un nombre por paquete.
  versiones <- vapply(registros, function(registro) registro$Version, character(1L))
  # names() obtiene esos nombres. packageDescription() consulta el paquete instalado.
  # fields = "Version" pide solo la versión y as.character() la convierte en texto.
  instaladas <- vapply(names(versiones), function(paquete) {
    as.character(utils::packageDescription(paquete, fields = "Version"))
  }, character(1L))
  # [] filtra los nombres. is.na() detecta versiones ausentes y != detecta las distintas.
  # | combina ambas condiciones paquete por paquete. length() cuenta los casos encontrados.
  diferencias <- names(versiones)[is.na(instaladas) | versiones != instaladas]
  if (length(diferencias)) {
    # paste() reúne todos los nombres en un mensaje separado por comas.
    stop("Versiones distintas de renv.lock: ", paste(diferencias, collapse = ", "), call. = FALSE)
  }

  # Los pasos 01 a 09 preparan los datos y ajustan el modelo. Los pasos 10 a 13 lo validan
  # y el 14 produce el pronóstico desde la fecha de corte.
  # c() reúne los nombres en un vector y file.path() añade la carpeta analisis a cada uno.
  pasos <- file.path("analisis", c(
    "01_construir_serie.R",
    "02_particion.R",
    "03_transformacion.R",
    "04_integracion.R",
    "05_identificacion.R",
    "06_estimacion.R",
    "07_diagnostico.R",
    "08_intervencion.R",
    "09_tasa.R",
    "10_origen_movil.R",
    "11_bootstrap_arima.R",
    "12_diebold_mariano.R",
    "13_sensibilidad.R",
    "14_pronostico_final.R"
  ))

  # for recorre las rutas y source() ejecuta el archivo de cada paso.
  # tryCatch() captura un error y conditionMessage() obtiene su mensaje original.
  for (paso in pasos) {
    message("\nEjecutando ", paso)
    tryCatch(
      source(paso, encoding = "UTF-8"),
      error = function(e) stop("Falló ", paso, ": ", conditionMessage(e), call. = FALSE)
    )
  }

  # Quarto usa la misma instalación de R y la misma biblioteca para generar el HTML.
  # R.home("bin") y renv::paths$library() devuelven las rutas que recibe Quarto.
  # system2() invoca la herramienta con los argumentos render y analisis_inicial.qmd.
  # Quarto devuelve un código de salida. El valor 0 indica que terminó correctamente.
  message("\nRenderizando analisis_inicial.qmd")
  Sys.setenv(QUARTO_R = R.home("bin"), R_LIBS = renv::paths$library())
  estado <- system2(quarto, c("render", "analisis_inicial.qmd"))
  if (estado != 0L) {
    stop("Quarto no pudo renderizar analisis_inicial.qmd (código ", estado, ").", call. = FALSE)
  }
})
