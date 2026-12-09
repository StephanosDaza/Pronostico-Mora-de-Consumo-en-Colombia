# Pronóstico piloto: especificación fijada con el entrenamiento del H4.

# Comprueba meses consecutivos, únicos, ordenados y valores finitos.
# Recibe: tabla mensual, nombre de su columna de valores y etiqueta del origen de datos.
# Devuelve: la tabla ordenada; se detiene ante huecos, duplicados o valores faltantes.
validar_meses_pronostico <- function(datos, columna, etiqueta) {
  datos <- dplyr::arrange(datos, fecha)
  if (nrow(datos) < 2 || anyNA(datos$fecha) || anyDuplicated(datos$fecha) ||
      any(datos$fecha != lubridate::floor_date(datos$fecha, "month")) ||
      any(diff(lubridate::year(datos$fecha) * 12 + lubridate::month(datos$fecha)) != 1) ||
      any(!is.finite(datos[[columna]]))) {
    stop(paste(etiqueta, "debe tener meses consecutivos, únicos y valores finitos."))
  }
  datos
}

# Regresoras del modelo final, en el mismo orden que analisis/09_tasa.R.
# Recibe: fechas objetivo y tasa disponible hasta el origen (ya truncada).
# Devuelve: matriz numérica con rampas, promedio rezagado 6 meses y once ficticias.
regresoras_modelo_final <- function(fechas, tasa) {
  x <- dplyr::bind_cols(
    variables_intervencion(fechas)[, c("caida", "rebote_corto")],
    tasa_rezagada(fechas, tasa, 6)[, "tasa_p3_l6", drop = FALSE],
    ficticias_mensuales(fechas)
  )
  if (anyNA(x) || any(!is.finite(as.matrix(x)))) stop("Faltan tasas históricas para las regresoras.")
  as.matrix(x)
}

# Piloto de un origen: modelo final y cuatro referentes, sin buscar otra especificación.
# Recibe: serie de mora, tasa mensual, origen y horizonte entre 1 y 6.
# Devuelve: pronósticos, ajustes y regresoras futuras auditables. No usa observados futuros
# para ajustar. Supone que la tasa del mes del origen ya estaba disponible/publicada.
pronostico_piloto <- function(serie, tasa, origen, horizonte = 6L) {
  if (length(horizonte) != 1 || !is.finite(horizonte) || horizonte < 1 ||
      horizonte > 6 || horizonte != as.integer(horizonte)) stop("El horizonte debe ser entero entre 1 y 6.")
  origen <- as.Date(origen)
  if (length(origen) != 1 || is.na(origen) ||
      origen != lubridate::floor_date(origen, "month")) stop("El origen debe ser el primer día del mes.")
  train <- validar_meses_pronostico(dplyr::filter(serie, fecha <= origen), "mora_pct", "Entrenamiento")
  tasa <- validar_meses_pronostico(dplyr::filter(tasa, fecha <= origen), "tibc_consumo", "Tasa")
  if (max(train$fecha) != origen || nrow(train) < 36) stop("El entrenamiento debe terminar en el origen y tener al menos 36 meses.")
  fechas <- seq(origen, by = "month", length.out = horizonte + 1L)[-1]
  x <- regresoras_modelo_final(train$fecha, tasa)
  xf <- regresoras_modelo_final(fechas, tasa)
  stopifnot(identical(colnames(x), colnames(xf)), all(sumar_meses(fechas, -6) <= origen))
  y <- stats::ts(train$mora_pct, start = c(lubridate::year(train$fecha[1]),
                                         lubridate::month(train$fecha[1])), frequency = 12)
  ajustes <- list(
    "Modelo final" = estimar_con_regresoras(train$mora_pct, x, 1, 0, 0, 0),
    "ETS" = forecast::ets(y, model = "ZZZ")
  )
  hw <- forecast::hw(y, h = horizonte, seasonal = "additive", damped = FALSE, level = c(80, 95))
  ajustes[["Holt–Winters aditivo"]] <- hw$model
  pronos <- list(
    "Modelo final" = forecast::forecast(ajustes[["Modelo final"]], xreg = xf, level = c(80, 95)),
    "ETS" = forecast::forecast(ajustes$ETS, h = horizonte, level = c(80, 95)),
    "Holt–Winters aditivo" = hw,
    "Naive estacional" = forecast::snaive(y, h = horizonte, level = c(80, 95)),
    "Naive" = forecast::naive(y, h = horizonte, level = c(80, 95))
  )
  tabla <- purrr::imap_dfr(pronos, function(pr, nombre) {
    tibble::tibble(origen = origen, fecha = fechas, horizonte = seq_len(horizonte),
                   modelo = nombre, pronostico = as.numeric(pr$mean),
                   inferior80 = as.numeric(pr$lower[, "80%"]), superior80 = as.numeric(pr$upper[, "80%"]),
                   inferior95 = as.numeric(pr$lower[, "95%"]), superior95 = as.numeric(pr$upper[, "95%"]))
  })
  # Los meses exactos de tasa utilizados se guardan para revisar la disponibilidad.
  futuras <- dplyr::bind_cols(tibble::tibble(fecha = fechas,
    tasa_desde = sumar_meses(fechas, -8), tasa_hasta = sumar_meses(fechas, -6)), tibble::as_tibble(xf))
  list(pronosticos = tabla, ajustes = ajustes, regresoras_futuras = futuras)
}

# Trayectorias por bootstrap de residuos para el modelo final (errores ARIMA(1,1,0)).
# Es el mismo procedimiento de analisis/11_bootstrap_arima.R, aplicado a un solo origen.
# Recibe: ajuste del modelo final, fechas del entrenamiento, pronóstico puntual y réplicas.
# Devuelve: matriz réplicas × horizonte con trayectorias simuladas en niveles. Remuestrea
# residuos centrados de forma independiente y condiciona a coeficientes y regresoras.
trayectorias_bootstrap <- function(fit, fechas, puntual, replicas = 5000L) {
  phi <- unname(stats::coef(fit)[["ar1"]])
  residuos <- residuos_modelo(fit, fechas)$residuo
  stopifnot(is.finite(phi), abs(phi) < 1, all(is.finite(residuos)))
  h_max <- length(puntual)
  innovaciones <- matrix(sample(residuos - mean(residuos), replicas * h_max, replace = TRUE),
                         nrow = replicas)
  diferencia <- nivel <- numeric(replicas)
  trayectorias <- matrix(NA_real_, nrow = replicas, ncol = h_max)
  for (h in seq_len(h_max)) {
    diferencia <- phi * diferencia + innovaciones[, h]
    nivel <- nivel + diferencia
    trayectorias[, h] <- puntual[h] + nivel
  }
  trayectorias
}
