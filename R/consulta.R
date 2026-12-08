# Motor de consulta parametrizado - Hito 6
# Reutiliza la especificacion estadistica consolidada en H4 y H5.

# Recibe:
#   serie: tabla mensual de mora (fecha, mora_pct).
#   tasa: tabla mensual de tasas (fecha, tibc_consumo).
#   fecha_corte: ultimo dia del mes observado.
#   horizonte: numero entero de meses entre 1 y 6.
#
# Devuelve:
#   historia, pronostico del modelo final, referentes,
#   modelo ajustado y datos de auditoria.

consultar_mora <- function(serie, tasa, fecha_corte,
                          horizonte = 6L) {

  # 1. Validar parametros
  fecha_corte <- tryCatch(
    as.Date(fecha_corte),
    error = function(e) as.Date(NA_character_)
  )

  if (length(fecha_corte) != 1L || is.na(fecha_corte)) {
    stop("La fecha de corte no es valida.")
  }

  if (fecha_corte !=
      lubridate::ceiling_date(fecha_corte, "month") - 1) {
    stop("La fecha de corte debe ser el ultimo dia del mes.")
  }

  if (!is.numeric(horizonte) ||
      length(horizonte) != 1L ||
      !is.finite(horizonte) ||
      horizonte < 1 ||
      horizonte > 6 ||
      horizonte != as.integer(horizonte)) {
    stop("El horizonte debe ser un entero entre 1 y 6.")
  }

  horizonte <- as.integer(horizonte)
  origen <- lubridate::floor_date(fecha_corte, "month")

  # No aplicar retrospectivamente una especificacion
  # seleccionada con informacion posterior al origen.
  if (origen < as.Date("2023-12-01")) {
    stop("La consulta debe partir de diciembre de 2023.")
  }

  # 2. Comprobar estructura de los datos
  if (!all(c("fecha", "mora_pct") %in% names(serie))) {
    stop("La serie de mora no tiene las columnas requeridas.")
  }

  if (!all(c("fecha", "tibc_consumo") %in% names(tasa))) {
    stop("La tasa no tiene las columnas requeridas.")
  }

  serie$fecha <- as.Date(serie$fecha)
  tasa$fecha <- as.Date(tasa$fecha)
  if (anyNA(serie$fecha)) {
    stop("La serie de mora contiene fechas no validas.")
  }
  if (anyNA(tasa$fecha)) {
    stop("La tasa contiene fechas no validas.")
  }

  # 3. Restringir informacion al origen
  historia <- dplyr::filter(serie, fecha <= origen)
  tasa_disponible <- dplyr::filter(tasa, fecha <= origen)

  historia <- validar_meses_pronostico(
    historia, "mora_pct", "Serie de mora"
  )

  tasa_disponible <- validar_meses_pronostico(
    tasa_disponible, "tibc_consumo", "Tasa de interes"
  )

  if (max(historia$fecha) != origen) {
    stop("No existe una observacion para la fecha solicitada.")
  }

  # 4. Reutilizar el modelo estadistico existente
  resultado <- pronostico_piloto(
    serie = historia,
    tasa = tasa_disponible,
    origen = origen,
    horizonte = horizonte
  )

  ajuste <- resultado$ajustes[["Modelo final"]]

  # 5. Verificar convergencia
  if (!isTRUE(ajuste$code == 0L)) {
    stop("El modelo ARIMA no convergio.")
  }

  # 6. Extraer el pronostico principal
  pronostico <- dplyr::filter(
    resultado$pronosticos,
    modelo == "Modelo final"
  )

  # 7. Validar pronosticos e intervalos
  stopifnot(
    nrow(pronostico) == horizonte,
    all(pronostico$fecha > origen),
    all(is.finite(pronostico$pronostico)),
    all(is.finite(pronostico$inferior80)),
    all(is.finite(pronostico$superior80)),
    all(is.finite(pronostico$inferior95)),
    all(is.finite(pronostico$superior95)),
    all(pronostico$inferior95 <= pronostico$inferior80),
    all(pronostico$inferior80 <= pronostico$pronostico),
    all(pronostico$pronostico <= pronostico$superior80),
    all(pronostico$superior80 <= pronostico$superior95),
    all(resultado$regresoras_futuras$tasa_hasta <= origen)
  )

  # 8. Entregar resultados y trazabilidad
  list(
    fecha_corte = fecha_corte,
    origen = origen,
    horizonte = horizonte,
    historia = historia,
    pronostico = pronostico,
    referentes = dplyr::filter(
      resultado$pronosticos,
      modelo != "Modelo final"
    ),
    ajuste = ajuste,
    regresoras_futuras = resultado$regresoras_futuras,
    auditoria = list(
      inicio_entrenamiento = min(historia$fecha),
      fin_entrenamiento = max(historia$fecha),
      meses_entrenamiento = nrow(historia),
      ultima_tasa_usada = max(
        resultado$regresoras_futuras$tasa_hasta
      ),
      convergencia = ajuste$code,
      tipo_intervalos = "Gaussianos"
    )
  )
}
