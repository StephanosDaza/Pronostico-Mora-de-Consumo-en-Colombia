# Ejecutar desde la raíz del proyecto después de generar la partición (02).
library(dplyr)
for (f in list.files("R", pattern = "\\.R$", full.names = TRUE)) source(f, encoding = "UTF-8")

leer <- function(nombre) readr::read_csv(file.path("datos/procesados", nombre), show_col_types = FALSE)
serie <- validar_meses_pronostico(leer("serie_partida.csv"), "mora_pct", "Serie de mora")
tasa <- leer("tibc_mensual.csv")
particion <- leer("particion.csv")
origenes <- seq(particion$primer_origen[[1]], by = "month", length.out = N_ORIGENES)
modelos <- c("Modelo final", "ETS", "Holt–Winters aditivo", "Naive estacional", "Naive")
stopifnot(length(origenes) == 25L, HORIZONTE == 6L,
          max(origenes) == particion$ultimo_origen[[1]],
          sumar_meses(max(origenes), HORIZONTE) == particion$ultimo_pronostico[[1]])

ajustes <- lapply(seq_along(origenes), function(i) {
  origen <- origenes[i]
  message(sprintf("Origen %d/%d — %s", i, length(origenes), origen))
  piloto <- pronostico_piloto(serie, tasa, origen, HORIZONTE)
  fit <- piloto$ajustes[["Modelo final"]]
  if (!isTRUE(fit$code == 0L)) stop("El ARIMA no convergió en ", origen)
  if (!all(piloto$regresoras_futuras$tasa_hasta <= origen)) stop("Tasa posterior al origen ", origen)
  train <- filter(serie, fecha <= origen)
  escala <- mean(abs(diff(train$mora_pct, lag = 12)))
  stopifnot(is.finite(escala), escala > 0)
  list(pronosticos = mutate(piloto$pronosticos, escala_mase = escala),
       auditoria = tibble(origen = origen, inicio_entrenamiento = min(train$fecha),
                          fin_entrenamiento = max(train$fecha), meses_entrenamiento = nrow(train),
                          ultima_tasa_usada = max(piloto$regresoras_futuras$tasa_hasta),
                          especificacion_ets = piloto$ajustes$ETS$method,
                          codigo_arima = fit$code))
})

# Incorporar la mora observada una vez producidos los pronósticos.
resultados <- bind_rows(lapply(ajustes, `[[`, "pronosticos")) |>
  left_join(select(serie, fecha, observado = mora_pct), by = "fecha", relationship = "many-to-one") |>
  mutate(error = observado - pronostico) |>
  arrange(origen, horizonte, modelo)
auditoria <- bind_rows(lapply(ajustes, `[[`, "auditoria"))

esperados <- tidyr::expand_grid(origen = origenes, horizonte = seq_len(HORIZONTE), modelo = modelos)
claves <- select(resultados, origen, horizonte, modelo)
stopifnot(nrow(resultados) == 750L, !anyDuplicated(claves), nrow(anti_join(esperados, claves,
          by = c("origen", "horizonte", "modelo"))) == 0L,
          all(meses_entre(resultados$origen, resultados$fecha) == resultados$horizonte),
          all(vapply(select(resultados, where(is.numeric)), function(x) all(is.finite(x)), logical(1))),
          all(resultados$inferior95 <= resultados$inferior80),
          all(resultados$inferior80 <= resultados$pronostico),
          all(resultados$pronostico <= resultados$superior80),
          all(resultados$superior80 <= resultados$superior95),
          all(auditoria$fin_entrenamiento == auditoria$origen),
          all(diff(auditoria$meses_entrenamiento) == 1L))

carpeta <- "datos/procesados/h5/origen_movil_h5"
dir.create(carpeta, recursive = TRUE, showWarnings = FALSE)
readr::write_csv(resultados, file.path(carpeta, "pronosticos.csv"))
readr::write_csv(auditoria, file.path(carpeta, "auditoria_origenes.csv"))
