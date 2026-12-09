# Ejecutar desde la raíz del proyecto después de la corrida de origen móvil.
library(dplyr)
for (f in list.files("R", pattern = "\\.R$", full.names = TRUE)) source(f, encoding = "UTF-8")

leer <- function(path) readr::read_csv(path, show_col_types = FALSE)
modelos <- c("Modelo final", "ETS", "Naive estacional", "Naive")
serie <- validar_meses_pronostico(leer("datos/procesados/serie_partida.csv"), "mora_pct", "Serie de mora")
tasa <- leer("datos/procesados/tibc_mensual.csv")
creciente <- leer("datos/procesados/h5/origen_movil_h5/pronosticos.csv") |>
  filter(modelo %in% modelos) |>
  arrange(origen, horizonte, modelo)
origenes <- sort(unique(creciente$origen))
stopifnot(length(origenes) == 25L, HORIZONTE == 6L,
          all(origenes == seq(origenes[1], by = "month", length.out = 25L)),
          !anyDuplicated(creciente[c("origen", "horizonte", "modelo")]))

ajustes <- lapply(seq_along(origenes), function(i) {
  origen <- origenes[i]
  inicio <- sumar_meses(origen, -83)
  train <- filter(serie, fecha >= inicio, fecha <= origen)
  rampas <- variables_intervencion(train$fecha)
  stopifnot(nrow(train) == 84L, min(train$fecha) == inicio, max(train$fecha) == origen,
            sum(diff(rampas$caida) != 0) == 5L, sum(diff(rampas$rebote_corto) != 0) == 3L)
  piloto <- pronostico_piloto(train, tasa, origen, HORIZONTE)
  fit <- piloto$ajustes[["Modelo final"]]
  escala <- mean(abs(diff(train$mora_pct, lag = 12)))
  stopifnot(isTRUE(fit$code == 0L), escala > 0, is.finite(escala),
            all(piloto$regresoras_futuras$tasa_hasta <= origen))
  message(sprintf("Ventana fija %02d/25 | %s a %s", i, inicio, origen))
  list(pronosticos = piloto$pronosticos |> filter(modelo %in% modelos) |> mutate(escala_mase = escala),
       auditoria = tibble(origen = origen, inicio = inicio, fin = origen, meses = nrow(train),
                          ultima_tasa_usada = max(piloto$regresoras_futuras$tasa_hasta),
                          coef_caida = unname(coef(fit)[["caida"]]),
                          coef_rebote = unname(coef(fit)[["rebote_corto"]]),
                          especificacion_ets = piloto$ajustes$ETS$method, escala_mase_fija = escala))
})

clave <- c("origen", "fecha", "horizonte", "modelo")
referencia <- creciente |> select(all_of(clave), observado, escala_comun = escala_mase)
fija <- bind_rows(lapply(ajustes, `[[`, "pronosticos")) |>
  left_join(referencia, by = clave, relationship = "one-to-one") |>
  mutate(error = observado - pronostico, ventana = "Fija de 84 meses")
auditoria <- bind_rows(lapply(ajustes, `[[`, "auditoria"))
stopifnot(nrow(fija) == 600L, nrow(creciente) == 600L,
          nrow(anti_join(referencia, fija, by = clave)) == 0L,
          all(is.finite(fija$error)), all(is.finite(fija$escala_comun)),
          all(is.finite(auditoria$coef_caida)), all(is.finite(auditoria$coef_rebote)))

datos <- bind_rows(mutate(creciente, ventana = "Creciente", escala_comun = escala_mase), fija) |>
  mutate(tramo = if_else(origen <= origenes[13], "Primeros 13", "Últimos 12")) |>
  arrange(ventana, origen, horizonte, modelo)
por_ventana <- datos |>
  group_by(ventana, modelo, horizonte) |>
  summarise(n = n(), rmse = sqrt(mean(error^2)),
            mase = mean(abs(error) / escala_mase),
            mase_escala_creciente = mean(abs(error) / escala_comun), .groups = "drop")
por_tramo <- datos |>
  filter(ventana == "Creciente") |>
  group_by(tramo, modelo, horizonte) |>
  summarise(n = n(), rmse = sqrt(mean(error^2)),
            mase = mean(abs(error) / escala_mase), .groups = "drop")
stopifnot(nrow(por_ventana) == 48L, all(por_ventana$n == 25L),
          nrow(por_tramo) == 48L, all(por_tramo$n == if_else(por_tramo$tramo == "Primeros 13", 13L, 12L)))

# Tercera dimensión: exclusión de atípicos de la evaluación. Se toman los tres meses objetivo
# con mayor error absoluto medio entre los cuatro métodos (no solo del ARIMA, para no favorecerlo)
# y se recalculan las métricas sin esos meses, en todos los horizontes.
meses_dificiles <- creciente |>
  group_by(fecha) |>
  summarise(error_abs_medio = mean(abs(error)), n = n(), .groups = "drop") |>
  slice_max(error_abs_medio, n = 3)
sin_atipicos <- creciente |>
  filter(!fecha %in% meses_dificiles$fecha) |>
  group_by(modelo, horizonte) |>
  summarise(n = n(), rmse = sqrt(mean(error^2)),
            mase = mean(abs(error) / escala_mase), .groups = "drop")
stopifnot(nrow(meses_dificiles) == 3L, nrow(sin_atipicos) == 24L, all(sin_atipicos$n < 25L))

carpeta <- "datos/procesados/h5/sensibilidad_h5"
dir.create(carpeta, recursive = TRUE, showWarnings = FALSE)
readr::write_csv(por_ventana, file.path(carpeta, "metricas_por_ventana.csv"))
readr::write_csv(por_tramo, file.path(carpeta, "metricas_por_tramo.csv"))
readr::write_csv(datos, file.path(carpeta, "pronosticos.csv"))
readr::write_csv(auditoria, file.path(carpeta, "auditoria_ventana_fija.csv"))
readr::write_csv(meses_dificiles, file.path(carpeta, "meses_excluidos.csv"))
readr::write_csv(sin_atipicos, file.path(carpeta, "metricas_sin_atipicos.csv"))
writeLines(c("MASE: error absoluto dividido por el promedio de diferencias absolutas a rezago 12 en el entrenamiento de cada origen y ventana.",
             "MASE de escala común: usa el escalador de la ventana creciente para ambas ventanas en cada origen.",
             "Los tramos se definen por fecha de origen y usan los pronósticos de la ventana creciente.",
             capture.output(sessionInfo())), file.path(carpeta, "metodo_y_sesion.txt"))
print(filter(por_ventana, horizonte == 6L), n = Inf, width = Inf)
print(filter(por_tramo, horizonte == 6L), n = Inf, width = Inf)
print(meses_dificiles)
print(filter(sin_atipicos, horizonte == 6L), n = Inf, width = Inf)
