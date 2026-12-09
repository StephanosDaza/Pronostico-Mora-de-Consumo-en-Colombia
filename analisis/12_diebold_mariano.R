# Ejecutar desde la raíz del proyecto después de la corrida de origen móvil.
library(dplyr)
modelos <- c("Modelo final", "ETS", "Naive estacional", "Naive")
datos <- readr::read_csv("datos/procesados/h5/origen_movil_h5/pronosticos.csv", show_col_types = FALSE) |>
  filter(modelo %in% modelos)
stopifnot(nrow(datos) == 600L, !anyDuplicated(datos[c("origen", "horizonte", "modelo")]),
          all(is.finite(datos$error)), all(abs(datos$error - (datos$observado - datos$pronostico)) < 1e-10))

# Fecha objetivo y observado forman parte de la clave, para exigir comparaciones sobre el mismo dato.
pares <- datos |>
  select(origen, fecha, horizonte, observado, modelo, error) |>
  tidyr::pivot_wider(names_from = modelo, values_from = error) |>
  arrange(horizonte, origen)
stopifnot(nrow(pares) == 150L, !anyNA(pares), setequal(pares$horizonte, 1:6))

calcular_dm <- function(h, referente) {
  datos_h <- filter(pares, horizonte == h)
  stopifnot(nrow(datos_h) == 25L,
            all(datos_h$origen == seq(min(pares$origen), by = "month", length.out = 25L)),
            all(datos_h$fecha == seq(datos_h$origen[1], by = "month", length.out = 25L + h)[h + seq_len(25L)]))
  arima <- datos_h[["Modelo final"]]
  otro <- datos_h[[referente]]
  # Una pérdida ARIMA menos referente negativa favorece al ARIMA.
  # dm.test() aplica HLN con el horizonte h y la longitud de los errores emparejados.
  prueba <- forecast::dm.test(arima, otro, alternative = "less", h = h,
                             power = 2, varestimator = "bartlett")
  stopifnot(prueba$parameter[["Forecast horizon"]] == h, is.finite(prueba$statistic),
            is.finite(prueba$p.value))
  tibble(referente = referente, horizonte = h, n_pares = nrow(datos_h),
         rmse_arima = sqrt(mean(arima^2)), rmse_referente = sqrt(mean(otro^2)),
         diferencia_perdida = mean(arima^2 - otro^2),
         dm = unname(prueba$statistic), valor_p = prueba$p.value)
}

resultados <- tidyr::expand_grid(h = 1:6, referente = modelos[-1]) |>
  purrr::pmap_dfr(calcular_dm) |>
  mutate(valor_p_holm = p.adjust(valor_p, method = "holm"))
# Familia original del H5 (ETS y naive estacional, 12 contrastes), conservada para comparar.
originales <- resultados$referente %in% c("ETS", "Naive estacional")
resultados$valor_p_holm_12 <- NA_real_
resultados$valor_p_holm_12[originales] <- p.adjust(resultados$valor_p[originales], method = "holm")
stopifnot(nrow(resultados) == 18L, all(sign(resultados$dm) == sign(resultados$diferencia_perdida)))

carpeta <- "datos/procesados/h5/diebold_mariano_h5"
dir.create(carpeta, recursive = TRUE, showWarnings = FALSE)
readr::write_csv(resultados, file.path(carpeta, "resultados.csv"))
readr::write_csv(pares, file.path(carpeta, "errores_emparejados.csv"))
writeLines(c("Diebold–Mariano unilateral de cola izquierda, pérdida cuadrática, estimador Bartlett.",
             "forecast::dm.test aplica la corrección de Harvey–Leybourne–Newbold con h y 25 pares por contraste.",
             "Diferencia de pérdida: ARIMA menos referente. valor_p_holm cubre las 18 comparaciones (tres referentes);",
             "valor_p_holm_12 cubre solo las 12 frente a ETS y naive estacional.",
             capture.output(sessionInfo())), file.path(carpeta, "metodo_y_sesion.txt"))
print(resultados, n = Inf, width = Inf)
