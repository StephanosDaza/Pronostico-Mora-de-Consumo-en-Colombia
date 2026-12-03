# Ejecutar desde la raíz del proyecto, después de la corrida de origen móvil.
library(dplyr)
for (f in list.files("R", pattern = "\\.R$", full.names = TRUE)) source(f, encoding = "UTF-8")

leer <- function(path) readr::read_csv(path, show_col_types = FALSE)
serie <- leer("datos/procesados/serie_partida.csv")
tasa <- leer("datos/procesados/tibc_mensual.csv")
gauss <- leer("datos/procesados/h5/origen_movil_h5/pronosticos.csv") |>
  filter(modelo == "Modelo final") |>
  arrange(origen, horizonte)
origenes <- unique(gauss$origen)
stopifnot(length(origenes) == 25L, nrow(gauss) == 150L,
          !anyDuplicated(gauss[c("origen", "horizonte")]))

replicas <- 5000L
semilla <- 202604L
set.seed(semilla)

pares <- lapply(seq_along(origenes), function(i) {
  origen <- origenes[i]
  base <- filter(gauss, .data$origen == .env$origen)
  train <- filter(serie, fecha <= origen) |> arrange(fecha)
  tasa_origen <- filter(tasa, fecha <= origen)
  x <- regresoras_modelo_final(train$fecha, tasa_origen)
  xf <- regresoras_modelo_final(base$fecha, tasa_origen)
  fit <- estimar_con_regresoras(train$mora_pct, x, 1, 0, 0, 0)
  original <- forecast::forecast(fit, xreg = xf, level = c(80, 95))
  stopifnot(length(base$horizonte) == HORIZONTE, all(base$horizonte == seq_len(HORIZONTE)),
            isTRUE(fit$code == 0L),
            all(sumar_meses(base$fecha, -6) <= origen),
            max(abs(as.numeric(original$mean) - base$pronostico)) < 1e-8,
            max(abs(original$lower - as.matrix(base[c("inferior80","inferior95")]))) < 1e-8,
            max(abs(original$upper - as.matrix(base[c("superior80","superior95")]))) < 1e-8)
  phi <- unname(coef(fit)[["ar1"]])
  residuos <- residuos_modelo(fit, train$fecha)$residuo
  stopifnot(is.finite(phi), abs(phi) < 1, all(is.finite(residuos)))
  innovaciones <- matrix(sample(residuos - mean(residuos), replicas * HORIZONTE, replace = TRUE),
                         nrow = replicas)

  # El desvío en diferencias sigue u_h = phi * u_(h-1) + innovación_h.
  # Se acumula en niveles y se suma a la trayectoria puntual, condicionada a las regresoras.
  diferencia <- nivel <- numeric(replicas)
  trayectorias <- matrix(NA_real_, nrow = replicas, ncol = HORIZONTE)
  for (h in seq_len(HORIZONTE)) {
    diferencia <- phi * diferencia + innovaciones[, h]
    nivel <- nivel + diferencia
    trayectorias[, h] <- base$pronostico[h] + nivel
  }
  q <- apply(trayectorias, 2, quantile, probs = c(0.025, 0.10, 0.90, 0.975), names = FALSE)
  message(sprintf("Origen %02d/25 | %s | %d residuos", i, origen, length(residuos)))
  bind_rows(lapply(c(80L, 95L), function(nominal) {
    tibble(origen = origen, fecha = base$fecha, horizonte = base$horizonte, nivel = nominal,
           pronostico = base$pronostico, observado = base$observado, phi = phi, n_residuos = length(residuos),
           gauss_inferior = base[[paste0("inferior", nominal)]],
           gauss_superior = base[[paste0("superior", nominal)]],
           boot_inferior = q[if (nominal == 80L) 2 else 1, ],
           boot_superior = q[if (nominal == 80L) 3 else 4, ])
  }))
})

comparacion <- bind_rows(pares) |>
  mutate(gauss_cubre = between(observado, gauss_inferior, gauss_superior),
         boot_cubre = between(observado, boot_inferior, boot_superior),
         gauss_ancho = gauss_superior - gauss_inferior,
         boot_ancho = boot_superior - boot_inferior)
stopifnot(nrow(comparacion) == 300, !anyNA(comparacion),
          !anyDuplicated(comparacion[c("origen", "horizonte", "nivel")]),
          all(comparacion$gauss_ancho > 0), all(comparacion$boot_ancho > 0))
resumen <- comparacion |>
  group_by(nivel, horizonte) |>
  summarise(n = n(), gauss_aciertos = sum(gauss_cubre), boot_aciertos = sum(boot_cubre),
            gauss_cobertura_pct = 100 * mean(gauss_cubre), boot_cobertura_pct = 100 * mean(boot_cubre),
            gauss_ancho_medio_pp = mean(gauss_ancho), boot_ancho_medio_pp = mean(boot_ancho),
            .groups = "drop")
stopifnot(nrow(resumen) == 12, all(resumen$n == 25L))

carpeta <- "datos/procesados/h5/bootstrap_arima_h5"
dir.create(carpeta, recursive = TRUE, showWarnings = FALSE)
readr::write_csv(comparacion, file.path(carpeta, "intervalos_pareados.csv"))
readr::write_csv(resumen, file.path(carpeta, "cobertura_y_ancho.csv"))
writeLines(c(sprintf("Réplicas por origen: %d. Semilla: %d.", replicas, semilla),
             "Remuestreo independiente de residuos centrados, sin el primer residuo de arranque.",
             "Bandas condicionales a los coeficientes ajustados y a las regresoras.",
             capture.output(sessionInfo())), file.path(carpeta, "sesion.txt"))
