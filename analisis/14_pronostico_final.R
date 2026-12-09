# Paso final de la solución: pronóstico desde la fecha de corte y prueba de las ficticias.
# Correr después de 13_sensibilidad.R. La especificación es la del paso 09; aquí no se elige nada.
#
# 1. Prueba de Wald conjunta de las once ficticias mensuales en el modelo final estimado con el
#    entrenamiento. Justifica el cambio del AR estacional (estocástico) por efectos fijos por mes.
# 2. Pronóstico a 1-6 meses desde el último mes observado, con bandas gaussianas al 80 y 95 %
#    y bandas por bootstrap de residuos (5.000 trayectorias, misma semilla del paso 11).
# 3. Supuestos de la banda gaussiana sobre los residuos del ajuste con toda la muestra.

library(dplyr)
library(ggplot2)
for (f in list.files("R", pattern = "\\.R$", full.names = TRUE)) source(f, encoding = "UTF-8")

leer <- function(nombre) readr::read_csv(file.path("datos/procesados", nombre), show_col_types = FALSE)
serie <- validar_meses_pronostico(leer("serie_partida.csv"), "mora_pct", "Serie de mora")
tasa <- leer("tibc_mensual.csv")

# 1. Wald de las ficticias, con el entrenamiento
train <- filter(serie, muestra == "entrenamiento")
x_train <- regresoras_modelo_final(train$fecha, filter(tasa, fecha <= max(train$fecha)))
fit_train <- estimar_con_regresoras(train$mora_pct, x_train, 1, 0, 0, 0)
b <- stats::coef(fit_train)
idx <- grep("^mes_", names(b))
w <- as.numeric(t(b[idx]) %*% solve(fit_train$var.coef[idx, idx]) %*% b[idx])
gl1 <- length(idx)
gl2 <- nrow(train) - 1L - length(b)
wald <- tibble(prueba = "Wald conjunta de las ficticias mensuales (H0: los 11 coeficientes son 0)",
               muestra = "Entrenamiento", n = nrow(train), gl = gl1,
               chi2 = w, valor_p_chi2 = stats::pchisq(w, gl1, lower.tail = FALSE),
               f = w / gl1, gl_denominador = gl2,
               valor_p_f = stats::pf(w / gl1, gl1, gl2, lower.tail = FALSE))
stopifnot(gl1 == 11L, is.finite(w))
print(wald, width = Inf)

# 2. Pronóstico desde la fecha de corte
origen <- max(serie$fecha)
piloto <- pronostico_piloto(serie, tasa, origen, HORIZONTE)
fit <- piloto$ajustes[["Modelo final"]]
stopifnot(isTRUE(fit$code == 0L), all(piloto$regresoras_futuras$tasa_hasta <= origen))
gauss <- filter(piloto$pronosticos, modelo == "Modelo final")

replicas <- 5000L
semilla <- 202604L
set.seed(semilla)
tray <- trayectorias_bootstrap(fit, filter(serie, fecha <= origen)$fecha, gauss$pronostico, replicas)
q <- apply(tray, 2, quantile, probs = c(0.025, 0.10, 0.90, 0.975), names = FALSE)

final <- gauss |>
  select(origen, fecha, horizonte, pronostico, inferior80, superior80, inferior95, superior95) |>
  mutate(boot_inferior95 = q[1, ], boot_inferior80 = q[2, ],
         boot_superior80 = q[3, ], boot_superior95 = q[4, ],
         ancho80_gauss = superior80 - inferior80, ancho80_boot = boot_superior80 - boot_inferior80,
         ancho95_gauss = superior95 - inferior95, ancho95_boot = boot_superior95 - boot_inferior95,
         tasa_desde = piloto$regresoras_futuras$tasa_desde,
         tasa_hasta = piloto$regresoras_futuras$tasa_hasta)
stopifnot(nrow(final) == HORIZONTE, all(final$boot_inferior95 < final$boot_superior95))
referentes <- filter(piloto$pronosticos, modelo != "Modelo final") |>
  select(modelo, fecha, horizonte, pronostico)
print(final, width = Inf)

# 3. Supuestos de la banda gaussiana con los residuos del ajuste completo
res <- residuos_modelo(fit, filter(serie, fecha <= origen)$fecha)
en_alivios <- res$fecha >= as.Date("2020-03-01") & res$fecha <= as.Date("2021-06-30")
supuestos <- bind_rows(
  mutate(ljung_box(res$residuo, 1), prueba = "Ljung-Box", .before = 1),
  mutate(normalidad(res$residuo, "Toda la muestra"), prueba = "Normalidad", .before = 1),
  mutate(normalidad(res$residuo[!en_alivios], "Sin los meses de alivios"), prueba = "Normalidad", .before = 1)
)
print(supuestos, width = Inf)
coef_final <- tibble(termino = names(stats::coef(fit)), estimacion = unname(stats::coef(fit)),
                     error_estandar = unname(sqrt(diag(fit$var.coef))))

# Figura: últimos tres años, pronóstico y las dos bandas al 95 %
historia <- filter(serie, fecha > sumar_meses(origen, -36))
g <- ggplot() +
  geom_ribbon(data = final, aes(fecha, ymin = inferior95, ymax = superior95, fill = "Gaussiana 95 %"), alpha = 0.25) +
  geom_ribbon(data = final, aes(fecha, ymin = inferior80, ymax = superior80, fill = "Gaussiana 80 %"), alpha = 0.35) +
  geom_line(data = final, aes(fecha, boot_inferior95, linetype = "Bootstrap 95 %"), colour = "grey25") +
  geom_line(data = final, aes(fecha, boot_superior95, linetype = "Bootstrap 95 %"), colour = "grey25") +
  geom_line(data = historia, aes(fecha, mora_pct), colour = "#234E70", linewidth = 0.7) +
  geom_line(data = final, aes(fecha, pronostico), colour = "#D97732", linewidth = 0.8) +
  geom_point(data = final, aes(fecha, pronostico), colour = "#D97732", size = 1.6) +
  scale_fill_manual(values = c("Gaussiana 95 %" = "#3977A8", "Gaussiana 80 %" = "#3977A8")) +
  scale_linetype_manual(values = c("Bootstrap 95 %" = "dashed")) +
  labs(x = NULL, y = "Índice de mora (%)", fill = NULL, linetype = NULL) +
  theme_minimal(base_size = 10) + theme(legend.position = "bottom")
dir.create("figuras/modelo", showWarnings = FALSE, recursive = TRUE)
ggsave("figuras/modelo/pronostico_final.png", g, width = 9, height = 4.5, dpi = 160, bg = "white")

carpeta <- "datos/procesados/pronostico_final"
dir.create(carpeta, recursive = TRUE, showWarnings = FALSE)
readr::write_csv(wald, file.path(carpeta, "wald_ficticias.csv"))
readr::write_csv(final, file.path(carpeta, "pronostico.csv"))
readr::write_csv(referentes, file.path(carpeta, "referentes.csv"))
readr::write_csv(supuestos, file.path(carpeta, "supuestos_residuos.csv"))
readr::write_csv(coef_final, file.path(carpeta, "coeficientes_muestra_completa.csv"))
writeLines(c(sprintf("Origen: %s. Horizonte: %d. Réplicas: %d. Semilla: %d.", origen, HORIZONTE, replicas, semilla),
             capture.output(sessionInfo())), file.path(carpeta, "sesion.txt"))
