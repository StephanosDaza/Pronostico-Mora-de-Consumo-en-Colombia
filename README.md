# Pronóstico de la mora en la cartera de consumo

Trabajo final de Series de Tiempo Univariadas (UNAL Medellín, 2026-II).
Esteban Daza Palomino, Juan David Garro Arboleda y Sara Jurado Giraldo.

## Funciones de pronóstico

`R/pronostico.R` genera pronósticos por origen con el modelo ARIMA con regresoras,
ETS automático, Holt–Winters aditivo y naive estacional. La función usa la información
hasta el origen y permite horizontes de uno a seis meses por el rezago de la tasa.

`R/consulta.R` expone `consultar_mora()` para generar una consulta con fecha de corte
y horizonte parametrizables. La función reutiliza el modelo final y los referentes de
`R/pronostico.R`, valida fechas, datos e intervalos, y devuelve resultados con auditoría.

## Informe parametrizado

`consulta_mora.qmd` genera un informe HTML con actualización de datos, pronóstico e
información de auditoría. Ajusta `fecha_corte` y `horizonte` en los parámetros YAML y
ejecuta `quarto render consulta_mora.qmd --to html` desde la raíz del proyecto. El
render requiere conexión a internet para consultar las API de datos.gov.co.

## Bases de datos

| Base | Fuente | Identificador | Cobertura | Uso |
|---|---|---|---|---|
| Distribución de cartera por producto | Superintendencia Financiera, datos.gov.co | `rvii-eis8` | Mensual, ene-2015 a jul-2026 | Construcción del índice de mora de consumo |
| Tasa de interés bancario corriente | Superintendencia Financiera, datos.gov.co | `pare-7x5i` | Trimestral hasta ago-2017, mensual desde sep-2017 | Covariable (modalidad consumo y ordinario) |
| Calidad de cartera, histórico | Superintendencia Financiera | `icv_historia.xlsx` | Mensual, ene-2011 a dic-2023 | Validación del índice construido |
| Calidad de cartera incluido castigos, histórico | Superintendencia Financiera | `icv_cas_historia.xlsx` | Mensual, ene-2011 a dic-2023 | Efecto de diciembre con y sin castigos |

Las dos primeras se descargan por código desde la API de datos.gov.co. Los dos históricos de
calidad de cartera no tienen API; están en `datos/crudos/` y se descargaron de
<https://www.superfinanciera.gov.co/publicaciones/10082252>.

## Estructura

```
ejecutar-todo.R       restaura dependencias, ejecuta el análisis y renderiza el informe
consulta_mora.qmd     informe parametrizado de pronóstico
renv.lock             versiones de R y de los paquetes del proyecto
R/                    funciones propias
  descarga.R            descarga de datos.gov.co
  construccion.R        índice de mora de consumo y tasa mensual
  validacion.R          lectura de los históricos oficiales y validación
  caracteristicas.R     tendencia, fuerza estacional y relación con la tasa
  descriptivos.R        tabla por año y mes, perfil estacional y gráficas
  autocorrelacion.R     diferencias, ACF y PACF
  parametros.R          fecha de corte, horizonte y número de orígenes
  particion.R           partición en entrenamiento y evaluación
  transformacion.R      lambda de Box-Cox (Guerrero) y variabilidad por año
  integracion.R         diferencias candidatas y pruebas de raíz unitaria
  identificacion.R      tabla de ACF y PACF y búsqueda automática del SARIMA
  estimacion.R          estimación de los SARIMA, coeficientes, criterios y raíces
  diagnostico.R         residuos, normalidad, Ljung-Box y ampliaciones del modelo
  intervencion.R        rampas, ficticias y regresión con errores SARIMA
  tasa.R                regresoras rezagadas y correlación preblanqueada
  pronostico.R          validación mensual y piloto con cuatro modelos
  consulta.R            consulta parametrizada con auditoría
analisis/             scripts que se ejecutan, en orden
  01_construir_serie.R  serie, tasa, validación y características
  02_particion.R        paso 1 de la solución: muestra y fecha de corte
  03_transformacion.R   paso 2 de la solución: transformación
  04_integracion.R      paso 3 de la solución: orden de integración
  05_identificacion.R   paso 4 de la solución: identificación y modelos candidatos
  06_estimacion.R       paso 5 de la solución: estimación y selección
  07_diagnostico.R      diagnóstico de los candidatos
  08_intervencion.R     intervención por pandemia y estacionalidad fija
  09_tasa.R             incorporación de tasa y selección del modelo final
  10_origen_movil.R     pronósticos fuera de muestra y escalador del MASE
  11_bootstrap_arima.R  cobertura y ancho de las bandas gaussianas y bootstrap
  12_diebold_mariano.R  comparación con ETS, naive estacional y naive
  13_sensibilidad.R     sensibilidad a ventanas, a tramos de evaluación y a meses atípicos
  14_pronostico_final.R prueba de las ficticias y pronóstico desde la fecha de corte
analisis_inicial.qmd  análisis exploratorio, construcción y validación del modelo
datos/crudos/         archivos originales que no se descargan por código
datos/procesados/     salidas de los scripts (no se versionan)
figuras/              figuras de los scripts (no se versionan)
```

## Ejecución

Instala R y Quarto CLI. En Windows con R 4.5 instala también Rtools 4.5 (<https://cran.r-project.org/bin/windows/Rtools/>), porque `renv` compila algunos paquetes desde el código fuente. Asegúrate de que
`Rscript` y `quarto` estén disponibles en la terminal. Si Quarto no está en el `PATH`,
configura `QUARTO_PATH` con la ruta completa a su ejecutable. Ejecuta el siguiente comando
desde la raíz del repositorio.

```sh
Rscript ejecutar-todo.R
```

La primera ejecución requiere acceso a CRAN para instalar `renv` y restaurar los paquetes
en la biblioteca del proyecto. El script ejecuta los pasos 01–14 en orden y se detiene si
algún paso falla. Genera los CSV en `datos/procesados/`, incluidas las salidas de la validación para
25 orígenes y seis horizontes, y las figuras en `figuras/`. Por último, Quarto usa esas
salidas para regenerar `analisis_inicial.html`, que puede abrirse en cualquier navegador.

El script 01 descarga los datos de la API (`usar_api <- TRUE`). Si la API no responde, se
pueden exportar los CSV desde el portal de datos.gov.co, guardarlos en `datos/crudos/` con los
nombres indicados en el script y cambiar a `usar_api <- FALSE`.

## Parámetros

Los únicos valores que se fijan a mano están en `R/parametros.R`: la fecha de corte (`FECHA_CORTE`),
el horizonte de pronóstico (`HORIZONTE`) y el número de orígenes de la validación (`N_ORIGENES`).
El último mes de entrenamiento se calcula a partir de ellos: fecha de corte menos
`N_ORIGENES + HORIZONTE` meses. Con los valores actuales (julio de 2026, 6 y 25), el
entrenamiento va hasta diciembre de 2023.

## Salidas

- `serie_mora.csv`: fecha, número de entidades, saldo, saldo vigente, saldo vencido e índice de mora (%).
- `tibc_mensual.csv`: tasa de interés bancario corriente de consumo, mes a mes.
- `validacion_icv.csv`: índice construido frente al indicador oficial, con y sin castigos (2015-2023).
- `caracteristicas_serie.csv`: resumen de la serie (rango, volatilidad, fuerza estacional, efecto de diciembre, caída por los alivios y rezago de la tasa).
- `serie_partida.csv`: fecha, índice de mora y muestra (entrenamiento o evaluación).
- `particion.csv`: fechas y meses de entrenamiento y evaluación, con el primer y último origen.
- `transformacion_lambda.csv`: lambda de Guerrero con el entrenamiento y con los datos anteriores a los alivios.
- `transformacion_anual.csv` y `transformacion_correlacion.csv`: media y desviación de cada año y su correlación.
- `integracion_resumen.csv`: varianza y ACF en los rezagos 1 y 12 de cada diferenciación candidata.
- `integracion_pruebas.csv`: KPSS y ADF sobre cada diferenciación.
- `integracion_sugeridas.csv`: diferencias regulares y estacionales que sugieren ndiffs y nsdiffs.
- `identificacion_acf_entrenamiento.csv` y `identificacion_acf_pre_alivios.csv`: ACF y PACF de la serie con diferencia regular.
- `identificacion_automatica.csv`: modelo que propone la búsqueda automática.
- `identificacion_candidatos.csv` e `identificacion_descartados.csv`: modelos candidatos para la estimación y modelos descartados, con su justificación.
- `estimacion_coeficientes.csv`: coeficientes de cada candidato con error estándar, z y valor p.
- `estimacion_comparacion.csv`: AIC, AICc, BIC, varianza, significancia y raíces de cada candidato.
- `estimacion_seleccion.csv`: modelos elegidos por menor AICc y por menor BIC entre los estacionarios e invertibles.

Las figuras de la construcción del modelo quedan en `figuras/modelo/`: partición, media y
variabilidad por año, serie original y transformada, diferenciaciones candidatas y ACF y PACF de la
serie con diferencia regular.

## Aplicación interactiva Shiny

La aplicación permite consultar pronósticos de la mora de consumo
con la especificación estadística seleccionada con el entrenamiento
y validada con 25 orígenes móviles.

### Ejecución

Desde la raíz del repositorio, restaurar las dependencias:

```sh
Rscript -e 'renv::restore(prompt = FALSE)'
```

Iniciar la aplicación:

```sh
Rscript -e 'shiny::runApp("app", host = "127.0.0.1", port = 8002)'
```

Abrir http://127.0.0.1:8002 en el navegador.

En GitHub Codespaces se puede utilizar:

```sh
Rscript -e 'shiny::runApp("app", host = "0.0.0.0", port = 8002, launch.browser = FALSE)'
```

Abrir el puerto 8002 desde la pestaña PORTS de Codespaces.

### Funcionalidades

- Selección de fecha de corte desde diciembre de 2023.
- Horizonte de pronóstico entre uno y seis meses.
- Consulta con datos procesados o actualización desde las API oficiales.
- Reestimación del modelo ARIMA con regresoras.
- Pronósticos puntuales e intervalos gaussianos al 80 % y 95 %.
- Gráficas, tablas e interpretación automática.
- Controles de convergencia y disponibilidad de información.
- Validación de parámetros incorrectos.

Si los archivos procesados no existen, seleccionar la actualización
desde las API oficiales.

### Casos de prueba verificados

| Fecha de corte | Horizonte | Mora observada | Pronóstico final |
|---|---:|---:|---:|
| 2026-07-31 | 6 meses | 4,89 % | 5,32 % |
| 2026-06-30 | 3 meses | 4,98 % | 4,86 % |
| 2026-07-31 | 1 mes | 4,89 % | 4,83 % |

También se comprobó el rechazo de fechas que no corresponden
al último día del mes y la actualización desde las API oficiales.

Los resultados pueden variar si las fuentes oficiales revisan
posteriormente sus datos.

### Dependencias

Shiny 1.11.1 y sus dependencias se encuentran registrados en
renv.lock. Se conservaron las versiones de los paquetes originales.

El paquete uroot se conserva porque se utiliza indirectamente
en la prueba de Canova-Hansen mediante forecast::nsdiffs().
Por esta razón, renv::status() puede indicar que no detecta
su utilización directa.

La aplicación no modifica los procedimientos ni los resultados
de la validación histórica.
