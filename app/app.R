library(shiny)

# Localizar la raiz del proyecto
raiz <- if (file.exists("R/consulta.R")) {
  normalizePath(".")
} else if (file.exists("../R/consulta.R")) {
  normalizePath("..")
} else {
  stop("No se encontro la raiz del proyecto.")
}

# Cargar las funciones originales
for (f in list.files(file.path(raiz, "R"),
                     pattern = "\\.R$",
                     full.names = TRUE)) {
  source(f, encoding = "UTF-8", local = TRUE)
}

formato <- function(x) {
  formatC(x, digits = 2, format = "f",
          decimal.mark = ",")
}

# ==================================================
# INTERFAZ
# ==================================================

ui <- fluidPage(

  tags$head(
    tags$style(HTML("
      body {
        background: #f4f6f9;
        color: #263746;
      }
      .encabezado {
        background: #173b57;
        color: white;
        padding: 25px;
        margin-bottom: 22px;
        border-radius: 10px;
      }
      .panel-resultados {
        background: white;
        padding: 22px;
        margin-bottom: 18px;
        border-radius: 10px;
        border: 1px solid #e1e6eb;
      }
      .indicador {
        background: #edf3f8;
        border-radius: 8px;
        padding: 18px;
        margin-bottom: 12px;
      }
      .valor {
        color: #173b57;
        font-size: 28px;
        font-weight: bold;
      }
      .btn-primary {
        background-color: #234e70;
        border-color: #234e70;
      }
      .nota {
        color: #627283;
        font-size: 13px;
      }
      table {
        width: 100%;
      }
    "))
  ),

  div(
    class = "encabezado",
    h2("Monitor de mora de consumo en Colombia"),
    p("Series de Tiempo Univariadas | 2026-II"),
    p("Esteban Daza Palomino · Juan David Garro Arboleda · Sara Jurado Giraldo")
  ),

  sidebarLayout(

    sidebarPanel(
      width = 3,

      h4("Configuración"),

      dateInput(
        "fecha",
        "Fecha de corte",
        value = as.Date("2026-07-31"),
        min = as.Date("2023-12-31"),
        max = Sys.Date(),
        format = "dd/mm/yyyy",
        language = "es"
      ),

      p(
        class = "nota",
        "Seleccione el último día del mes observado."
      ),

      sliderInput(
        "horizonte",
        "Horizonte de pronóstico (meses)",
        min = 1,
        max = 6,
        value = 6,
        step = 1
      ),

      radioButtons(
        "fuente",
        "Fuente de datos",
        choices = c(
          "Datos procesados del proyecto" = "local",
          "Actualizar desde las API oficiales" = "api"
        ),
        selected = "local"
      ),

      actionButton(
        "generar",
        "Generar pronóstico",
        class = "btn-primary",
        width = "100%"
      ),

      hr(),

      h4("Estado de la consulta"),
      textOutput("estado"),

      hr(),

      h4("Modelo utilizado"),
      p("Regresión con errores ARIMA(1,1,0)."),
      p(
        class = "nota",
        "Incluye intervenciones, efectos mensuales
         y tasa de interés rezagada."
      ),

      p(
        class = "nota",
        "Superintendencia Financiera de Colombia."
      )
    ),

    mainPanel(
      width = 9,

      fluidRow(
        column(
          4,
          div(
            class = "indicador",
            "Última mora observada",
            div(class = "valor",
                textOutput("mora_actual"))
          )
        ),

        column(
          4,
          div(
            class = "indicador",
            "Pronóstico final",
            div(class = "valor",
                textOutput("mora_futura"))
          )
        ),

        column(
          4,
          div(
            class = "indicador",
            "Variación proyectada",
            div(class = "valor",
                textOutput("variacion"))
          )
        )
      ),

      div(
        class = "panel-resultados",

        tabsetPanel(

          tabPanel(
            "Pronóstico",

            h4("Trayectoria del índice de mora"),
            plotOutput("grafico", height = "430px"),

            hr(),

            h4("Interpretación"),
            textOutput("interpretacion"),

            p(
              class = "nota",
              "Los pronósticos son estimaciones
               condicionales, no garantías sobre
               el comportamiento futuro."
            )
          ),

          tabPanel(
            "Resultados mensuales",
            h4("Pronósticos e intervalos de predicción"),
            tableOutput("tabla")
          ),

          tabPanel(
            "Serie histórica",
            h4("Evolución del índice de mora"),
            plotOutput("historico", height = "430px")
          ),

          tabPanel(
            "Auditoría",
            h4("Trazabilidad de la consulta"),
            tableOutput("auditoria"),

            hr(),

            h4("Disponibilidad de las tasas"),
            tableOutput("tasas"),

            p(
              class = "nota",
              "Se supone disponible la tasa del mes
               correspondiente al origen."
            )
          ),

          tabPanel(
            "Metodología",

            h4("Especificación estadística"),

            p("Regresión con errores ARIMA(1,1,0),
               dos rampas de intervención, variables
               indicadoras mensuales y promedio de
               tasas rezagadas seis, siete y ocho meses."),

            h4("Validación"),

            p("La especificación corresponde al modelo
               seleccionado con el entrenamiento y validado
               mediante 25 orígenes móviles comunes."),

            h4("Alcance y limitaciones"),

            p("Los parámetros del modelo se reestiman
               para la fecha seleccionada. No se realiza
               una nueva selección de la especificación."),

            p("Los intervalos de esta aplicación son
               gaussianos al 80 % y 95 %."),

            p("Las consultas históricas pueden utilizar
               datos revisados posteriormente. Deben
               considerarse los rezagos de publicación."),

            p("La aplicación no sustituye la validación
               estadística fuera de muestra."),

            h4("Fuentes"),

            tags$a(
              href = "https://www.datos.gov.co/d/rvii-eis8",
              target = "_blank",
              "Distribución de cartera por producto"
            ),

            br(),

            tags$a(
              href = "https://www.datos.gov.co/d/pare-7x5i",
              target = "_blank",
              "Tasa de interés bancario corriente"
            )
          )
        )
      )
    )
  )
)

# ==================================================
# SERVIDOR
# ==================================================

server <- function(input, output, session) {

  consulta <- eventReactive(input$generar, {

    tryCatch({

      fecha <- as.Date(input$fecha)

      if (length(fecha) != 1L || is.na(fecha)) {
        stop("Seleccione una fecha válida.")
      }

      if (fecha !=
          lubridate::ceiling_date(fecha, "month") - 1) {
        stop("Seleccione el último día del mes.")
      }

      if (fecha < as.Date("2023-12-31") ||
          fecha > Sys.Date()) {
        stop("La fecha está fuera del rango permitido.")
      }

      withProgress(
        message = "Generando consulta",
        value = 0,

        {

          incProgress(0.2, detail = "Cargando datos")

          if (input$fuente == "api") {

            cartera <- descargar_cartera_consumo(fecha)
            tibc <- descargar_tibc()

            serie <- construir_serie_mora(cartera)
            tasa <- tibc_mensual(tibc)

            fuente_utilizada <- "API oficiales"

          } else {

            ruta_serie <- file.path(
              raiz, "datos", "procesados", "serie_mora.csv"
            )

            ruta_tasa <- file.path(
              raiz, "datos", "procesados", "tibc_mensual.csv"
            )

            if (!all(file.exists(ruta_serie, ruta_tasa))) {
              stop(
                "No existen los datos procesados. ",
                "Seleccione la actualización desde las API."
              )
            }

            serie <- readr::read_csv(
              ruta_serie,
              show_col_types = FALSE
            )

            tasa <- readr::read_csv(
              ruta_tasa,
              show_col_types = FALSE
            )

            fuente_utilizada <- "Datos procesados"
          }

          incProgress(0.4, detail = "Reestimando modelo")

          resultado <- consultar_mora(
            serie = serie,
            tasa = tasa,
            fecha_corte = fecha,
            horizonte = input$horizonte
          )

          incProgress(0.4, detail = "Validando resultados")

          list(
            ok = TRUE,
            datos = resultado,
            fuente = fuente_utilizada
          )
        }
      )

    }, error = function(e) {

      list(
        ok = FALSE,
        error = conditionMessage(e)
      )

    })

  }, ignoreNULL = TRUE)

  resultado <- reactive({

    respuesta <- consulta()

    req(isTRUE(respuesta$ok))

    respuesta$datos
  })

  output$estado <- renderText({

    if (input$generar == 0) {
      return("Configure los parámetros y genere una consulta.")
    }

    respuesta <- consulta()

    if (!isTRUE(respuesta$ok)) {
      return(paste("Error:", respuesta$error))
    }

    paste0(
      "Consulta exitosa. Corte: ",
      respuesta$datos$fecha_corte,
      " | Horizonte: ",
      respuesta$datos$horizonte,
      " meses | Fuente: ",
      respuesta$fuente
    )
  })

  # Indicadores

  output$mora_actual <- renderText({
    paste0(
      formato(tail(resultado()$historia$mora_pct, 1)),
      " %"
    )
  })

  output$mora_futura <- renderText({
    paste0(
      formato(tail(resultado()$pronostico$pronostico, 1)),
      " %"
    )
  })

  output$variacion <- renderText({

    r <- resultado()

    diferencia <- tail(r$pronostico$pronostico, 1) -
                  tail(r$historia$mora_pct, 1)

    paste0(
      if (diferencia > 0) "+" else "",
      formato(diferencia), " pp"
    )
  })

  # Grafica principal

  output$grafico <- renderPlot({

    r <- resultado()
    p <- r$pronostico
    historia <- tail(r$historia, 36)

    trayectoria <- dplyr::bind_rows(

      data.frame(
        fecha = tail(historia$fecha, 1),
        pronostico = tail(historia$mora_pct, 1)
      ),

      dplyr::select(p, fecha, pronostico)
    )

    g <- ggplot2::ggplot()

    if (nrow(p) > 1L) {

      g <- g +

        ggplot2::geom_ribbon(
          data = p,
          ggplot2::aes(
            x = fecha,
            ymin = inferior95,
            ymax = superior95
          ),
          fill = "#A7C7E7",
          alpha = 0.4
        ) +

        ggplot2::geom_ribbon(
          data = p,
          ggplot2::aes(
            x = fecha,
            ymin = inferior80,
            ymax = superior80
          ),
          fill = "#729FCF",
          alpha = 0.45
        )
    }

    g +

      ggplot2::geom_line(
        data = historia,
        ggplot2::aes(fecha, mora_pct),
        colour = "#333333",
        linewidth = 0.8
      ) +

      ggplot2::geom_line(
        data = trayectoria,
        ggplot2::aes(fecha, pronostico),
        colour = "#174A7E",
        linewidth = 1,
        linetype = "dashed"
      ) +

      ggplot2::geom_linerange(
        data = p,
        ggplot2::aes(
          fecha,
          ymin = inferior95,
          ymax = superior95
        ),
        colour = "#A7C7E7"
      ) +

      ggplot2::geom_linerange(
        data = p,
        ggplot2::aes(
          fecha,
          ymin = inferior80,
          ymax = superior80
        ),
        colour = "#729FCF",
        linewidth = 1
      ) +

      ggplot2::geom_point(
        data = p,
        ggplot2::aes(fecha, pronostico),
        colour = "#174A7E",
        size = 2.5
      ) +

      ggplot2::geom_vline(
        xintercept = r$origen,
        linetype = "dotted"
      ) +

      ggplot2::labs(
        x = NULL,
        y = "Índice de mora (%)",
        subtitle = "Intervalos gaussianos al 80 % y 95 %"
      ) +

      ggplot2::theme_minimal(base_size = 12)
  })

  # Interpretacion automatica

  output$interpretacion <- renderText({

    r <- resultado()
    p <- r$pronostico

    observado <- tail(r$historia$mora_pct, 1)
    final <- tail(p$pronostico, 1)
    diferencia <- final - observado

    direccion <- if (diferencia > 0.005) {
      "un aumento"
    } else if (diferencia < -0.005) {
      "una disminución"
    } else {
      "una variación prácticamente nula"
    }

    paste0(
      "Para ", format(tail(p$fecha, 1), "%Y-%m"),
      ", el modelo proyecta una mora de ",
      formato(final), " %. Esto representa ",
      direccion, " de ",
      formato(abs(diferencia)),
      " puntos porcentuales respecto al último ",
      "dato observado. El intervalo de predicción ",
      "al 95 % se encuentra entre ",
      formato(tail(p$inferior95, 1)), " % y ",
      formato(tail(p$superior95, 1)), " %."
    )
  })

  # Tabla de pronosticos

  output$tabla <- renderTable({

    p <- resultado()$pronostico

    data.frame(
      "Mes" = format(p$fecha, "%Y-%m"),
      "Pronóstico (%)" = formato(p$pronostico),
      "LI 80 %" = formato(p$inferior80),
      "LS 80 %" = formato(p$superior80),
      "LI 95 %" = formato(p$inferior95),
      "LS 95 %" = formato(p$superior95),
      check.names = FALSE
    )

  }, striped = TRUE, bordered = TRUE, spacing = "m")

  # Serie historica

  output$historico <- renderPlot({

    ggplot2::ggplot(
      resultado()$historia,
      ggplot2::aes(fecha, mora_pct)
    ) +

      ggplot2::geom_line(
        colour = "#234E70",
        linewidth = 0.8
      ) +

      ggplot2::labs(
        x = NULL,
        y = "Índice de mora (%)"
      ) +

      ggplot2::theme_minimal(base_size = 12)
  })

  # Auditoria

  output$auditoria <- renderTable({

    r <- resultado()
    a <- r$auditoria

    data.frame(
      Control = c(
        "Fecha de corte",
        "Horizonte",
        "Inicio del entrenamiento",
        "Fin del entrenamiento",
        "Observaciones",
        "Última tasa en regresoras futuras",
        "Código de convergencia",
        "Tasas posteriores al origen",
        "Tipo de intervalos"
      ),

      Resultado = c(
        as.character(r$fecha_corte),
        paste(r$horizonte, "meses"),
        as.character(a$inicio_entrenamiento),
        as.character(a$fin_entrenamiento),
        a$meses_entrenamiento,
        as.character(a$ultima_tasa_usada),
        a$convergencia,
        ifelse(
          all(r$regresoras_futuras$tasa_hasta <= r$origen),
          "No", "Sí"
        ),
        a$tipo_intervalos
      )
    )

  }, striped = TRUE, bordered = TRUE)

  output$tasas <- renderTable({

    d <- resultado()$regresoras_futuras

    data.frame(
      "Mes pronosticado" = format(d$fecha, "%Y-%m"),
      "Tasa desde" = format(d$tasa_desde, "%Y-%m"),
      "Tasa hasta" = format(d$tasa_hasta, "%Y-%m"),
      check.names = FALSE
    )

  }, striped = TRUE, bordered = TRUE)

}

shinyApp(ui = ui, server = server)