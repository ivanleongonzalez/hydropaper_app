# Paquetes
library(shiny)
library(hydropaper)
library(EBImage)
library(tidyverse)
library(DT)
library(bslib)
library(purrr)

ui <- page_sidebar(
  theme = bs_theme(
    bootswatch = "lux"
  ),
  title = "Hydropaper Beta",
  sidebar = sidebar(
    "Caracteristicas papel",
    numericInput("largo", label = "Largo papel (mm)", value = 75, min = 1),
    numericInput("ancho", label = "Ancho papel (mm)", value = 25, min = 1),
    numericInput("dist", label = "Distancia boquilla - superficie (m)", value = 0.5, min = 0.00000000000001),
    "Cargar foto",
    fileInput("img",
      NULL,
      buttonLabel = "Cargar imagen",
      multiple = F
    )
  ),
  layout_column_wrap(
    width = 1 / 2,
    height = 300,
    card(
      card_header(
        "Estimaciones"
      ),
      dataTableOutput("pa_tb")
    ),
    layout_column_wrap(
      width = 1,
      heights_equal = "row",
      card(
        card_header(
          "Foto recortada"
        ),
        plotOutput("bb_plot")
      ),
      card(
        card_header(
          "Foto reconocimiento de gotas"
        ),
        plotOutput("pa_plot")
      ),
    )
    # col_widths = c(8,4,8)
  )
)

server <- function(input, output, session) {
  myPlot <- reactiveVal()

  imagen <- reactive({
    req(input$img)
    hydropaper::detectPaper(input$img$datapath)
  })

  output$bb_plot <- renderPlot({
    plot(imagen())
  })

  output$pa_plot <- renderPlot({
    analyzePaper(imagen(),
      paper_dim = c(input$largo, input$ancho), # length and width (in mm) of the water-sensitive paper
      distance = input$dist, # A numeric value indicating the distance from the nozzle(s) to the target, in order to estimate the spray drift (%) using the 'German model' for field crops in m.
      display.it = T
    )
  })

  data <- reactive({
    req(imagen())
    analyzePaper(imagen(),
      paper_dim = c(input$largo, input$ancho), # length and width (in mm) of the water-sensitive paper
      distance = input$dist, # A numeric value indicating the distance from the nozzle(s) to the target, in order to estimate the spray drift (%) using the 'German model' for field crops in m.
      display.it = F
    )
  })

  output$pa_tb <- renderDataTable({
    purrr::map_df(
      data()[1:18],
      ~.x
    )[1, ] |>
      t() |>
      as.data.frame() |>
      tibble::rownames_to_column() |>
      dplyr::as_tibble() |>
      dplyr::mutate(
        V1 = round(V1, 2),
        nombre = case_when(
          rowname == "ndrops" ~ "# gotas",
          rowname == "coverage" ~ "Cobertura (%)",
          rowname == "density" ~ "Densidad (# gotas / cm2)",
          rowname == "vol" ~ "Volumen microlitros",
          rowname == "vol_ha" ~ "l / ha",
          rowname == "md" ~ "Diametro promedio (micronlitros)",
          rowname == "nmd" ~ "NMD (microlitros)",
          rowname == "vmd" ~ "VND (microlitros)",
          rowname == "d1" ~ "D1 (microlitros)",
          rowname == "d9" ~ "D.9 (microlitros)",
          rowname == "RA" ~ "Amplitud relativa",
          rowname == "maxdrop" ~ "Máxima gota (microlitros)",
          rowname == "mindrop" ~ "Mínima gota (microlitros)",
          rowname == "size_class" ~ "Diametro clase (%)",
          rowname == "CVa" ~ "CV area (%)",
          rowname == "CVd" ~ "CV diametro (%)",
          rowname == "drift" ~ "Drift (%)",
          rowname == "r" ~ "Bueno para rociar",
        )
      ) |>
      dplyr::select(nombre, V1) |>
      DT::datatable(
        colnames = c("Variable", "Valor"),
        rownames = F,
        options = list(
          autoWidth = T,
          dom = "t",
          pageLength = 20
        )
      ) |>
      DT::formatStyle("nombre", `text-align` = "right") |>
      DT::formatStyle("V1", `text-align` = "left")
  })
}

shinyApp(ui, server)