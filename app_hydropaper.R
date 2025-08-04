# Paquetes
library(shiny)
library(hydropaper)
library(EBImage) # Mantener si hydropaper depende de él o se usa indirectamente
library(tidyverse) # Incluye dplyr, purrr, tibble
library(DT)
library(bslib)


ui <- page_navbar(
  theme = bs_theme(
    bootswatch = "bootstrap",
    # # fg = "#005da4",
    # primary = "#e6e6e6",
    # success = "#8dc63f",
    # info = "#80a9ba",
    # warning = "#fdb912",
    # font_scale = NULL,
    # # preset = "sandstone",
    # bg = "#FFFFFF",
    "navbar-bg" = "#005da4"
  ),
  title = "Hydropaper Beta",
  nav_panel(
    title = "App",
    layout_sidebar(
      sidebar = sidebar(
        "Características del papel",
        numericInput("largo", label = "Largo papel (mm)", value = 75, min = 1),
        numericInput("ancho", label = "Ancho papel (mm)", value = 25, min = 1),
        numericInput("dist", label = "Distancia boquilla - superficie (m)", value = 0.5, min = 0.001), # Valor min más práctico
        p(
          "Cargar foto",
          tooltip(
            fontawesome::fa("info-circle", a11y = "sem", title = ""),
            "Revisa la sección info para ver a forma correcta de tomar la foto"
          )
        ),
        fileInput("img",
          NULL,
          buttonLabel = "Cargar imagen",
          multiple = FALSE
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
          )
        )
      )
    ),
  ),
  nav_panel(
    title = "info",
    h2("Ejemplo"),
    p("Forma optima de tomar la foto, lo más centrada posible y que se asemeje a un cuadrado."),
    img(src = "img/wrong_right.jpg", height = "500px", width = "450px"),
    p("Esta app fue creada por el profesor Iván León, de la Escuela de Agronomía y adscrito al Centro de Investigación en Protección de Cultivos (CIPROC). No tiene fines de lucro y es para uso en cursos de docencia y extensión."),
    p("Usa el paquete `hydropaper` para procesar las fotos. Las imágenes analizadas por los usuarios serán almacenadas y se usarán únicamente con fines académicos. (Estudios de caso y se usaran para optimizar el algoritmo que delimita las gotas.)"),
    p("Ni él autor, ni la Escuela de Agronomía, ni el CIPROC ni la Universidad de Costa Rica se hacen responsables de la precisión de las estimaciones dadas por esta aplicación."),
    h4("Referencias:"),
    p("da Silva AR, dos Santos WV (2022). _hydropaper: Water-Sensitive Paper Analysis_. R package version 0.3, commit
  de2169f275729db974ac109d477cf147e1cb58f5, <https://github.com/arsilva87/hydropaper>"),
    HTML('<table style="width: 100%; border-collapse: collapse;">
         <tr>
           <th style="vertical-align: middle; text-align: center; padding-right: 0px;">
             <img src="img/firma-horizontal-dos-lineas-cmky.png" alt="Universidad de Costa Rica" style="height: 100px; width: auto;">
           </th>
           <th style="vertical-align: middle; text-align: center; padding-right: 0px;">
             <img src="img/EA_01.png" alt="Escuela Agronomía" style="height: 100px; width: auto;">
           </th>
           <th style="vertical-align: middle; text-align: center; padding-left: 0px;">
             <img src="img/ciproc_01.png" alt="Centro Investigación en Protección de Cultivos" style="height: 100px; width: auto;">
           </th>
         </tr>
       </table>')
  )
)
server <- function(input, output, session) {
  # Define la carpeta donde se guardarán las imágenes subidas por el usuario
  output_dir <- "www/upload_images"
  if (!dir.exists(output_dir)) {
    dir.create(output_dir, recursive = TRUE)
  }

  # Define la ruta a tu imagen de muestra
  # Asegúrate de que esta imagen esté en la carpeta 'www' de tu aplicación
  sample_image_path <- "www/sample_paper.jpg" # ¡Ajusta el nombre de tu archivo!

  imagen_detectada <- reactive({
    # Usa req(input$img) para requerir que una imagen sea cargada si no hay una de muestra,
    # o puedes usar if-else para manejar la imagen de muestra
    #
    # Opcion 1: Si quieres que la imagen de muestra solo se muestre
    # SI NO SE HA SUBIDO NINGUNA otra imagen.
    if (is.null(input$img)) {
      file_to_process <- sample_image_path
      # No guardar la imagen de muestra si solo se usa como precarga
      is_sample_image <- TRUE
    } else {
      file_to_process <- input$img$datapath
      is_sample_image <- FALSE

      # Si se sube un archivo nuevo, guárdalo
      file_name <- input$img$name
      timestamp <- format(Sys.time(), "%Y%m%d_%H%M%S")
      unique_file_name <- paste0(timestamp, "_", file_name)
      destination_path <- file.path(output_dir, unique_file_name)

      tryCatch(
        {
          if (file.copy(file_to_process, destination_path)) {
            message("Archivo subido por el usuario guardado con éxito en: ", destination_path)
          } else {
            warning("Error al guardar el archivo subido: ", file_name)
          }
        },
        error = function(e) {
          warning("No se pudo guardar el archivo subido: ", e$message)
        }
      )
    }

    # Asegúrate de que hay un archivo válido para procesar
    req(file.exists(file_to_process))

    withProgress(message = "Procesando imagen...", value = 0.5, {
      hydropaper::detectPaper(file_to_process)
    })
  })

  analisis_papel <- reactive({
    req(imagen_detectada())
    withProgress(message = "Realizando análisis...", value = 0.5, {
      analyzePaper(
        imagen_detectada(),
        paper_dim = c(input$largo, input$ancho),
        distance = input$dist,
        display.it = FALSE
      )
    })
  })

  output$bb_plot <- renderPlot(
    {
      req(imagen_detectada())
      plot(imagen_detectada())
    },
    res = 96
  )

  output$pa_plot <- renderPlot(
    {
      req(analisis_papel())
      analyzePaper(
        imagen_detectada(),
        paper_dim = c(input$largo, input$ancho),
        distance = input$dist,
        display.it = TRUE
      )
    },
    res = 96
  )

  output$pa_tb <- renderDataTable({
    req(analisis_papel())
    datos_tabla <- analisis_papel()
    purrr::map_df(
      datos_tabla[1:18],
      ~.x
    )[1, ] %>%
      t() %>%
      as.data.frame() %>%
      tibble::rownames_to_column(var = "rowname") %>%
      dplyr::as_tibble() %>%
      dplyr::mutate(
        V1 = round(as.numeric(V1), 2),
        nombre = case_when(
          rowname == "ndrops" ~ "# gotas",
          rowname == "coverage" ~ "Cobertura (%)",
          rowname == "density" ~ "Densidad (# gotas / cm2)",
          rowname == "vol" ~ "Volumen microlitros",
          rowname == "vol_ha" ~ "l / ha",
          rowname == "md" ~ "Diámetro promedio (micrómetros)",
          rowname == "nmd" ~ "NMD (micrómetros)",
          rowname == "vmd" ~ "VMD (micrómetros)",
          rowname == "d1" ~ "D1 (micrómetros)",
          rowname == "d9" ~ "D.9 (micrómetros)",
          rowname == "RA" ~ "Amplitud relativa",
          rowname == "maxdrop" ~ "Máxima gota (micrómetros)",
          rowname == "mindrop" ~ "Mínima gota (micrómetros)",
          rowname == "size_class" ~ "Diámetro clase (%)",
          rowname == "CVa" ~ "CV área (%)",
          rowname == "CVd" ~ "CV diámetro (%)",
          rowname == "drift" ~ "Drift (%)",
          rowname == "r" ~ "Bueno para rociar",
          .default = rowname
        )
      ) %>%
      dplyr::select(nombre, V1) %>%
      DT::datatable(
        colnames = c("Variable", "Valor"),
        rownames = FALSE,
        options = list(
          autoWidth = TRUE,
          dom = "t",
          pageLength = 20
        )
      ) %>%
      DT::formatStyle("nombre", `text-align` = "right") %>%
      DT::formatStyle("V1", `text-align` = "left")
  })
}
shinyApp(ui, server)
