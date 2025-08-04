library(shiny)
library(hydropaper)
library(EBImage)
library(tidyverse)
library(DT)
library(bslib)

shinyUI(page_sidebar(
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
              buttonLabel="Cargar imagen",
              multiple = F)
    
  ),
  layout_column_wrap(
    width = 1/2,
    height = 300,
    
    card(card_header(
      "Estimaciones"),
      dataTableOutput("pa_tb")),
    
    layout_column_wrap(
      width = 1,
      heights_equal = "row",
    card(card_header(
      "Foto recortada"),
      plotOutput("bb_plot")),
  
    card(card_header(
      "Foto reconocimiento de gotas"),
      plotOutput("pa_plot")),
      
      
      
    )
  
    
    # col_widths = c(8,4,8)
    )
  )
)