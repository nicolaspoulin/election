#
# This is the user-interface definition of a Shiny web application. You can
# run the application by clicking 'Run App' above.
#
# Find out more about building applications with Shiny here:
#
#    https://shiny.posit.co/
#

library(shiny)

# Define UI for application that draws a histogram
fluidPage(
  
  # Application title
  titlePanel("Comité Social d'Administration (CSA)"),
  
  # Sidebar with a slider input for number of bins
  sidebarLayout(
    sidebarPanel(
   #   img(src = "SUD EDUC Bandeau ECOLE 15x60.png", width="100%"),#height = "150px", width = "600px"),
      sliderInput("sieges",
                  "Nombre de sièges à répartir :",
                  min = 1,
                  max = 20,
                  value = 10),
      numericInput(inputId = "suffrages", label = "Suffrages exprimés :",
                   value = 100, min = 0, max = 1e6, step = 1),
      numericInput(inputId = "Sud", label = "Voix Sud éducation :",
                   value = 0, min = 0, max = 1e6, step = 1),
      numericInput(inputId = "UNSA", label = "Voix SE UNSA :",
                   value = 0, min = 0, max = 1e6, step = 1),
      numericInput(inputId = "FSU", label = "Voix FSU :",
                   value = 0, min = 0, max = 1e6, step = 1),
      numericInput(inputId = "CGT", label = "Voix CGT :",
                   value = 0, min = 0, max = 1e6, step = 1),
      numericInput(inputId = "SNALC", label = "Voix SNALC :",
                   value = 0, min = 0, max = 1e6, step = 1),
      numericInput(inputId = "CFDT", label = "Voix CFDT :",
                   value = 0, min = 0, max = 1e6, step = 1),
      numericInput(inputId = "SNPTES", label = "Voix SNPTES :",
                   value = 0, min = 0, max = 1e6, step = 1),
      #    numericInput(inputId = "C384", label = "Voix C384 :",
      #             value = NULL, min = 0, max = 1e6, step = 1),
      numericInput(inputId = "FO", label = "Voix FO :",
                   value = 0, min = 0, max = 1e6, step = 1),
      numericInput(inputId = "ASAMEN", label = "Voix ASAMEN :",
                   value = 0, min = 0, max = 1e6, step = 1),
      numericInput(inputId = "CFTC", label = "Voix CFTC :",
                   value = 0, min = 0, max = 1e6, step = 1),
      numericInput(inputId = "SNCL", label = "Voix SNCL :",
                   value = 0, min = 0, max = 1e6, step = 1),
      numericInput(inputId = "SNAPEN", label = "Voix SNAPEN :",
                   value = 0, min = 0, max = 1e6, step = 1),
      numericInput(inputId = "FEN_UAPE", label = "Voix FEN-UAPE :",
                   value = 0, min = 0, max = 1e6, step = 1),
      numericInput(inputId = "Action_et_democratie", label = "Voix Action et démocratie :",
                   value = 0, min = 0, max = 1e6, step = 1),
      numericInput(inputId = "SNE", label = "Voix SNE :",
                   value = 0, min = 0, max = 1e6, step = 1),
      numericInput(inputId = "SENRES", label = "Voix SENRES :",
                   value = 0, min = 0, max = 1e6, step = 1),
      numericInput(inputId = "UDAS", label = "Voix UDAS :",
                   value = 0, min = 0, max = 1e6, step = 1),
      numericInput(inputId = "convergence", label = "Voix les syndicats eiL Convergence :",
                   value = 0, min = 0, max = 1e6, step = 1),
      numericInput(inputId = "SPEG", label = "Voix SPEG :",
                   value = 0, min = 0, max = 1e6, step = 1),
      numericInput(inputId = "STCEducation", label = "Voix STC Education :",
                   value = 0, min = 0, max = 1e6, step = 1),
      
      
      submitButton(text = "Mise à jour des données")
      #textInput(inputId = "ListSud", label = "Nom de la liste SUD", value = "")
    ),
    
    mainPanel(
      tableOutput(outputId = "suff"),
      tableOutput(outputId = "tQE"),
      tableOutput(outputId = "table"),
      tableOutput(outputId = "Tour1"),
      tableOutput(outputId = "ResteTour1"),
      uiOutput("zone_tableaux"),
      tableOutput(outputId = "tablef")
    )
  )
)
