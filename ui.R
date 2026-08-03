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
                   value = 9015, min = 0, max = 1e6, step = 1),
      numericInput(inputId = "Sud", label = "Voix Sud éducation :",
                   value = 550, min = 0, max = 1e6, step = 1),
      numericInput(inputId = "UNSA", label = "Voix CE UNSA :",
                   value = 2784, min = 0, max = 1e6, step = 1),
      numericInput(inputId = "FSU", label = "Voix FSU :",
                   value = 2288, min = 0, max = 1e6, step = 1),
      numericInput(inputId = "CGT", label = "Voix CGT :",
                   value = 563, min = 0, max = 1e6, step = 1),
      numericInput(inputId = "SNALC", label = "Voix SNALC :",
                   value = 521, min = 0, max = 1e6, step = 1),
      numericInput(inputId = "CFDT", label = "Voix CFDT :",
                   value = 438, min = 0, max = 1e6, step = 1),
      numericInput(inputId = "SNPTES", label = "Voix SNPTES :",
                   value = 116, min = 0, max = 1e6, step = 1),
      #    numericInput(inputId = "C384", label = "Voix C384 :",
      #             value = NULL, min = 0, max = 1e6, step = 1),
      numericInput(inputId = "FO", label = "Voix FO :",
                   value = 1755, min = 0, max = 1e6, step = 1),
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
