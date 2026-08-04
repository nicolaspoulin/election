library(shiny)

# ==========================================
# INTERFACE UTILISATEUR (UI)
# ==========================================
ui <- fluidPage(
  
  titlePanel("Comité Social d'Administration (CSA)"),
  
  sidebarLayout(
    sidebarPanel(
      sliderInput("sieges",
                  "Nombre de sièges à répartir :",
                  min = 1, max = 20, value = 10),
      
      numericInput(inputId = "suffrages", label = "Suffrages exprimés :",
                   value = 100, min = 0, max = 1e6, step = 1),
      
      hr(),
      # Étape 1 : Saisie du nombre de listes
      numericInput(inputId = "nb_listes", label = "Indiquez le nombre de listes candidates :",
                   value = 3, min = 1, max = 20, step = 1),
      
      actionButton(inputId = "valider_nb_listes", label = "1. Générer les formulaires des listes", 
                   class = "btn-primary", style = "width: 100%; margin-bottom: 15px;"),
      
      # Étape 2 : Zone dynamique qui apparaît après le bouton 1
      uiOutput("champs_listes")
    ),
    
    mainPanel(
      # Les résultats ne s'affichent que si l'utilisateur clique sur le bouton de calcul final
      uiOutput("zone_resultats")
    )
  )
)

