# ==========================================
# SERVEUR (LOGIC)
# ==========================================
server <- function(input, output, session) {
  
  # --- VARIABLES DE CONTRÔLE ET DE STOCKAGE ---
  declencheurs <- reactiveValues(
    nb_listes = NULL,
    calculer = FALSE
  )
  
  # --- ÉCOUTE DU BOUTON 1 : GÉNÉRATION DES FORMULAIRES ---
  observeEvent(input$valider_nb_listes, {
    req(input$nb_listes)
    declencheurs$nb_listes <- input$nb_listes
    declencheurs$calculer  <- FALSE 
  })
  
  # --- GÉNÉRATION DYNAMIQUE DES INPUTS ---
  output$champs_listes <- renderUI({
    req(declencheurs$nb_listes)
    n_listes <- declencheurs$nb_listes 
    
    liste_inputs <- lapply(1:n_listes, function(i) {
      div(
        p(tags$b(paste("Configuration de la Liste", i))),
        fluidRow(
          column(6, textInput(inputId = paste0("nom_liste_", i), 
                              label = "Nom de la liste :", 
                              value = paste("Syndicat", i))),
          column(6, numericInput(inputId = paste0("voix_liste_", i), 
                                 label = "Nombre de voix :", 
                                 value = 0, min = 0))
        ),
        hr(style = "margin-top: 5px; margin-bottom: 15px;")
      )
    })
    
    tagList(
      h4("2. Renseignez les listes :"),
      liste_inputs,
      actionButton(inputId = "calculer_resultats", label = "2. Calculer les résultats électoraux", 
                   class = "btn-success", style = "width: 100%; margin-top: 10px; margin-bottom: 20px;")
    )
  })
  
  # --- ÉCOUTE DU BOUTON 2 : DÉCLENCHEMENT DES CALCULS ---
  observeEvent(input$calculer_resultats, {
    declencheurs$calculer <- TRUE
  })
  
  # --- EXTRACTION DES DONNÉES ISOLÉES ---
  noms_listes <- eventReactive(input$calculer_resultats, {
    req(declencheurs$nb_listes)
    sapply(1:declencheurs$nb_listes, function(i) {
      val <- input[[paste0("nom_liste_", i)]]
      if (is.null(val) || val == "") paste("Liste", i) else val
    })
  })
  
  voix <- eventReactive(input$calculer_resultats, {
    req(declencheurs$nb_listes)
    sapply(1:declencheurs$nb_listes, function(i) {
      val <- input[[paste0("voix_liste_", i)]]
      if (is.null(val) || is.na(val)) 0 else val
    })
  })
  
  sieges_valides <- eventReactive(input$calculer_resultats, { input$sieges })
  suffrages_valides <- eventReactive(input$calculer_resultats, { input$suffrages })
  
  # --- CALCULS ÉLECTORAUX DE BASE ---
  QE <- reactive({ req(declencheurs$calculer); suffrages_valides() / sieges_valides() })
  nbQE <- reactive({ req(declencheurs$calculer); voix() / QE() })
  elu1T <- reactive({ req(declencheurs$calculer); trunc(nbQE()) }) 
  siegesrestants <- reactive({ req(declencheurs$calculer); sieges_valides() - sum(elu1T()) })
  
  pourcentage <- reactive({ 
    req(declencheurs$calculer)
    total_voix <- sum(voix())
    if (total_voix == 0) return(rep(0, length(voix())))
    round((voix() / total_voix) * 100, 2)
  })
  
  # --- LOGIQUE DU SECOND TOUR (PLUS FORTE MOYENNE) SÉPARÉE ---
  calcul_second_tour <- reactive({
    req(declencheurs$calculer)
    n <- siegesrestants()
    tot <- elu1T()
    vx <- voix()
    
    historique_tables <- list()
    
    if (n > 0) {
      for (i in 1:n) {
        id_mean <- vx / (tot + 1)     
        id_siege <- trunc(id_mean / max(id_mean))
        tot <- tot + id_siege
        
        historique_tables[[i]] <- list(
          moyenne = round(id_mean, 2),
          siege_attribue = id_siege,
          sieges_obtenus = tot
        )
      }
    }
    
    return(list(historique = historique_tables, sieges_finaux = tot))
  })
  
  # --- [NOUVEAU] CONFIGURATION DES DONNÉES DU RÉCAPITULATIF (RÉACTIF) ---
  # Cette fonction génère le tableau récapitulatif afin qu'il soit partagé par l'affichage et l'export CSV
  donnees_recap <- reactive({
    req(declencheurs$calculer)
    res_2t <- calcul_second_tour()
    
    pct_formatte <- sprintf("%.2f %%", pourcentage())
    pct_total_formatte <- sprintf("%.2f %%", 100)
    
    voix_entiere <- as.character(as.integer(voix()))
    sieges_entiers <- as.character(as.integer(res_2t$sieges_finaux))
    
    voix_totale_entiere <- as.character(as.integer(sum(voix())))
    sieges_totaux_entiers <- as.character(as.integer(sum(res_2t$sieges_finaux)))
    
    df_recap <- data.frame(
      Liste = noms_listes(),
      `Nombre de votes` = voix_entiere,
      `Pourcentage des voix` = pct_formatte,
      `Total Sieges obtenus` = sieges_entiers,
      check.names = FALSE,
      stringsAsFactors = FALSE
    )
    
    ligne_total <- data.frame(
      Liste = "TOTAL",
      `Nombre de votes` = voix_totale_entiere,
      `Pourcentage des voix` = pct_total_formatte,
      `Total Sieges obtenus` = sieges_totaux_entiers,
      check.names = FALSE,
      stringsAsFactors = FALSE
    )
    
    rbind(df_recap, ligne_total)
  })
  
  # --- GESTION DE L'AFFICHAGE DE LA ZONE DE DROITE ---
  output$zone_resultats <- renderUI({
    if (is.null(declencheurs$nb_listes)) {
      return(h3("Veuillez indiquer le nombre de listes à gauche et cliquer sur le bouton (1)."))
    }
    if (!declencheurs$calculer) {
      return(h3("Remplissez les informations des listes à gauche, puis cliquez sur le bouton (2) pour afficher les résultats."))
    }
    
    tagList(
      tableOutput(outputId = "suff"),
      tableOutput(outputId = "tQE"),
      h2("Attribution des sièges au Quotient Electoral (1er Tour) :", style = "color: #2c3e50; text-align: center;"),
      tableOutput(outputId = "table"),
      tableOutput(outputId = "Tour1"),
      tableOutput(outputId = "ResteTour1"),
      uiOutput("zone_tableaux"),
      hr(style = "border-top: 3px double #8c8b8b;"),
      h2("Récapitulatif Final", style = "color: #2c3e50; text-align: center;"),
      
      # [NOUVEAU] Ajout visuel du bouton de téléchargement au-dessus du tableau récapitulatif
      div(style = "text-align: center; margin-bottom: 15px;",
          downloadButton(outputId = "exporter_recap", label = "Exporter le Récapitulatif (CSV)", class = "btn-primary")
      ),
      
      tableOutput(outputId = "table_recap")
    )
  })
  
  # --- RENDUS DES TABLEAUX DU PREMIER TOUR ---
  output$suff <- renderTable({
    rbind("Nombre de suffrages exprimés (vérification) : ", sum(voix())) 
  }, colnames = FALSE)
  
  output$tQE <- renderTable({
    rbind("Quotient électoral (QE) : ", QE()) 
  }, colnames = FALSE)
  
  output$table <- renderTable({
    cbind(Liste = noms_listes(),
          Voix = voix(),
          Nombre_de_QE = round(nbQE(), 2),
          Sieges_1er_tour = elu1T())
  }, rownames = TRUE, colnames = TRUE, align = 'c', bordered = TRUE)
  
  output$Tour1 <- renderTable({
    rbind("Sièges attribués au premier tour : ", sum(elu1T()))
  }, colnames = FALSE)
  
  output$ResteTour1 <- renderTable({
    rbind("Sièges restant à pourvoir après le premier tour : ", siegesrestants())
  }, colnames = FALSE)
  
  # --- RENDU DE LA PLUS FORTE MOYENNE (Étape par étape) ---
  output$zone_tableaux <- renderUI({
    res_2t <- calcul_second_tour()
    noms <- noms_listes()
    n <- siegesrestants()
    
    if (n <= 0) {
      return(p("Tous les sièges ont été pourvus au premier tour."))
    }
    
    table_output_list <- lapply(1:n, function(i) {
      id_table <- paste0("table_etape_", i)
      donnees_etape <- res_2t$historique[[i]]
      
      output[[id_table]] <- renderTable({
        cbind(Liste = noms,
              Moyenne = donnees_etape$moyenne,
              Siege_attribue = donnees_etape$siege_attribue,
              Sieges_cumules = donnees_etape$sieges_obtenus)
      }, rownames = TRUE, colnames = TRUE, align = 'c', bordered = TRUE)
      
      div(
        h3(paste("Plus forte moyenne : attribution du siège", i)),
        tableOutput(id_table),
        hr()
      )
    })
    
    do.call(tagList, table_output_list)
  })
  
  # --- [MODIFIÉ] RENDU DU TABLEAU RÉCAPITULATIF ---
  output$table_recap <- renderTable({
    donnees_recap() # Fait désormais appel à la fonction réactive globale
  }, rownames = FALSE, colnames = TRUE, align = 'c', bordered = TRUE,
  striped = TRUE, hover = TRUE) 
  
  # --- [NOUVEAU] TRAITEMENT DU BOUTON DE TÉLÉCHARGEMENT ---
  output$exporter_recap <- downloadHandler(
    filename = function() {
      paste0("recapitulatif_elections_", Sys.Date(), ".csv")
    },
    content = function(file) {
      # Exportation du contenu nettoyé des caractères spéciaux " %" pour l'exploitation des données
      df_export <- donnees_recap()
      # Optionnel : nettoyer le symbole % pour l'export Excel/CSV si nécessaire
      df_export$`Pourcentage des voix` <- gsub(" %%", "", df_export$`Pourcentage des voix`)
      
      write.csv2(df_export, file, row.names = FALSE, fileEncoding = "UTF-8")
    }
  )
}# ==========================================
# SERVEUR (LOGIC)
# ==========================================
server <- function(input, output, session) {
  
  # --- VARIABLES DE CONTRÔLE ET DE STOCKAGE ---
  declencheurs <- reactiveValues(
    nb_listes = NULL,
    calculer = FALSE
  )
  
  # --- ÉCOUTE DU BOUTON 1 : GÉNÉRATION DES FORMULAIRES ---
  observeEvent(input$valider_nb_listes, {
    req(input$nb_listes)
    declencheurs$nb_listes <- input$nb_listes
    declencheurs$calculer  <- FALSE 
  })
  
  # --- GÉNÉRATION DYNAMIQUE DES INPUTS ---
  output$champs_listes <- renderUI({
    req(declencheurs$nb_listes)
    n_listes <- declencheurs$nb_listes 
    
    liste_inputs <- lapply(1:n_listes, function(i) {
      div(
        p(tags$b(paste("Configuration de la Liste", i))),
        fluidRow(
          column(6, textInput(inputId = paste0("nom_liste_", i), 
                              label = "Nom de la liste :", 
                              value = paste("Syndicat", i))),
          column(6, numericInput(inputId = paste0("voix_liste_", i), 
                                 label = "Nombre de voix :", 
                                 value = 0, min = 0))
        ),
        hr(style = "margin-top: 5px; margin-bottom: 15px;")
      )
    })
    
    tagList(
      h4("2. Renseignez les listes :"),
      liste_inputs,
      actionButton(inputId = "calculer_resultats", label = "2. Calculer les résultats électoraux", 
                   class = "btn-success", style = "width: 100%; margin-top: 10px; margin-bottom: 20px;")
    )
  })
  
  # --- ÉCOUTE DU BOUTON 2 : DÉCLENCHEMENT DES CALCULS ---
  observeEvent(input$calculer_resultats, {
    declencheurs$calculer <- TRUE
  })
  
  # --- EXTRACTION DES DONNÉES ISOLÉES ---
  noms_listes <- eventReactive(input$calculer_resultats, {
    req(declencheurs$nb_listes)
    sapply(1:declencheurs$nb_listes, function(i) {
      val <- input[[paste0("nom_liste_", i)]]
      if (is.null(val) || val == "") paste("Liste", i) else val
    })
  })
  
  voix <- eventReactive(input$calculer_resultats, {
    req(declencheurs$nb_listes)
    sapply(1:declencheurs$nb_listes, function(i) {
      val <- input[[paste0("voix_liste_", i)]]
      if (is.null(val) || is.na(val)) 0 else val
    })
  })
  
  sieges_valides <- eventReactive(input$calculer_resultats, { input$sieges })
  suffrages_valides <- eventReactive(input$calculer_resultats, { input$suffrages })
  
  # --- CALCULS ÉLECTORAUX DE BASE ---
  QE <- reactive({ req(declencheurs$calculer); suffrages_valides() / sieges_valides() })
  nbQE <- reactive({ req(declencheurs$calculer); voix() / QE() })
  elu1T <- reactive({ req(declencheurs$calculer); trunc(nbQE()) }) 
  siegesrestants <- reactive({ req(declencheurs$calculer); sieges_valides() - sum(elu1T()) })
  
  pourcentage <- reactive({ 
    req(declencheurs$calculer)
    total_voix <- sum(voix())
    if (total_voix == 0) return(rep(0, length(voix())))
    round((voix() / total_voix) * 100, 2)
  })
  
  # --- LOGIQUE DU SECOND TOUR (PLUS FORTE MOYENNE) SÉPARÉE ---
  # Stocke l'historique de chaque étape et détermine le total final des sièges
  calcul_second_tour <- reactive({
    req(declencheurs$calculer)
    n <- siegesrestants()
    tot <- elu1T()
    vx <- voix()
    
    historique_tables <- list()
    
    if (n > 0) {
      for (i in 1:n) {
        id_mean <- vx / (tot + 1)     
        id_siege <- trunc(id_mean / max(id_mean))
        tot <- tot + id_siege
        
        historique_tables[[i]] <- list(
          moyenne = round(id_mean, 2),
          siege_attribue = id_siege,
          sieges_obtenus = tot
        )
      }
    }
    
    return(list(historique = historique_tables, sieges_finaux = tot))
  })
  
  # --- GESTION DE L'AFFICHAGE DE LA ZONE DE DROITE ---
  output$zone_resultats <- renderUI({
    if (is.null(declencheurs$nb_listes)) {
      return(h3("Veuillez indiquer le nombre de listes à gauche et cliquer sur le bouton (1)."))
    }
    if (!declencheurs$calculer) {
      return(h3("Remplissez les informations des listes à gauche, puis cliquez sur le bouton (2) pour afficher les résultats."))
    }
    
    tagList(
      tableOutput(outputId = "suff"),
      tableOutput(outputId = "tQE"),
      h2("Attribution des sièges au Quotient Electoral (1er Tour) :", style = "color: #2c3e50; text-align: center;"),
      tableOutput(outputId = "table"),
      tableOutput(outputId = "Tour1"),
      tableOutput(outputId = "ResteTour1"),
      uiOutput("zone_tableaux"),
      hr(style = "border-top: 3px double #8c8b8b;"),
      h2("Récapitulatif Final", style = "color: #2c3e50; text-align: center;"),
      tableOutput(outputId = "table_recap")
    )
  })
  
  # --- RENDUS DES TABLEAUX DU PREMIER TOUR ---
  output$suff <- renderTable({
    rbind("Nombre de suffrages exprimés (vérification) : ", sum(voix())) 
  }, colnames = FALSE)
  
  output$tQE <- renderTable({
    rbind("Quotient électoral (QE) : ", QE()) 
  }, colnames = FALSE)
  
  output$table <- renderTable({
    cbind(Liste = noms_listes(),
          Voix = voix(),
          Nombre_de_QE = round(nbQE(), 2),
          Sieges_1er_tour = elu1T())
  }, rownames = TRUE, colnames = TRUE, align = 'c', bordered = TRUE,
 # caption = "<b>Attribution des sièges au Quotient Electoral (1er Tour) :</b>",
  #caption.placement = "top"
 )
  
  output$Tour1 <- renderTable({
    rbind("Sièges attribués au premier tour : ", sum(elu1T()))
  }, colnames = FALSE)
  
  output$ResteTour1 <- renderTable({
    rbind("Sièges restant à pourvoir après le premier tour : ", siegesrestants())
  }, colnames = FALSE)
  
  # --- RENDU DE LA PLUS FORTE MOYENNE (Étape par étape) ---
  output$zone_tableaux <- renderUI({
    res_2t <- calcul_second_tour()
    noms <- noms_listes()
    n <- siegesrestants()
    
    if (n <= 0) {
      return(p("Tous les sièges ont été pourvus au premier tour."))
    }
    
    table_output_list <- lapply(1:n, function(i) {
      id_table <- paste0("table_etape_", i)
      donnees_etape <- res_2t$historique[[i]]
      
      output[[id_table]] <- renderTable({
        cbind(Liste = noms,
              Moyenne = donnees_etape$moyenne,
              Siege_attribue = donnees_etape$siege_attribue,
              Sieges_cumules = donnees_etape$sieges_obtenus)
      }, rownames = TRUE, colnames = TRUE, align = 'c', bordered = TRUE)
      
      div(
        h3(paste("Plus forte moyenne : attribution du siège", i)),
        tableOutput(id_table),
        hr()
      )
    })
    
    do.call(tagList, table_output_list)
  })
  
  output$table_recap <- renderTable({
    res_2t <- calcul_second_tour()
    
    # Étape A : Formater le pourcentage textuellement à 2 décimales fixes avec le symbole %
    pct_formatte <- sprintf("%.2f %%", pourcentage())
    pct_total_formatte <- sprintf("%.2f %%", 100)
    
    # Étape B : Convertir en entier, puis en caractère pur pour supprimer le .00 automatiquement
    voix_entiere <- as.character(as.integer(voix()))
    sieges_entiers <- as.character(as.integer(res_2t$sieges_finaux))
    
    voix_totale_entiere <- as.character(as.integer(sum(voix())))
    sieges_totaux_entiers <- as.character(as.integer(sum(res_2t$sieges_finaux)))
    
    # Étape C : Construction de la structure de données finale
    df_recap <- data.frame(
      Liste = noms_listes(),
      `Nombre de votes` = voix_entiere,
      `Pourcentage des voix` = pct_formatte,
      `Total Sieges obtenus` = sieges_entiers,
      check.names = FALSE,
      stringsAsFactors = FALSE
    )
    
    ligne_total <- data.frame(
      Liste = "TOTAL",
      `Nombre de votes` = voix_totale_entiere,
      `Pourcentage des voix` = pct_total_formatte,
      `Total Sieges obtenus` = sieges_totaux_entiers,
      check.names = FALSE,
      stringsAsFactors = FALSE
    )
    
    rbind(df_recap, ligne_total)
  }, rownames = FALSE, colnames = TRUE, align = 'c', bordered = TRUE,
  striped = TRUE, hover = TRUE) 
  # Note : Aucun argument 'digits' requis ici, le formatage a été forcé en texte en amont
}# ==========================================
# SERVEUR (LOGIC)
# ==========================================
server <- function(input, output, session) {
  
  # --- VARIABLES DE CONTRÔLE ET DE STOCKAGE ---
  declencheurs <- reactiveValues(
    nb_listes = NULL,
    calculer = FALSE
  )
  
  # --- ÉCOUTE DU BOUTON 1 : GÉNÉRATION DES FORMULAIRES ---
  observeEvent(input$valider_nb_listes, {
    req(input$nb_listes)
    declencheurs$nb_listes <- input$nb_listes
    declencheurs$calculer  <- FALSE 
  })
  
  # --- GÉNÉRATION DYNAMIQUE DES INPUTS ---
  output$champs_listes <- renderUI({
    req(declencheurs$nb_listes)
    n_listes <- declencheurs$nb_listes 
    
    liste_inputs <- lapply(1:n_listes, function(i) {
      div(
        p(tags$b(paste("Configuration de la Liste", i))),
        fluidRow(
          column(6, textInput(inputId = paste0("nom_liste_", i), 
                              label = "Nom de la liste :", 
                              value = paste("Syndicat", i))),
          column(6, numericInput(inputId = paste0("voix_liste_", i), 
                                 label = "Nombre de voix :", 
                                 value = 0, min = 0))
        ),
        hr(style = "margin-top: 5px; margin-bottom: 15px;")
      )
    })
    
    tagList(
      h4("2. Renseignez les listes :"),
      liste_inputs,
      actionButton(inputId = "calculer_resultats", label = "2. Calculer les résultats électoraux", 
                   class = "btn-success", style = "width: 100%; margin-top: 10px; margin-bottom: 20px;")
    )
  })
  
  # --- ÉCOUTE DU BOUTON 2 : DÉCLENCHEMENT DES CALCULS ---
  observeEvent(input$calculer_resultats, {
    declencheurs$calculer <- TRUE
  })
  
  # --- EXTRACTION DES DONNÉES ISOLÉES ---
  noms_listes <- eventReactive(input$calculer_resultats, {
    req(declencheurs$nb_listes)
    sapply(1:declencheurs$nb_listes, function(i) {
      val <- input[[paste0("nom_liste_", i)]]
      if (is.null(val) || val == "") paste("Liste", i) else val
    })
  })
  
  voix <- eventReactive(input$calculer_resultats, {
    req(declencheurs$nb_listes)
    sapply(1:declencheurs$nb_listes, function(i) {
      val <- input[[paste0("voix_liste_", i)]]
      if (is.null(val) || is.na(val)) 0 else val
    })
  })
  
  sieges_valides <- eventReactive(input$calculer_resultats, { input$sieges })
  suffrages_valides <- eventReactive(input$calculer_resultats, { input$suffrages })
  
  # --- CALCULS ÉLECTORAUX DE BASE ---
  QE <- reactive({ req(declencheurs$calculer); suffrages_valides() / sieges_valides() })
  nbQE <- reactive({ req(declencheurs$calculer); voix() / QE() })
  elu1T <- reactive({ req(declencheurs$calculer); trunc(nbQE()) }) 
  siegesrestants <- reactive({ req(declencheurs$calculer); sieges_valides() - sum(elu1T()) })
  
  pourcentage <- reactive({ 
    req(declencheurs$calculer)
    total_voix <- sum(voix())
    if (total_voix == 0) return(rep(0, length(voix())))
    round((voix() / total_voix) * 100, 2)
  })
  
  # --- LOGIQUE DU SECOND TOUR (PLUS FORTE MOYENNE) SÉPARÉE ---
  # Stocke l'historique de chaque étape et détermine le total final des sièges
  calcul_second_tour <- reactive({
    req(declencheurs$calculer)
    n <- siegesrestants()
    tot <- elu1T()
    vx <- voix()
    
    historique_tables <- list()
    
    if (n > 0) {
      for (i in 1:n) {
        id_mean <- vx / (tot + 1)     
        id_siege <- trunc(id_mean / max(id_mean))
        tot <- tot + id_siege
        
        historique_tables[[i]] <- list(
          moyenne = round(id_mean, 2),
          siege_attribue = id_siege,
          sieges_obtenus = tot
        )
      }
    }
    
    return(list(historique = historique_tables, sieges_finaux = tot))
  })
  
  # --- GESTION DE L'AFFICHAGE DE LA ZONE DE DROITE ---
  output$zone_resultats <- renderUI({
    if (is.null(declencheurs$nb_listes)) {
      return(h3("Veuillez indiquer le nombre de listes à gauche et cliquer sur le bouton (1)."))
    }
    if (!declencheurs$calculer) {
      return(h3("Remplissez les informations des listes à gauche, puis cliquez sur le bouton (2) pour afficher les résultats."))
    }
    
    tagList(
      tableOutput(outputId = "suff"),
      tableOutput(outputId = "tQE"),
      tableOutput(outputId = "table"),
      tableOutput(outputId = "Tour1"),
      tableOutput(outputId = "ResteTour1"),
      uiOutput("zone_tableaux"),
      hr(style = "border-top: 3px double #8c8b8b;"),
      h2("Récapitulatif Final", style = "color: #2c3e50; text-align: center;"),
      tableOutput(outputId = "table_recap")
    )
  })
  
  # --- RENDUS DES TABLEAUX DU PREMIER TOUR ---
  output$suff <- renderTable({
    rbind("Nombre de suffrages exprimés (vérification) : ", sum(voix())) 
  }, colnames = FALSE)
  
  output$tQE <- renderTable({
    rbind("Quotient électoral (QE) : ", QE()) 
  }, colnames = FALSE)
  
  output$table <- renderTable({
    cbind(Liste = noms_listes(),
          Voix = voix(),
          Nombre_de_QE = round(nbQE(), 2),
          Sieges_1er_tour = elu1T())
  }, rownames = TRUE, colnames = TRUE, align = 'c', bordered = TRUE,
  caption = "<b>Attribution des sièges au Quotient Electoral (1er Tour) :</b>",
  caption.placement = "top")
  
  output$Tour1 <- renderTable({
    rbind("Sièges attribués au premier tour : ", sum(elu1T()))
  }, colnames = FALSE)
  
  output$ResteTour1 <- renderTable({
    rbind("Sièges restant à pourvoir après le premier tour : ", siegesrestants())
  }, colnames = FALSE)
  
  # --- RENDU DE LA PLUS FORTE MOYENNE (Étape par étape) ---
  output$zone_tableaux <- renderUI({
    res_2t <- calcul_second_tour()
    noms <- noms_listes()
    n <- siegesrestants()
    
    if (n <= 0) {
      return(p("Tous les sièges ont été pourvus au premier tour."))
    }
    
    table_output_list <- lapply(1:n, function(i) {
      id_table <- paste0("table_etape_", i)
      donnees_etape <- res_2t$historique[[i]]
      
      output[[id_table]] <- renderTable({
        cbind(Liste = noms,
              Moyenne = donnees_etape$moyenne,
              Siege_attribue = donnees_etape$siege_attribue,
              Sieges_cumules = donnees_etape$sieges_obtenus)
      }, rownames = TRUE, colnames = TRUE, align = 'c', bordered = TRUE)
      
      div(
        h3(paste("Plus forte moyenne : attribution du siège", i)),
        tableOutput(id_table),
        hr()
      )
    })
    
    do.call(tagList, table_output_list)
  })
  
  output$table_recap <- renderTable({
    res_2t <- calcul_second_tour()
    
    # Étape A : Formater le pourcentage textuellement à 2 décimales fixes avec le symbole %
    pct_formatte <- sprintf("%.2f %%", pourcentage())
    pct_total_formatte <- sprintf("%.2f %%", 100)
    
    # Étape B : Convertir en entier, puis en caractère pur pour supprimer le .00 automatiquement
    voix_entiere <- as.character(as.integer(voix()))
    sieges_entiers <- as.character(as.integer(res_2t$sieges_finaux))
    
    voix_totale_entiere <- as.character(as.integer(sum(voix())))
    sieges_totaux_entiers <- as.character(as.integer(sum(res_2t$sieges_finaux)))
    
    # Étape C : Construction de la structure de données finale
    df_recap <- data.frame(
      Liste = noms_listes(),
      `Nombre de votes` = voix_entiere,
      `Pourcentage des voix` = pct_formatte,
      `Total Sieges obtenus` = sieges_entiers,
      check.names = FALSE,
      stringsAsFactors = FALSE
    )
    
    ligne_total <- data.frame(
      Liste = "TOTAL",
      `Nombre de votes` = voix_totale_entiere,
      `Pourcentage des voix` = pct_total_formatte,
      `Total Sieges obtenus` = sieges_totaux_entiers,
      check.names = FALSE,
      stringsAsFactors = FALSE
    )
    
    rbind(df_recap, ligne_total)
  }, rownames = FALSE, colnames = TRUE, align = 'c', bordered = TRUE,
  striped = TRUE, hover = TRUE) 
  # Note : Aucun argument 'digits' requis ici, le formatage a été forcé en texte en amont
}
