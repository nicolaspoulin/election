#
# This is the server logic of a Shiny web application. You can run the
# application by clicking 'Run App' above.
#
# Find out more about building applications with Shiny here:
#
#    https://shiny.posit.co/
#

library(shiny)




# Define server logic required to draw a table
function(input, output, session) {
  # variables réactives stockées car utilisées plusieurs fois
  siegesrestant<-reactive({input$sieges})
  QE<-reactive({input$suffrages/input$sieges})
  voix<-reactive({c(input$Sud,input$UNSA,input$FSU,input$CGT,input$SNALC,input$CFDT,input$SNPTES,input$FO,input$ASAMEN,input$CFTC,input$SNCL,input$SNAPEN,input$FEN_UAPE,input$Action_et_democratie,input$SNE,input$SENRES,input$UDAS,input$convergence,input$SPEG,input$STCEducation)})
  nbQE<-reactive({c(input$Sud,input$UNSA,input$FSU,input$CGT,input$SNALC,input$CFDT,input$SNPTES,input$FO,input$ASAMEN,input$CFTC,input$SNCL,input$SNAPEN,input$FEN_UAPE,input$Action_et_democratie,input$SNE,input$SENRES,input$UDAS,input$convergence,input$SPEG,input$STCEducation)/(input$suffrages/input$sieges)})
  pourcentage<-reactive({round(c(input$Sud,input$UNSA,input$FSU,input$CGT,input$SNALC,input$CFDT,input$SNPTES,input$FO,input$ASAMEN,input$CFTC,input$SNCL,input$SNAPEN,input$FEN_UAPE,input$Action_et_democratie,input$SNE,input$SENRES,input$UDAS,input$convergence,input$SPEG,input$STCEducation)/input$suffrages*100,2)})
  elu1T<-reactive({trunc(nbQE())}) 
  cand1T<-reactive({input$sieges-elu1T()})
  mean1T<-reactive({voix()/(elu1T()+1)})
  
  # CORRECTION : Création d'une variable réactive pour stocker le total final des sièges
  # Initialement, elle prend la valeur des élus du 1er tour
  valeurs_globales <- reactiveValues(sieges_finaux = NULL)  
  
  # rendu
  output$suff <- renderTable({rbind("Nombre de suffrages (vérification) : ",input$Sud+input$UNSA+input$FSU+input$CGT+input$SNALC+input$CFDT+input$SNPTES+input$FO+input$ASAMEN+input$CFTC+input$SNCL+input$SNAPEN+input$FEN_UAPE+input$Action_et_democratie+input$SNE+input$SENRES+input$UDAS+input$convergence+input$SPEG+input$STCEducation) },colnames=F)
  output$tQE <- renderTable({rbind("Quotient électoral (QE) : ",QE()) },colnames=F)
  output$table <- renderTable({cbind(Liste=c("Sud éducation","SE UNSA","FSU","CGT","SNALC"
                                            ,"CFDT","SNPTES","FO","ASAMEN","CFTC","SNCL",
                                            "SNAPEN","FEN-UAPE","Action et democratie","SNE",
                                            "SENRES","UDAS","les syndicats eiL Convergence",
                                            "SPEG","STC Education"),
                                    Voix=voix(),
                                    Nombre_de_QE=round(nbQE(),2),
                                    Sieges_1er_tour=elu1T())},
                              rownames = T,colnames=T,align='c',bordered = T,
                              caption=paste("<b>Attribution des sièges au Quotien Electoral :</b>"),
                              caption.placement = getOption("xtable.caption.placement", "top"),
                              caption.width = getOption("xtable.caption.width", NULL))

  
  output$Tour1 <- renderTable({rbind("Sièges attribués au premier tour : ",sum(elu1T()))
  },colnames=F)
  output$ResteTour1 <- renderTable({rbind("Sièges restant à pourvoir après le premier tour : ",input$sieges-sum(elu1T()))
  },colnames=F)
  siegesrestants<-reactive({input$sieges-sum(elu1T())})
  
  output$zone_tableaux <- renderUI({
    n <- siegesrestants()
    tot <- elu1T()
    voix <- voix()
    
    table_output_list <- lapply(1:n, function(i) {
      # Création d'un identifiant unique pour chaque tableau
      id_table <- paste0("table_", i)
      
      # Calcul de la moyenne avec le total mis à jour à l'étape précédente
      id_mean <- voix / (tot + 1)     
      
      # Attribution du siège actuel
      id_siege <- trunc(id_mean / max(id_mean))
      
      # << IMPORTANT >> : Utilisation de <<- pour écraser et sauvegarder le 
      # nouveau total pour la prochaine itération du lapply
      tot <<- tot + id_siege
      id_totalsiege <- tot   
  
      # CORRECTION : À la dernière itération de la boucle, on sauvegarde le résultat 
      # final dans notre variable réactive pour le tableau récapitulatif
      if (i == n) {
        valeurs_globales$sieges_finaux <- id_totalsiege
        return(p("Tous les sièges ont été pourvus"))
      }
          
      # Création dynamique du rendu du tableau dans le serveur
      output[[id_table]] <- renderTable({
        cbind(Liste = c("Sud éducation", "SE UNSA", "FSU", "CGT", "SNALC", "CFDT", "SNPTES", "FO"),
              moyenne = round(id_mean, 2),
              Siege_attribue = id_siege,
                Sieges_obtenus = id_totalsiege)
      }, rownames = TRUE, colnames = TRUE, align = 'c', bordered = TRUE)
      
      # Structure visuelle pour chaque tableau
      div(
        paste("Plus forte moyenne : attribution du siège", i),
        tableOutput(id_table),
        hr()
      )
    })
    
    do.call(tagList, table_output_list)
  })
  

output$tablef <- renderTable({cbind(Liste=c("Sud éducation","SE UNSA","FSU","CGT","SNALC"
                                           ,"CFDT","SNPTES","FO"),
                                   Voix=voix(),
                                   Pourcentage=pourcentage(),
                               #    Nombre_de_QE=round(nbQE(),2),
                                   Sieges_obtenus=valeurs_globales$sieges_finaux
                               )},
                            rownames = T,colnames=T,align='c',bordered = T,
                            caption=paste("<b>Répartition finale des sièges :</b>"),
                            caption.placement = getOption("xtable.caption.placement", "top"),
                            caption.width = getOption("xtable.caption.width", NULL))

}

