# ============================================
# APPLICATION SHINY - MODÉLISATION ARIMA/SARIMA
# VERSION CORRIGÉE (TYPES DE NOTIFICATION FIXES)
# ============================================

# Chargement des bibliothèques
library(shiny)
library(shinydashboard)
library(tidyverse)
library(lubridate)
library(tseries)
library(forecast)
library(ggplot2)
library(plotly)
library(DT)

# ============================================
# PRÉPARATION DES DONNÉES
# ============================================

# Importation des données
gold_data <- read.csv("C:/Users/bouba/Desktop/Ts_project/Gold (1).csv", 
                      stringsAsFactors = FALSE)
gold_data$DATE <- as.Date(gold_data$DATE)
gold_data$VALUE <- as.numeric(gold_data$VALUE)

# Agrégation mensuelle
gold_monthly <- gold_data %>%
  mutate(Month = floor_date(DATE, "month")) %>%
  group_by(Month) %>%
  summarise(VALUE = mean(VALUE, na.rm = TRUE)) %>%
  filter(!is.na(VALUE))

gold_monthly_ts <- ts(gold_monthly$VALUE, start = c(1995, 1), frequency = 12)

# Séparation train/test
n <- length(gold_monthly_ts)
train_size <- floor(0.8 * n)
train <- gold_monthly_ts[1:train_size]
test <- gold_monthly_ts[(train_size + 1):n]

# ============================================
# INTERFACE UTILISATEUR (UI)
# ============================================

ui <- dashboardPage(
  dashboardHeader(title = "📈 Modélisation ARIMA/SARIMA - Prix de l'Or"),
  
  dashboardSidebar(
    sidebarMenu(
      menuItem("Modèles Auto", tabName = "auto", icon = icon("robot")),
      menuItem("Modèles Manuels", tabName = "manual", icon = icon("sliders-h")),
      menuItem("Comparaison", tabName = "comparison", icon = icon("chart-simple")),
      menuItem("Diagnostic", tabName = "diagnostic", icon = icon("stethoscope")),
      menuItem("Prévisions", tabName = "forecast", icon = icon("calendar-alt")),
      menuItem("Résultats", tabName = "results", icon = icon("table"))
    )
  ),
  
  dashboardBody(
    tags$head(
      tags$style(HTML("
        .content-wrapper, .right-side {
          background-color: #f4f4f4;
        }
        .main-header .logo {
          background-color: #b8860b;
          font-weight: bold;
        }
        .main-header .navbar {
          background-color: #daa520;
        }
        .box {
          border-radius: 10px;
          box-shadow: 0 2px 5px rgba(0,0,0,0.1);
        }
      "))
    ),
    
    tabItems(
      # ==================== TAB MODÈLES AUTO ====================
      tabItem(tabName = "auto",
              fluidRow(
                box(
                  title = "🤖 Modèles Automatiques",
                  status = "primary",
                  solidHeader = TRUE,
                  width = 12,
                  div(
                    style = "text-align: center;",
                    h4("Sélection automatique des meilleurs paramètres ARIMA/SARIMA"),
                    p("Les modèles sont entraînés sur", train_size, "mois (1995-2013) et testés sur", 
                      length(test), "mois (2014-2016)")
                  )
                )
              ),
              fluidRow(
                box(
                  title = "Auto ARIMA (sans saisonnalité)",
                  status = "warning",
                  solidHeader = TRUE,
                  width = 6,
                  actionButton("run_auto_arima", "Exécuter Auto ARIMA", 
                               class = "btn-warning btn-block"),
                  hr(),
                  verbatimTextOutput("auto_arima_summary")
                ),
                box(
                  title = "Auto SARIMA (avec saisonnalité)",
                  status = "success",
                  solidHeader = TRUE,
                  width = 6,
                  actionButton("run_auto_sarima", "Exécuter Auto SARIMA", 
                               class = "btn-success btn-block"),
                  hr(),
                  verbatimTextOutput("auto_sarima_summary")
                )
              )
      ),
      
      # ==================== TAB MODÈLES MANUELS ====================
      tabItem(tabName = "manual",
              fluidRow(
                box(
                  title = "🎛️ Paramètres ARIMA manuels",
                  status = "primary",
                  solidHeader = TRUE,
                  width = 3,
                  h4("Partie non saisonnière"),
                  numericInput("manual_p", "p (AR):", value = 1, min = 0, max = 3),
                  numericInput("manual_d", "d (Différenciation):", value = 1, min = 0, max = 1),
                  numericInput("manual_q", "q (MA):", value = 1, min = 0, max = 3),
                  hr(),
                  h4("Partie saisonnière"),
                  checkboxInput("seasonal_check", "Ajouter la composante saisonnière", value = TRUE),
                  conditionalPanel(
                    condition = "input.seasonal_check == true",
                    numericInput("manual_P", "P (SAR):", value = 1, min = 0, max = 2),
                    numericInput("manual_D", "D (Diff. saisonnière):", value = 1, min = 0, max = 1),
                    numericInput("manual_Q", "Q (SMA):", value = 1, min = 0, max = 2),
                    numericInput("period", "Période saisonnière:", value = 12, min = 4, max = 12)
                  ),
                  hr(),
                  actionButton("run_manual", "Exécuter le modèle", 
                               class = "btn-primary btn-block")
                ),
                box(
                  title = "Résumé du modèle manuel",
                  status = "success",
                  solidHeader = TRUE,
                  width = 9,
                  verbatimTextOutput("manual_summary")
                )
              ),
              fluidRow(
                box(
                  title = "Prévisions du modèle manuel",
                  status = "info",
                  solidHeader = TRUE,
                  width = 12,
                  plotlyOutput("manual_forecast_plot", height = "400px")
                )
              )
      ),
      
      # ==================== TAB COMPARAISON ====================
      tabItem(tabName = "comparison",
              fluidRow(
                box(
                  title = "📊 Comparaison des modèles",
                  status = "primary",
                  solidHeader = TRUE,
                  width = 12,
                  DTOutput("comparison_table")
                )
              ),
              fluidRow(
                box(
                  title = "Graphique comparatif des critères",
                  status = "success",
                  solidHeader = TRUE,
                  width = 6,
                  plotlyOutput("criteria_plot")
                ),
                box(
                  title = "Meilleur modèle sélectionné",
                  status = "warning",
                  solidHeader = TRUE,
                  width = 6,
                  uiOutput("best_model_info")
                )
              )
      ),
      
      # ==================== TAB DIAGNOSTIC ====================
      tabItem(tabName = "diagnostic",
              fluidRow(
                box(
                  title = "🔍 Diagnostic des résidus",
                  status = "primary",
                  solidHeader = TRUE,
                  width = 12,
                  selectInput("diag_model", "Choisir un modèle:",
                              choices = c("Auto ARIMA", "Auto SARIMA"),
                              selected = "Auto SARIMA")
                )
              ),
              fluidRow(
                box(
                  title = "Résidus du modèle",
                  status = "warning",
                  solidHeader = TRUE,
                  width = 6,
                  plotOutput("residuals_plot_diag", height = "350px")
                ),
                box(
                  title = "ACF des résidus",
                  status = "info",
                  solidHeader = TRUE,
                  width = 6,
                  plotOutput("residuals_acf", height = "350px")
                )
              ),
              fluidRow(
                box(
                  title = "Test de Ljung-Box",
                  status = "danger",
                  solidHeader = TRUE,
                  width = 6,
                  verbatimTextOutput("ljung_box_test")
                ),
                box(
                  title = "Histogramme des résidus",
                  status = "success",
                  solidHeader = TRUE,
                  width = 6,
                  plotOutput("residuals_hist", height = "350px")
                )
              )
      ),
      
      # ==================== TAB PRÉVISIONS ====================
      tabItem(tabName = "forecast",
              fluidRow(
                box(
                  title = "🎯 Paramètres des prévisions",
                  status = "primary",
                  solidHeader = TRUE,
                  width = 3,
                  selectInput("forecast_model_select", "Modèle à utiliser:",
                              choices = c("Auto ARIMA", "Auto SARIMA"),
                              selected = "Auto SARIMA"),
                  sliderInput("forecast_h", "Horizon de prévision (mois):",
                              min = 1, max = 24, value = 12),
                  sliderInput("confidence_level", "Niveau de confiance (%):",
                              min = 80, max = 99, value = 95, step = 1),
                  hr(),
                  actionButton("generate_forecast_btn", "Générer les prévisions", 
                               class = "btn-primary btn-block")
                ),
                box(
                  title = "Prévisions",
                  status = "success",
                  solidHeader = TRUE,
                  width = 9,
                  plotlyOutput("forecast_plot_model", height = "450px")
                )
              ),
              fluidRow(
                box(
                  title = "Tableau des prévisions",
                  status = "info",
                  solidHeader = TRUE,
                  width = 12,
                  DTOutput("forecast_table_model")
                )
              )
      ),
      
      # ==================== TAB RÉSULTATS ====================
      tabItem(tabName = "results",
              fluidRow(
                box(
                  title = "📋 Résultats complets de la modélisation",
                  status = "primary",
                  solidHeader = TRUE,
                  width = 12,
                  div(
                    style = "padding: 20px;",
                    h4("Synthèse de la modélisation ARIMA/SARIMA", style = "color: #b8860b;"),
                    hr(),
                    
                    h5("🔹 Taille des ensembles:"),
                    p(paste("Train (80%):", train_size, "mois (1995-2013)")),
                    p(paste("Test (20%):", length(test), "mois (2014-2016)")),
                    
                    br(),
                    h5("🔹 Meilleur modèle:"),
                    uiOutput("final_best_model"),
                    
                    br(),
                    h5("🔹 Performances:"),
                    tableOutput("final_performances"),
                    
                    br(),
                    h5("🔹 Recommandations:"),
                    uiOutput("recommendations")
                  )
                )
              )
      )
    )
  )
)

# ============================================
# SERVEUR
# ============================================

server <- function(input, output, session) {
  
  # ===== STOCKAGE DES MODÈLES =====
  models <- reactiveValues(
    auto_arima = NULL,
    auto_sarima = NULL,
    manual = NULL
  )
  
  # ===== FONCTION POUR AFFICHER LES NOTIFICATIONS (CORRIGÉE) =====
  # Les types valides sont: "default", "message", "warning", "error"
  show_notif <- function(message, type = "default", duration = 3) {
    showNotification(message, type = type, duration = duration)
  }
  
  # ===== MODÈLE AUTO ARIMA =====
  observeEvent(input$run_auto_arima, {
    show_notif("Entraînement du modèle Auto ARIMA en cours...", type = "message", duration = 3)
    
    models$auto_arima <- tryCatch({
      auto.arima(train, 
                 seasonal = FALSE,
                 stepwise = TRUE,
                 approximation = TRUE,
                 trace = FALSE,
                 method = "ML")
    }, error = function(e) {
      show_notif(paste("Erreur:", e$message), type = "error", duration = 5)
      return(NULL)
    })
    
    if(!is.null(models$auto_arima)) {
      show_notif("Modèle Auto ARIMA entraîné avec succès !", type = "message", duration = 3)
    }
  })
  
  output$auto_arima_summary <- renderPrint({
    if(!is.null(models$auto_arima)) {
      cat("=== AUTO ARIMA ===\n\n")
      cat("Ordre:", paste(arimaorder(models$auto_arima), collapse = ","), "\n\n")
      summary(models$auto_arima)
    } else {
      cat("Cliquez sur 'Exécuter Auto ARIMA' pour entraîner le modèle")
    }
  })
  
  # ===== MODÈLE AUTO SARIMA =====
  observeEvent(input$run_auto_sarima, {
    show_notif("Entraînement du modèle Auto SARIMA en cours...", type = "message", duration = 3)
    
    models$auto_sarima <- tryCatch({
      auto.arima(train, 
                 seasonal = TRUE,
                 stepwise = TRUE,
                 approximation = TRUE,
                 trace = FALSE,
                 method = "ML")
    }, error = function(e) {
      show_notif(paste("Erreur:", e$message), type = "error", duration = 5)
      return(NULL)
    })
    
    if(!is.null(models$auto_sarima)) {
      show_notif("Modèle Auto SARIMA entraîné avec succès !", type = "message", duration = 3)
    }
  })
  
  output$auto_sarima_summary <- renderPrint({
    if(!is.null(models$auto_sarima)) {
      cat("=== AUTO SARIMA ===\n\n")
      cat("Ordre:", paste(arimaorder(models$auto_sarima)[1:3], collapse = ","), "\n")
      if(length(arimaorder(models$auto_sarima)) > 3) {
        cat("Saisonnier:", paste(arimaorder(models$auto_sarima)[4:6], collapse = ","), "\n")
      }
      cat("\n")
      summary(models$auto_sarima)
    } else {
      cat("Cliquez sur 'Exécuter Auto SARIMA' pour entraîner le modèle")
    }
  })
  
  # ===== MODÈLE MANUEL =====
  observeEvent(input$run_manual, {
    show_notif("Entraînement du modèle manuel en cours...", type = "message", duration = 3)
    
    # Validation des paramètres
    p <- input$manual_p
    d <- input$manual_d
    q <- input$manual_q
    
    # Utiliser la série différenciée si d=1
    if(d == 1) {
      train_data <- diff(train)
      train_data <- train_data[!is.na(train_data)]
      d_used <- 0
    } else {
      train_data <- train
      d_used <- 0
    }
    
    tryCatch({
      if(input$seasonal_check) {
        P <- input$manual_P
        D <- input$manual_D
        Q <- input$manual_Q
        
        model <- Arima(train_data, 
                       order = c(p, d_used, q),
                       seasonal = list(order = c(P, D, Q), period = input$period),
                       method = "ML",
                       include.constant = TRUE)
      } else {
        model <- Arima(train_data, 
                       order = c(p, d_used, q),
                       method = "ML",
                       include.constant = TRUE)
      }
      
      models$manual <- model
      show_notif("Modèle manuel entraîné avec succès !", type = "message", duration = 3)
      
    }, error = function(e) {
      show_notif(paste("Erreur:", e$message), type = "error", duration = 5)
      models$manual <- NULL
    })
  })
  
  output$manual_summary <- renderPrint({
    if(!is.null(models$manual)) {
      summary(models$manual)
    } else {
      cat("Configurez les paramètres et cliquez sur 'Exécuter le modèle'")
    }
  })
  
  output$manual_forecast_plot <- renderPlotly({
    if(!is.null(models$manual)) {
      tryCatch({
        fc <- forecast(models$manual, h = length(test))
        df <- data.frame(
          Index = 1:length(test),
          Reel = as.numeric(test),
          Prevision = as.numeric(fc$mean[1:length(test)])
        )
        
        p <- ggplot(df, aes(x = Index)) +
          geom_line(aes(y = Reel, color = "Réel"), size = 1) +
          geom_line(aes(y = Prevision, color = "Prévision"), size = 1, linetype = "dashed") +
          labs(title = "Prévisions du modèle manuel", x = "Index", y = "Prix (USD/once)") +
          scale_color_manual(values = c("Réel" = "black", "Prévision" = "red")) +
          theme_minimal()
        
        ggplotly(p)
      }, error = function(e) {
        plotly_empty() %>% layout(title = "Erreur: impossible de générer les prévisions")
      })
    }
  })
  
  # ===== COMPARAISON DES MODÈLES =====
  comparison_results <- reactive({
    req(!is.null(models$auto_arima), !is.null(models$auto_sarima))
    
    model_list <- list(
      "Auto ARIMA" = models$auto_arima,
      "Auto SARIMA" = models$auto_sarima
    )
    
    if(!is.null(models$manual)) {
      model_list[["Manuel"]] <- models$manual
    }
    
    results <- data.frame()
    
    for(name in names(model_list)) {
      model <- model_list[[name]]
      if(!is.null(model)) {
        tryCatch({
          fc <- forecast(model, h = length(test))
          pred <- as.numeric(fc$mean)
          actual <- as.numeric(test)
          
          min_len <- min(length(pred), length(actual))
          pred <- pred[1:min_len]
          actual <- actual[1:min_len]
          
          mae <- mean(abs(pred - actual), na.rm = TRUE)
          rmse <- sqrt(mean((pred - actual)^2, na.rm = TRUE))
          mape <- mean(abs((actual - pred)/actual), na.rm = TRUE) * 100
          
          aicc_val <- tryCatch(AICc(model), error = function(e) NA)
          bic_val <- tryCatch(BIC(model), error = function(e) NA)
          
          results <- rbind(results, data.frame(
            Modèle = name,
            AICc = round(aicc_val, 2),
            BIC = round(bic_val, 2),
            MAE = round(mae, 2),
            RMSE = round(rmse, 2),
            MAPE = round(mape, 2)
          ))
        }, error = function(e) {
          # Skip this model
        })
      }
    }
    
    if(nrow(results) > 0) {
      results <- results[order(results$MAE), ]
    }
    return(results)
  })
  
  output$comparison_table <- renderDT({
    results <- comparison_results()
    if(nrow(results) > 0) {
      datatable(results,
                options = list(pageLength = 10, dom = 't'),
                rownames = FALSE)
    } else {
      datatable(data.frame(Message = "Entraînez d'abord les modèles"))
    }
  })
  
  output$criteria_plot <- renderPlotly({
    results <- comparison_results()
    if(nrow(results) > 0) {
      df_long <- results %>%
        select(Modèle, MAE, RMSE) %>%
        pivot_longer(cols = c(MAE, RMSE), names_to = "Critère", values_to = "Valeur")
      
      p <- ggplot(df_long, aes(x = Modèle, y = Valeur, fill = Critère)) +
        geom_bar(stat = "identity", position = position_dodge()) +
        labs(title = "Comparaison MAE et RMSE", x = "Modèle", y = "Erreur") +
        theme_minimal()
      
      ggplotly(p)
    } else {
      plotly_empty() %>% layout(title = "Aucun modèle disponible")
    }
  })
  
  output$best_model_info <- renderUI({
    results <- comparison_results()
    if(nrow(results) > 0) {
      best <- results[1, ]
      div(
        style = "background-color: #d4edda; padding: 15px; border-radius: 10px;",
        h4("🏆 Meilleur modèle:", best$Modèle),
        p(strong("MAE sur test:"), best$MAE),
        p(strong("RMSE sur test:"), best$RMSE),
        p(strong("MAPE sur test:"), paste0(best$MAPE, "%"))
      )
    } else {
      div("Aucun modèle entraîné pour le moment")
    }
  })
  
  # ===== DIAGNOSTIC =====
  selected_model <- reactive({
    if(input$diag_model == "Auto ARIMA") {
      return(models$auto_arima)
    } else {
      return(models$auto_sarima)
    }
  })
  
  output$residuals_plot_diag <- renderPlot({
    model <- selected_model()
    if(!is.null(model)) {
      resid <- tryCatch(residuals(model), error = function(e) NULL)
      if(!is.null(resid) && length(resid) > 0) {
        plot(resid, main = paste("Résidus -", input$diag_model), 
             ylab = "Résidus", xlab = "Temps", col = "darkblue", type = "l")
        abline(h = 0, col = "red", lty = 2)
      }
    }
  })
  
  output$residuals_acf <- renderPlot({
    model <- selected_model()
    if(!is.null(model)) {
      resid <- tryCatch(na.omit(residuals(model)), error = function(e) NULL)
      if(!is.null(resid) && length(resid) > 1) {
        acf(resid, main = paste("ACF des résidus -", input$diag_model), 
            lag.max = min(24, length(resid)-1), col = "darkblue")
      }
    }
  })
  
  output$ljung_box_test <- renderPrint({
    model <- selected_model()
    if(!is.null(model)) {
      resid <- tryCatch(na.omit(residuals(model)), error = function(e) NULL)
      if(!is.null(resid) && length(resid) > 20) {
        test <- Box.test(resid, type = "Ljung-Box", lag = min(20, length(resid)-1))
        cat("=== Test de Ljung-Box ===\n\n")
        cat("H0: Les résidus sont indépendants (bruit blanc)\n")
        cat("H1: Les résidus sont corrélés\n\n")
        cat(sprintf("Statistique X-squared: %.4f\n", test$statistic))
        cat(sprintf("Degrés de liberté: %d\n", test$parameter))
        cat(sprintf("p-value: %.4f\n", test$p.value))
        cat("\nConclusion:\n")
        if(test$p.value > 0.05) {
          cat("✅ On ne rejette pas H0 -> Les résidus sont indépendants")
        } else {
          cat("❌ On rejette H0 -> Les résidus sont corrélés")
        }
      } else {
        cat("Pas assez de résidus pour le test (nécessite au moins 20 observations)")
      }
    }
  })
  
  output$residuals_hist <- renderPlot({
    model <- selected_model()
    if(!is.null(model)) {
      resid <- tryCatch(na.omit(residuals(model)), error = function(e) NULL)
      if(!is.null(resid) && length(resid) > 0) {
        hist(resid, main = paste("Histogramme des résidus -", input$diag_model),
             xlab = "Résidus", col = "steelblue", border = "white", freq = FALSE)
        lines(density(resid, na.rm = TRUE), col = "red", lwd = 2)
      }
    }
  })
  
  # ===== PRÉVISIONS =====
  forecast_model_selected <- reactive({
    if(input$forecast_model_select == "Auto ARIMA") {
      return(models$auto_arima)
    } else {
      return(models$auto_sarima)
    }
  })
  
  forecast_results <- eventReactive(input$generate_forecast_btn, {
    model <- forecast_model_selected()
    if(!is.null(model)) {
      level <- input$confidence_level
      fc <- tryCatch({
        forecast(model, h = input$forecast_h, level = level)
      }, error = function(e) {
        show_notif(paste("Erreur de prévision:", e$message), type = "error", duration = 5)
        return(NULL)
      })
      return(fc)
    }
    return(NULL)
  })
  
  output$forecast_plot_model <- renderPlotly({
    fc <- forecast_results()
    if(!is.null(fc)) {
      p <- autoplot(fc) +
        labs(title = paste("Prévisions -", input$forecast_model_select),
             x = "Temps", y = "Prix (USD/once)") +
        theme_minimal()
      ggplotly(p)
    }
  })
  
  output$forecast_table_model <- renderDT({
    fc <- forecast_results()
    if(!is.null(fc)) {
      df <- data.frame(
        Mois = 1:input$forecast_h,
        Prévision = round(as.numeric(fc$mean), 2)
      )
      if(!is.null(fc$lower) && !is.null(fc$upper)) {
        df$Borne_inf <- round(fc$lower[,1], 2)
        df$Borne_sup <- round(fc$upper[,1], 2)
      }
      datatable(df, options = list(pageLength = 12, dom = 't'), rownames = FALSE)
    }
  })
  
  # ===== TAB RÉSULTATS =====
  output$final_best_model <- renderUI({
    results <- comparison_results()
    if(nrow(results) > 0) {
      best <- results[1, ]
      div(
        style = "background-color: #d4edda; padding: 10px; border-radius: 5px;",
        h3(best$Modèle, style = "color: green;"),
        p(paste("MAE:", best$MAE, "| RMSE:", best$RMSE, "| MAPE:", best$MAPE, "%"))
      )
    } else {
      div("Entraînez d'abord les modèles")
    }
  })
  
  output$final_performances <- renderTable({
    results <- comparison_results()
    if(nrow(results) > 0) {
      best <- results[1, ]
      data.frame(
        Critère = c("MAE", "RMSE", "MAPE"),
        Valeur = c(best$MAE, best$RMSE, best$MAPE)
      )
    }
  })
  
  output$recommendations <- renderUI({
    results <- comparison_results()
    if(nrow(results) > 0) {
      best_name <- results[1, "Modèle"]
      
      if(grepl("SARIMA", best_name)) {
        tags$ul(
          tags$li("✅ Le modèle SARIMA est recommandé car il capture la saisonnalité annuelle"),
          tags$li("✅ Différenciation d=1 pour éliminer la tendance"),
          tags$li("📈 Utiliser ce modèle pour les prévisions à moyen terme")
        )
      } else {
        tags$ul(
          tags$li("⚠️ Le modèle ARIMA est plus simple mais peut être moins précis"),
          tags$li("📊 Envisager d'utiliser SARIMA pour capturer la saisonnalité"),
          tags$li("🎯 Utiliser pour des prévisions à court terme")
        )
      }
    }
  })
  
  # Initialisation automatique au démarrage
  observe({
    if(is.null(models$auto_arima)) {
      models$auto_arima <- auto.arima(train, seasonal = FALSE, stepwise = TRUE, approximation = TRUE)
    }
    if(is.null(models$auto_sarima)) {
      models$auto_sarima <- auto.arima(train, seasonal = TRUE, stepwise = TRUE, approximation = TRUE)
    }
  })
}

# ============================================
# LANCEMENT DE L'APPLICATION
# ============================================

shinyApp(ui = ui, server = server)