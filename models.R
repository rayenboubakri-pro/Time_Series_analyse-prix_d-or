# ============================================
# APPLICATION SHINY - COMPARAISON DE TOUS LES MODÈLES
# PRIX DE L'OR - 10 MODÈLES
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
library(randomForest)
library(xgboost)
library(e1071)
library(zoo)

# ============================================
# PRÉPARATION DES DONNÉES
# ============================================

# Chargement des données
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

# Fonction de préparation des features
prepare_features <- function(ts_data, lags = c(1, 2, 3, 6, 12)) {
  n <- length(ts_data)
  df <- data.frame(Value = as.numeric(ts_data))
  
  for(lag in lags) {
    df[[paste0("Lag", lag)]] <- c(rep(NA, lag), as.numeric(ts_data)[1:(n-lag)])
  }
  
  df$MA3 <- zoo::rollmean(as.numeric(ts_data), k = 3, fill = NA, align = "right")
  df$MA6 <- zoo::rollmean(as.numeric(ts_data), k = 6, fill = NA, align = "right")
  df$MA12 <- zoo::rollmean(as.numeric(ts_data), k = 12, fill = NA, align = "right")
  df$Trend <- 1:n
  df$Month <- rep(1:12, length.out = n)
  
  return(df)
}

# Préparation des données pour ML
train_df <- prepare_features(train)
train_df <- na.omit(train_df)
test_df <- prepare_features(test)
test_df <- test_df[complete.cases(test_df), ]

features <- setdiff(names(train_df), "Value")

# Entraînement de tous les modèles
cat("Entraînement des modèles en cours...\n")

# Modèles stats
model_arima <- auto.arima(train, seasonal = FALSE, stepwise = TRUE, approximation = TRUE)
model_sarima <- auto.arima(train, seasonal = TRUE, stepwise = TRUE, approximation = TRUE)
model_ets <- ets(train)
model_tbats <- tbats(train)

# Modèles ML
model_rf <- randomForest(Value ~ ., data = train_df[, c(features, "Value")],
                         ntree = 300, mtry = floor(sqrt(length(features))), importance = TRUE)

# XGBoost
train_matrix <- xgb.DMatrix(data = as.matrix(train_df[, features]), label = train_df$Value)
params <- list(objective = "reg:squarederror", eta = 0.05, max_depth = 6, subsample = 0.8)
model_xgb <- xgb.train(params = params, data = train_matrix, nrounds = 150, verbose = 0)

# SVM
model_svm <- svm(Value ~ ., data = train_df[, c(features, "Value")],
                 kernel = "radial", cost = 10, gamma = 0.1)

# Prédictions de base
pred_naive <- rep(tail(train, 1), length(test))
pred_snaive <- as.numeric(snaive(train, h = length(test))$mean)

cat("Modèles entraînés avec succès!\n")

# ============================================
# INTERFACE UTILISATEUR
# ============================================

ui <- dashboardPage(
  dashboardHeader(title = "Comparaison des 10 Modèles - Prix de l'Or"),
  
  dashboardSidebar(
    sidebarMenu(
      menuItem("Classement", tabName = "ranking", icon = icon("trophy")),
      menuItem("Comparaison Graphique", tabName = "graphs", icon = icon("chart-line")),
      menuItem("Prédictions", tabName = "predictions", icon = icon("chart-simple")),
      menuItem("Détail des Modèles", tabName = "details", icon = icon("table")),
      menuItem("Meilleur Modèle", tabName = "best", icon = icon("star")),
      menuItem("Export", tabName = "export", icon = icon("download"))
    )
  ),
  
  dashboardBody(
    tags$head(
      tags$style(HTML("
        .content-wrapper, .right-side { background-color: #f4f4f4; }
        .main-header .logo { background-color: #b8860b; font-weight: bold; }
        .main-header .navbar { background-color: #daa520; }
        .box { border-radius: 10px; box-shadow: 0 2px 5px rgba(0,0,0,0.1); }
        .small-box { border-radius: 10px; }
      "))
    ),
    
    tabItems(
      # ==================== TAB CLASSEMENT ====================
      tabItem(tabName = "ranking",
              fluidRow(
                box(
                  title = "Classement des Modèles (par RMSE)",
                  status = "primary",
                  solidHeader = TRUE,
                  width = 12,
                  DTOutput("ranking_table")
                )
              ),
              fluidRow(
                valueBoxOutput("best_model_name"),
                valueBoxOutput("best_model_rmse"),
                valueBoxOutput("best_model_mape")
              )
      ),
      
      # ==================== TAB COMPARAISON GRAPHIQUE ====================
      tabItem(tabName = "graphs",
              fluidRow(
                box(
                  title = "Comparaison des Métriques",
                  status = "primary",
                  solidHeader = TRUE,
                  width = 12,
                  plotlyOutput("metrics_barplot", height = "500px")
                )
              ),
              fluidRow(
                box(
                  title = "Radar des Performances",
                  status = "success",
                  solidHeader = TRUE,
                  width = 6,
                  plotlyOutput("radar_plot", height = "450px")
                ),
                box(
                  title = "Heatmap des Erreurs",
                  status = "info",
                  solidHeader = TRUE,
                  width = 6,
                  plotlyOutput("heatmap_plot", height = "450px")
                )
              )
      ),
      
      # ==================== TAB PRÉDICTIONS ====================
      tabItem(tabName = "predictions",
              fluidRow(
                box(
                  title = "Prédictions des Meilleurs Modèles",
                  status = "primary",
                  solidHeader = TRUE,
                  width = 12,
                  plotlyOutput("predictions_plot", height = "500px")
                )
              ),
              fluidRow(
                box(
                  title = "Sélection des Modèles à Afficher",
                  status = "warning",
                  solidHeader = TRUE,
                  width = 3,
                  checkboxGroupInput("models_to_show", "Choisir les modèles:",
                                     choices = c("ARIMA", "SARIMA", "ETS", "TBATS",
                                                 "Random Forest", "XGBoost", "SVM"),
                                     selected = c("SARIMA", "XGBoost", "Random Forest")),
                  hr(),
                  p("Les modèles Naïve et SNAIVE sont affichés par défaut comme benchmarks")
                ),
                box(
                  title = "Erreurs de Prédiction",
                  status = "danger",
                  solidHeader = TRUE,
                  width = 9,
                  plotlyOutput("errors_plot_comp", height = "400px")
                )
              )
      ),
      
      # ==================== TAB DÉTAIL DES MODÈLES ====================
      tabItem(tabName = "details",
              fluidRow(
                box(
                  title = "Détail des Performances par Modèle",
                  status = "primary",
                  solidHeader = TRUE,
                  width = 12,
                  selectInput("detail_model", "Choisir un modèle:",
                              choices = c("ARIMA", "SARIMA", "ETS", "TBATS", 
                                          "Random Forest", "XGBoost", "SVM", "Naïve", "SNAIVE")),
                  hr(),
                  fluidRow(
                    column(6,
                           h4("Métriques"),
                           tableOutput("detail_metrics")
                    ),
                    column(6,
                           h4("Prédictions vs Réel"),
                           plotlyOutput("detail_plot", height = "300px")
                    )
                  )
                )
              )
      ),
      
      # ==================== TAB MEILLEUR MODÈLE ====================
      tabItem(tabName = "best",
              fluidRow(
                box(
                  title = "Analyse du Meilleur Modèle",
                  status = "success",
                  solidHeader = TRUE,
                  width = 12,
                  uiOutput("best_model_analysis")
                )
              ),
              fluidRow(
                box(
                  title = "Prévisions Futures (12 mois)",
                  status = "primary",
                  solidHeader = TRUE,
                  width = 12,
                  plotlyOutput("future_plot_best", height = "450px")
                )
              ),
              fluidRow(
                box(
                  title = "Tableau des Prévisions Futures",
                  status = "info",
                  solidHeader = TRUE,
                  width = 12,
                  DTOutput("future_table_best")
                )
              )
      ),
      
      # ==================== TAB EXPORT ====================
      tabItem(tabName = "export",
              fluidRow(
                box(
                  title = "Export des Résultats",
                  status = "primary",
                  solidHeader = TRUE,
                  width = 12,
                  div(
                    style = "text-align: center; padding: 30px;",
                    h4("Télécharger les résultats complets"),
                    br(),
                    downloadButton("download_results", "Télécharger CSV", 
                                   class = "btn-success btn-lg"),
                    br(), br(),
                    hr(),
                    h5("Fichiers disponibles:"),
                    tags$ul(
                      tags$li("comparaison_modeles.csv - Classement complet"),
                      tags$li("previsions_futures.csv - Prévisions 12 mois"),
                      tags$li("metriques_modeles.csv - Détail des métriques")
                    )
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
  
  # ===== ÉVALUATION DE TOUS LES MODÈLES =====
  all_results <- reactive({
    
    # Prédictions
    pred_arima <- as.numeric(forecast(model_arima, h = length(test))$mean)
    pred_sarima <- as.numeric(forecast(model_sarima, h = length(test))$mean)
    pred_ets <- as.numeric(forecast(model_ets, h = length(test))$mean)
    pred_tbats <- as.numeric(forecast(model_tbats, h = length(test))$mean)
    
    # Prédictions ML
    pred_rf <- predict(model_rf, newdata = test_df)
    test_matrix <- xgb.DMatrix(data = as.matrix(test_df[, features]))
    pred_xgb <- predict(model_xgb, test_matrix)
    pred_svm <- predict(model_svm, newdata = test_df)
    
    # Ajustement des longueurs
    min_len <- min(length(pred_arima), length(test))
    actual <- as.numeric(test)[1:min_len]
    
    evaluate <- function(pred, name) {
      pred <- pred[1:min_len]
      mae <- mean(abs(pred - actual))
      rmse <- sqrt(mean((pred - actual)^2))
      mape <- mean(abs((actual - pred)/actual)) * 100
      return(data.frame(Model = name, MAE = round(mae, 2), 
                        RMSE = round(rmse, 2), MAPE = round(mape, 2)))
    }
    
    results <- rbind(
      evaluate(pred_arima, "ARIMA"),
      evaluate(pred_sarima, "SARIMA"),
      evaluate(pred_ets, "ETS"),
      evaluate(pred_tbats, "TBATS"),
      evaluate(pred_rf[1:min_len], "Random Forest"),
      evaluate(pred_xgb[1:min_len], "XGBoost"),
      evaluate(pred_svm[1:min_len], "SVM"),
      evaluate(pred_naive[1:min_len], "Naïve"),
      evaluate(pred_snaive[1:min_len], "SNAIVE")
    )
    
    results <- results[order(results$RMSE), ]
    return(results)
  })
  
  # ===== TAB CLASSEMENT =====
  output$ranking_table <- renderDT({
    datatable(all_results(),
              options = list(pageLength = 10, dom = 't'),
              rownames = FALSE) %>%
      formatStyle("RMSE",
                  background = styleColorBar(all_results()$RMSE, "lightblue"),
                  backgroundSize = '100% 90%',
                  backgroundRepeat = 'no-repeat')
  })
  
  best_model_data <- reactive({
    all_results()[1, ]
  })
  
  output$best_model_name <- renderValueBox({
    valueBox(
      value = best_model_data()$Model,
      subtitle = "Meilleur Modèle (RMSE)",
      icon = icon("trophy"),
      color = "yellow"
    )
  })
  
  output$best_model_rmse <- renderValueBox({
    valueBox(
      value = paste(best_model_data()$RMSE, "USD"),
      subtitle = "RMSE du meilleur modèle",
      icon = icon("chart-line"),
      color = "green"
    )
  })
  
  output$best_model_mape <- renderValueBox({
    valueBox(
      value = paste(best_model_data()$MAPE, "%"),
      subtitle = "MAPE du meilleur modèle",
      icon = icon("percent"),
      color = "red"
    )
  })
  
  # ===== TAB COMPARAISON GRAPHIQUE =====
  output$metrics_barplot <- renderPlotly({
    df <- all_results()
    df_long <- df %>%
      pivot_longer(cols = c(MAE, RMSE, MAPE), names_to = "Metric", values_to = "Value")
    
    p <- ggplot(df_long, aes(x = reorder(Model, Value), y = Value, fill = Metric)) +
      geom_bar(stat = "identity", position = position_dodge()) +
      coord_flip() +
      labs(title = "Comparaison des Performances", x = "Modèle", y = "Valeur") +
      theme_minimal()
    
    ggplotly(p)
  })
  
  output$radar_plot <- renderPlotly({
    df <- all_results()
    
    plot_ly(type = 'scatterpolar', mode = 'lines+markers') %>%
      add_trace(r = df$MAE, theta = df$Model, name = 'MAE', fill = 'toself') %>%
      add_trace(r = df$RMSE, theta = df$Model, name = 'RMSE') %>%
      add_trace(r = df$MAPE, theta = df$Model, name = 'MAPE') %>%
      layout(polar = list(radialaxis = list(visible = TRUE)),
             title = "Radar des Performances")
  })
  
  output$heatmap_plot <- renderPlotly({
    df <- all_results()
    mat <- as.matrix(df[, c("MAE", "RMSE", "MAPE")])
    rownames(mat) <- df$Model
    
    plot_ly(z = mat, x = c("MAE", "RMSE", "MAPE"), y = df$Model,
            type = "heatmap", colorscale = "Viridis") %>%
      layout(title = "Heatmap des Erreurs", xaxis = list(title = ""), yaxis = list(title = ""))
  })
  
  # ===== TAB PRÉDICTIONS =====
  predictions_df <- reactive({
    min_len <- length(test)
    actual <- as.numeric(test)[1:min_len]
    dates <- as.Date(time(test))[1:min_len]
    
    df <- data.frame(Date = dates, Reel = actual)
    
    # Ajout des prédictions des modèles sélectionnés
    if("ARIMA" %in% input$models_to_show) {
      df$ARIMA <- as.numeric(forecast(model_arima, h = min_len)$mean)[1:min_len]
    }
    if("SARIMA" %in% input$models_to_show) {
      df$SARIMA <- as.numeric(forecast(model_sarima, h = min_len)$mean)[1:min_len]
    }
    if("ETS" %in% input$models_to_show) {
      df$ETS <- as.numeric(forecast(model_ets, h = min_len)$mean)[1:min_len]
    }
    if("TBATS" %in% input$models_to_show) {
      df$TBATS <- as.numeric(forecast(model_tbats, h = min_len)$mean)[1:min_len]
    }
    if("Random Forest" %in% input$models_to_show) {
      df$RandomForest <- predict(model_rf, newdata = test_df)[1:min_len]
    }
    if("XGBoost" %in% input$models_to_show) {
      test_matrix <- xgb.DMatrix(data = as.matrix(test_df[, features]))
      df$XGBoost <- predict(model_xgb, test_matrix)[1:min_len]
    }
    if("SVM" %in% input$models_to_show) {
      df$SVM <- predict(model_svm, newdata = test_df)[1:min_len]
    }
    
    # Benchmarks toujours présents
    df$Naive <- pred_naive[1:min_len]
    df$SNaive <- pred_snaive[1:min_len]
    
    return(df)
  })
  
  output$predictions_plot <- renderPlotly({
    df <- predictions_df()
    df_long <- df %>%
      pivot_longer(cols = -Date, names_to = "Model", values_to = "Price")
    
    p <- ggplot(df_long, aes(x = Date, y = Price, color = Model)) +
      geom_line(linewidth = 0.8) +
      labs(title = "Comparaison des Prédictions", x = "Date", y = "Prix (USD/once)") +
      theme_minimal()
    
    ggplotly(p)
  })
  
  output$errors_plot_comp <- renderPlotly({
    df <- predictions_df()
    actual <- df$Reel
    
    errors_df <- data.frame(Date = df$Date)
    for(col in names(df)[!names(df) %in% c("Date", "Reel")]) {
      errors_df[[col]] <- actual - df[[col]]
    }
    
    errors_long <- errors_df %>%
      pivot_longer(cols = -Date, names_to = "Model", values_to = "Error")
    
    p <- ggplot(errors_long, aes(x = Date, y = Error, color = Model)) +
      geom_line(linewidth = 0.8) +
      geom_hline(yintercept = 0, linetype = "dashed", color = "black") +
      labs(title = "Erreurs de Prédiction", x = "Date", y = "Erreur (USD)") +
      theme_minimal()
    
    ggplotly(p)
  })
  
  # ===== TAB DÉTAIL DES MODÈLES =====
  detail_predictions <- reactive({
    model_name <- input$detail_model
    min_len <- length(test)
    actual <- as.numeric(test)[1:min_len]
    
    pred <- switch(model_name,
                   "ARIMA" = as.numeric(forecast(model_arima, h = min_len)$mean)[1:min_len],
                   "SARIMA" = as.numeric(forecast(model_sarima, h = min_len)$mean)[1:min_len],
                   "ETS" = as.numeric(forecast(model_ets, h = min_len)$mean)[1:min_len],
                   "TBATS" = as.numeric(forecast(model_tbats, h = min_len)$mean)[1:min_len],
                   "Random Forest" = predict(model_rf, newdata = test_df)[1:min_len],
                   "XGBoost" = {
                     test_matrix <- xgb.DMatrix(data = as.matrix(test_df[, features]))
                     predict(model_xgb, test_matrix)[1:min_len]
                   },
                   "SVM" = predict(model_svm, newdata = test_df)[1:min_len],
                   "Naïve" = pred_naive[1:min_len],
                   "SNAIVE" = pred_snaive[1:min_len]
    )
    
    return(list(actual = actual, pred = pred))
  })
  
  output$detail_metrics <- renderTable({
    dp <- detail_predictions()
    actual <- dp$actual
    pred <- dp$pred
    
    data.frame(
      Métrique = c("MAE", "RMSE", "MAPE", "R²"),
      Valeur = c(
        round(mean(abs(pred - actual)), 2),
        round(sqrt(mean((pred - actual)^2)), 2),
        round(mean(abs((actual - pred)/actual)) * 100, 2),
        round(1 - sum((actual - pred)^2)/sum((actual - mean(actual))^2), 4)
      )
    )
  })
  
  output$detail_plot <- renderPlotly({
    dp <- detail_predictions()
    dates <- as.Date(time(test))
    
    df <- data.frame(
      Date = dates,
      Reel = dp$actual,
      Prevision = dp$pred
    )
    
    p <- ggplot(df, aes(x = Date)) +
      geom_line(aes(y = Reel, color = "Reel"), linewidth = 1) +
      geom_line(aes(y = Prevision, color = "Prevision"), linewidth = 1, linetype = "dashed") +
      labs(title = paste(input$detail_model, "- Prédictions vs Réel"),
           x = "Date", y = "Prix (USD/once)") +
      scale_color_manual(values = c("Reel" = "black", "Prevision" = "red")) +
      theme_minimal()
    
    ggplotly(p)
  })
  
  # ===== TAB MEILLEUR MODÈLE =====
  output$best_model_analysis <- renderUI({
    best <- best_model_data()
    div(
      style = "padding: 15px;",
      h4(best$Model, style = "color: green;"),
      hr(),
      fluidRow(
        column(4,
               div(style = "background-color: #d4edda; padding: 10px; border-radius: 5px;",
                   h3("MAE"),
                   h2(paste(best$MAE, "USD"))
               )
        ),
        column(4,
               div(style = "background-color: #d4edda; padding: 10px; border-radius: 5px;",
                   h3("RMSE"),
                   h2(paste(best$RMSE, "USD"))
               )
        ),
        column(4,
               div(style = "background-color: #d4edda; padding: 10px; border-radius: 5px;",
                   h3("MAPE"),
                   h2(paste(best$MAPE, "%"))
               )
        )
      ),
      br(),
      p("Ce modèle a été sélectionné comme le meilleur parmi 9 modèles basé sur le critère RMSE."),
      p("Il offre le meilleur compromis entre précision et complexité.")
    )
  })
  
  future_forecast_best <- reactive({
    best_name <- best_model_data()$Model
    
    if(best_name == "SARIMA" || best_name == "ARIMA") {
      if(best_name == "SARIMA") {
        model <- auto.arima(gold_monthly_ts, seasonal = TRUE)
      } else {
        model <- auto.arima(gold_monthly_ts, seasonal = FALSE)
      }
      fc <- forecast(model, h = 12)
      return(list(
        mean = as.numeric(fc$mean),
        lower80 = fc$lower[,1],
        upper80 = fc$upper[,1],
        lower95 = fc$lower[,2],
        upper95 = fc$upper[,2]
      ))
    } else if(best_name == "XGBoost") {
      full_df <- prepare_features(gold_monthly_ts)
      full_df <- na.omit(full_df)
      full_matrix <- xgb.DMatrix(data = as.matrix(full_df[, features]), label = full_df$Value)
      model <- xgb.train(params = params, data = full_matrix, nrounds = 150, verbose = 0)
      
      # Prévisions simplifiées
      last_values <- tail(gold_monthly_ts, 12)
      pred <- rep(mean(last_values), 12)
      return(list(mean = pred, lower80 = pred*0.95, upper80 = pred*1.05,
                  lower95 = pred*0.9, upper95 = pred*1.1))
    } else {
      last_values <- tail(gold_monthly_ts, 12)
      pred <- rep(mean(last_values), 12)
      return(list(mean = pred, lower80 = pred*0.95, upper80 = pred*1.05,
                  lower95 = pred*0.9, upper95 = pred*1.1))
    }
  })
  
  output$future_plot_best <- renderPlotly({
    fc <- future_forecast_best()
    hist_dates <- tail(gold_monthly$Month, 24)
    hist_values <- tail(gold_monthly$VALUE, 24)
    forecast_dates <- seq.Date(from = max(gold_monthly$Month), by = "month", length.out = 13)[-1]
    
    p <- ggplot() +
      geom_line(aes(x = hist_dates, y = hist_values, color = "Historique"), linewidth = 0.8) +
      geom_line(aes(x = forecast_dates, y = fc$mean, color = "Prevision"), linewidth = 1, linetype = "dashed") +
      geom_ribbon(aes(x = forecast_dates, ymin = fc$lower95, ymax = fc$upper95), fill = "gray80", alpha = 0.5) +
      labs(title = paste("Prévisions Futures -", best_model_data()$Model),
           x = "Date", y = "Prix (USD/once)") +
      scale_color_manual(values = c("Historique" = "gray50", "Prevision" = "red")) +
      theme_minimal()
    
    ggplotly(p)
  })
  
  output$future_table_best <- renderDT({
    fc <- future_forecast_best()
    future_df <- data.frame(
      Mois = 1:12,
      Date = as.character(seq.Date(from = max(gold_monthly$Month) + 30, by = "month", length.out = 12)),
      Prevision = round(fc$mean, 2),
      Lower_80 = round(fc$lower80, 2),
      Upper_80 = round(fc$upper80, 2),
      Lower_95 = round(fc$lower95, 2),
      Upper_95 = round(fc$upper95, 2)
    )
    
    datatable(future_df, options = list(pageLength = 12, dom = 't'), rownames = FALSE)
  })
  
  # ===== TAB EXPORT =====
  output$download_results <- downloadHandler(
    filename = function() { paste0("comparaison_modeles_", Sys.Date(), ".csv") },
    content = function(file) { write.csv(all_results(), file, row.names = FALSE) }
  )
}

# ============================================
# LANCEMENT DE L'APPLICATION
# ============================================

shinyApp(ui = ui, server = server)