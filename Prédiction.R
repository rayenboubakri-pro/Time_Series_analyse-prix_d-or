# ============================================
# APPLICATION SHINY - PRÉDICTIONS ET ÉVALUATION
# VERSION COMPLÈTE CORRIGÉE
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

# Entraînement des modèles
auto_arima <- auto.arima(train, seasonal = FALSE, stepwise = TRUE, approximation = TRUE)
auto_sarima <- auto.arima(train, seasonal = TRUE, stepwise = TRUE, approximation = TRUE)
arima_111 <- Arima(train, order = c(1, 1, 1))
sarima_111 <- Arima(train, order = c(1, 1, 1), seasonal = list(order = c(1, 1, 1), period = 12))

# Sélection du meilleur modèle
models_list <- list(
  "ARIMA(1,1,1)" = arima_111,
  "Auto ARIMA" = auto_arima,
  "SARIMA(1,1,1)(1,1,1)[12]" = sarima_111,
  "Auto SARIMA" = auto_sarima
)

get_aic <- function(model) {
  tryCatch({
    return(AIC(model))
  }, error = function(e) {
    return(Inf)
  })
}

aic_values <- sapply(models_list, get_aic)
best_model_name <- names(which.min(aic_values))
best_model <- models_list[[best_model_name]]

# ============================================
# INTERFACE UTILISATEUR (UI)
# ============================================

ui <- dashboardPage(
  dashboardHeader(title = "Previsions et Evaluation - Prix de l'Or"),
  
  dashboardSidebar(
    sidebarMenu(
      menuItem("Previsions", tabName = "forecast", icon = icon("chart-line")),
      menuItem("Comparaison", tabName = "comparison", icon = icon("chart-simple")),
      menuItem("Intervalles", tabName = "intervals", icon = icon("percent")),
      menuItem("Previsions Futures", tabName = "future", icon = icon("calendar-alt")),
      menuItem("Metriques", tabName = "metrics", icon = icon("table")),
      menuItem("Rapport", tabName = "report", icon = icon("file-alt"))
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
      # ==================== TAB PREVISIONS ====================
      tabItem(tabName = "forecast",
              fluidRow(
                box(
                  title = "Previsions du Meilleur Modele",
                  status = "primary",
                  solidHeader = TRUE,
                  width = 12,
                  div(
                    style = "text-align: center;",
                    h4(paste("Meilleur modele:", best_model_name))
                  )
                )
              ),
              fluidRow(
                box(
                  title = "Visualisation des Previsions",
                  status = "success",
                  solidHeader = TRUE,
                  width = 12,
                  plotlyOutput("best_forecast_plot", height = "500px")
                )
              ),
              fluidRow(
                valueBoxOutput("best_mae"),
                valueBoxOutput("best_rmse"),
                valueBoxOutput("best_mape")
              )
      ),
      
      # ==================== TAB COMPARAISON ====================
      tabItem(tabName = "comparison",
              fluidRow(
                box(
                  title = "Comparaison des Previsions",
                  status = "primary",
                  solidHeader = TRUE,
                  width = 12,
                  plotlyOutput("comparison_plot", height = "500px")
                )
              ),
              fluidRow(
                box(
                  title = "Detail des Previsions",
                  status = "info",
                  solidHeader = TRUE,
                  width = 12,
                  DTOutput("comparison_table")
                )
              )
      ),
      
      # ==================== TAB INTERVALLES ====================
      tabItem(tabName = "intervals",
              fluidRow(
                box(
                  title = "Intervalles de Confiance (80% et 95%)",
                  status = "primary",
                  solidHeader = TRUE,
                  width = 12,
                  plotlyOutput("confidence_plot", height = "500px")
                )
              ),
              fluidRow(
                box(
                  title = "Tableau des Intervalles",
                  status = "success",
                  solidHeader = TRUE,
                  width = 12,
                  DTOutput("confidence_table")
                )
              )
      ),
      
      # ==================== TAB PREVISIONS FUTURES ====================
      tabItem(tabName = "future",
              fluidRow(
                box(
                  title = "Previsions Futures (12 mois)",
                  status = "primary",
                  solidHeader = TRUE,
                  width = 12,
                  plotlyOutput("future_plot", height = "500px")
                )
              ),
              fluidRow(
                box(
                  title = "Detail des Previsions Futures",
                  status = "success",
                  solidHeader = TRUE,
                  width = 12,
                  DTOutput("future_table")
                )
              ),
              fluidRow(
                box(
                  title = "Telechargement",
                  status = "info",
                  solidHeader = TRUE,
                  width = 12,
                  downloadButton("download_future", "Telecharger les previsions (CSV)", 
                                 class = "btn-success")
                )
              )
      ),
      
      # ==================== TAB METRIQUES ====================
      tabItem(tabName = "metrics",
              fluidRow(
                box(
                  title = "Metriques d'Evaluation",
                  status = "primary",
                  solidHeader = TRUE,
                  width = 12,
                  DTOutput("metrics_table")
                )
              ),
              fluidRow(
                box(
                  title = "Erreurs de Prevision",
                  status = "warning",
                  solidHeader = TRUE,
                  width = 6,
                  plotlyOutput("errors_plot", height = "400px")
                ),
                box(
                  title = "Distribution des Erreurs",
                  status = "info",
                  solidHeader = TRUE,
                  width = 6,
                  plotlyOutput("error_distribution", height = "400px")
                )
              )
      ),
      
      # ==================== TAB RAPPORT ====================
      tabItem(tabName = "report",
              fluidRow(
                box(
                  title = "Rapport d'Evaluation",
                  status = "primary",
                  solidHeader = TRUE,
                  width = 12,
                  div(
                    style = "padding: 20px;",
                    h3("Rapport des Previsions", style = "color: #b8860b;"),
                    hr(),
                    h4("Resume general"),
                    verbatimTextOutput("report_summary"),
                    br(),
                    h4("Performances du meilleur modele"),
                    verbatimTextOutput("report_metrics"),
                    br(),
                    h4("Conclusion"),
                    verbatimTextOutput("report_conclusion")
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
  
  # ===== PREDICTIONS =====
  h <- length(test)
  
  # Previsions avec le meilleur modele
  forecast_best <- reactive({
    tryCatch({
      forecast(best_model, h = h)
    }, error = function(e) {
      return(NULL)
    })
  })
  
  # Previsions avec Auto ARIMA
  forecast_auto <- reactive({
    tryCatch({
      forecast(auto_arima, h = h)
    }, error = function(e) {
      return(NULL)
    })
  })
  
  # Previsions avec Auto SARIMA
  forecast_sarima <- reactive({
    tryCatch({
      forecast(auto_sarima, h = h)
    }, error = function(e) {
      return(NULL)
    })
  })
  
  # ===== FONCTION POUR CREER LES DATAFRAMES DE PREVISIONS =====
  create_forecast_df <- function(fc, test_data, dates) {
    if(is.null(fc)) return(NULL)
    
    df <- data.frame(
      Date = dates,
      Reel = as.numeric(test_data),
      Prevision = as.numeric(fc$mean)
    )
    
    if(!is.null(fc$lower) && ncol(fc$lower) >= 2) {
      df$Lower80 <- fc$lower[,1]
      df$Upper80 <- fc$upper[,1]
      df$Lower95 <- fc$lower[,2]
      df$Upper95 <- fc$upper[,2]
    }
    
    return(df)
  }
  
  # ===== TAB PREVISIONS =====
  output$best_forecast_plot <- renderPlotly({
    fc <- forecast_best()
    if(!is.null(fc)) {
      # Données historiques
      hist_dates <- gold_monthly$Month
      hist_values <- gold_monthly$VALUE
      
      # Prévisions
      fc_mean <- as.numeric(fc$mean)
      forecast_dates <- seq.Date(from = max(hist_dates), by = "month", length.out = length(fc_mean) + 1)[-1]
      
      p <- ggplot() +
        geom_line(aes(x = hist_dates, y = hist_values, color = "Historique"), linewidth = 0.8) +
        geom_line(aes(x = forecast_dates, y = fc_mean, color = "Prevision"), linewidth = 1, linetype = "dashed") +
        labs(title = paste("Previsions -", best_model_name),
             x = "Date", y = "Prix (USD/once)") +
        scale_color_manual(values = c("Historique" = "gray50", "Prevision" = "red")) +
        theme_minimal()
      
      ggplotly(p)
    } else {
      plotly_empty() %>% layout(title = "Aucune prevision disponible")
    }
  })
  
  # Metriques du meilleur modele
  best_metrics <- reactive({
    fc <- forecast_best()
    if(!is.null(fc)) {
      pred <- as.numeric(fc$mean)
      actual <- as.numeric(test)
      
      list(
        MAE = round(mean(abs(pred - actual)), 2),
        RMSE = round(sqrt(mean((pred - actual)^2)), 2),
        MAPE = round(mean(abs((actual - pred) / actual)) * 100, 2)
      )
    } else {
      list(MAE = NA, RMSE = NA, MAPE = NA)
    }
  })
  
  output$best_mae <- renderValueBox({
    metrics <- best_metrics()
    valueBox(
      value = paste(metrics$MAE, "USD"),
      subtitle = "MAE",
      icon = icon("chart-line"),
      color = "yellow"
    )
  })
  
  output$best_rmse <- renderValueBox({
    metrics <- best_metrics()
    valueBox(
      value = paste(metrics$RMSE, "USD"),
      subtitle = "RMSE",
      icon = icon("chart-line"),
      color = "red"
    )
  })
  
  output$best_mape <- renderValueBox({
    metrics <- best_metrics()
    valueBox(
      value = paste(metrics$MAPE, "%"),
      subtitle = "MAPE",
      icon = icon("percent"),
      color = "green"
    )
  })
  
  # ===== TAB COMPARAISON =====
  output$comparison_plot <- renderPlotly({
    fc_best <- forecast_best()
    fc_auto <- forecast_auto()
    fc_sarima <- forecast_sarima()
    
    if(!is.null(fc_best) && !is.null(fc_auto) && !is.null(fc_sarima)) {
      test_dates <- as.Date(time(test))
      
      forecast_df <- data.frame(
        Date = test_dates,
        Reel = as.numeric(test),
        Best = as.numeric(fc_best$mean),
        Auto_ARIMA = as.numeric(fc_auto$mean),
        Auto_SARIMA = as.numeric(fc_sarima$mean)
      )
      
      p <- ggplot(forecast_df, aes(x = Date)) +
        geom_line(aes(y = Reel, color = "Reel"), linewidth = 1) +
        geom_line(aes(y = Best, color = best_model_name), linewidth = 1, linetype = "dashed") +
        geom_line(aes(y = Auto_ARIMA, color = "Auto ARIMA"), linewidth = 1, linetype = "dashed") +
        geom_line(aes(y = Auto_SARIMA, color = "Auto SARIMA"), linewidth = 1, linetype = "dashed") +
        labs(title = "Comparaison des Previsions",
             x = "Date", y = "Prix (USD/once)") +
        scale_color_manual(values = c("Reel" = "black", 
                                      best_model_name = "red", 
                                      "Auto ARIMA" = "blue", 
                                      "Auto SARIMA" = "green")) +
        theme_minimal()
      
      ggplotly(p)
    }
  })
  
  output$comparison_table <- renderDT({
    fc_best <- forecast_best()
    fc_auto <- forecast_auto()
    fc_sarima <- forecast_sarima()
    
    if(!is.null(fc_best) && !is.null(fc_auto) && !is.null(fc_sarima)) {
      test_dates <- as.character(as.Date(time(test)))
      
      forecast_df <- data.frame(
        Mois = 1:h,
        Date = test_dates,
        Reel = round(as.numeric(test), 2),
        Best = round(as.numeric(fc_best$mean), 2),
        Auto_ARIMA = round(as.numeric(fc_auto$mean), 2),
        Auto_SARIMA = round(as.numeric(fc_sarima$mean), 2)
      )
      
      datatable(forecast_df, 
                options = list(pageLength = 10, scrollX = TRUE),
                rownames = FALSE)
    }
  })
  
  # ===== TAB INTERVALLES =====
  output$confidence_plot <- renderPlotly({
    fc <- forecast_best()
    
    if(!is.null(fc)) {
      test_dates <- as.Date(time(test))
      
      conf_intervals <- data.frame(
        Date = test_dates,
        Lower80 = fc$lower[,1],
        Lower95 = fc$lower[,2],
        Upper80 = fc$upper[,1],
        Upper95 = fc$upper[,2],
        Forecast = as.numeric(fc$mean),
        Actual = as.numeric(test)
      )
      
      p <- ggplot(conf_intervals, aes(x = Date)) +
        geom_ribbon(aes(ymin = Lower95, ymax = Upper95), fill = "gray80", alpha = 0.5) +
        geom_ribbon(aes(ymin = Lower80, ymax = Upper80), fill = "gray60", alpha = 0.5) +
        geom_line(aes(y = Forecast, color = "Prevision"), linewidth = 1) +
        geom_line(aes(y = Actual, color = "Reel"), linewidth = 1) +
        labs(title = "Previsions avec Intervalles de Confiance",
             x = "Date", y = "Prix (USD/once)") +
        scale_color_manual(values = c("Prevision" = "red", "Reel" = "black")) +
        theme_minimal()
      
      ggplotly(p)
    }
  })
  
  output$confidence_table <- renderDT({
    fc <- forecast_best()
    
    if(!is.null(fc)) {
      test_dates <- as.character(as.Date(time(test)))
      
      conf_intervals <- data.frame(
        Mois = 1:h,
        Date = test_dates,
        Prevision = round(as.numeric(fc$mean), 2),
        Lower_80 = round(fc$lower[,1], 2),
        Upper_80 = round(fc$upper[,1], 2),
        Lower_95 = round(fc$lower[,2], 2),
        Upper_95 = round(fc$upper[,2], 2),
        Reel = round(as.numeric(test), 2)
      )
      
      datatable(conf_intervals, 
                options = list(pageLength = 10, scrollX = TRUE),
                rownames = FALSE)
    }
  })
  
  # ===== TAB PREVISIONS FUTURES =====
  future_forecast <- reactive({
    tryCatch({
      forecast(best_model, h = 12)
    }, error = function(e) {
      return(NULL)
    })
  })
  
  output$future_plot <- renderPlotly({
    fc <- future_forecast()
    
    if(!is.null(fc)) {
      # Données historiques (dernières 24 mois)
      n_hist <- min(24, length(gold_monthly$VALUE))
      hist_dates <- tail(gold_monthly$Month, n_hist)
      hist_values <- tail(gold_monthly$VALUE, n_hist)
      
      # Prévisions
      fc_mean <- as.numeric(fc$mean)
      forecast_dates <- seq.Date(from = max(gold_monthly$Month), by = "month", length.out = 13)[-1]
      
      p <- ggplot() +
        geom_line(aes(x = hist_dates, y = hist_values, color = "Historique"), linewidth = 0.8) +
        geom_line(aes(x = forecast_dates, y = fc_mean, color = "Prevision"), linewidth = 1, linetype = "dashed") +
        geom_ribbon(aes(x = forecast_dates, ymin = fc$lower[,2], ymax = fc$upper[,2]), 
                    fill = "gray80", alpha = 0.5) +
        labs(title = "Previsions du Prix de l'Or pour les 12 Prochains Mois",
             x = "Date", y = "Prix (USD/once)") +
        scale_color_manual(values = c("Historique" = "gray50", "Prevision" = "red")) +
        theme_minimal()
      
      ggplotly(p)
    }
  })
  
  output$future_table <- renderDT({
    fc <- future_forecast()
    
    if(!is.null(fc)) {
      future_df <- data.frame(
        Mois = 1:12,
        Prevision = round(as.numeric(fc$mean), 2),
        Lower_80 = round(fc$lower[,1], 2),
        Upper_80 = round(fc$upper[,1], 2),
        Lower_95 = round(fc$lower[,2], 2),
        Upper_95 = round(fc$upper[,2], 2)
      )
      
      datatable(future_df, 
                options = list(pageLength = 12, dom = 't'),
                rownames = FALSE)
    }
  })
  
  output$download_future <- downloadHandler(
    filename = function() {
      paste0("previsions_or_", Sys.Date(), ".csv")
    },
    content = function(file) {
      fc <- future_forecast()
      if(!is.null(fc)) {
        future_df <- data.frame(
          Mois = 1:12,
          Date = as.character(seq.Date(from = max(gold_data$DATE) + 30, by = "month", length.out = 12)),
          Prevision = round(as.numeric(fc$mean), 2),
          Lower_80 = round(fc$lower[,1], 2),
          Upper_80 = round(fc$upper[,1], 2),
          Lower_95 = round(fc$lower[,2], 2),
          Upper_95 = round(fc$upper[,2], 2)
        )
        write.csv(future_df, file, row.names = FALSE)
      }
    }
  )
  
  # ===== TAB METRIQUES =====
  all_metrics <- reactive({
    evaluate_forecast <- function(forecast_obj, actual, model_name) {
      if(is.null(forecast_obj)) return(NULL)
      
      pred <- as.numeric(forecast_obj$mean)
      actual <- as.numeric(actual)
      
      data.frame(
        Modele = model_name,
        MAE = round(mean(abs(pred - actual)), 2),
        RMSE = round(sqrt(mean((pred - actual)^2)), 2),
        MAPE = round(mean(abs((actual - pred) / actual)) * 100, 2)
      )
    }
    
    results <- data.frame()
    
    best_res <- evaluate_forecast(forecast_best(), test, best_model_name)
    auto_res <- evaluate_forecast(forecast_auto(), test, "Auto ARIMA")
    sarima_res <- evaluate_forecast(forecast_sarima(), test, "Auto SARIMA")
    
    if(!is.null(best_res)) results <- rbind(results, best_res)
    if(!is.null(auto_res)) results <- rbind(results, auto_res)
    if(!is.null(sarima_res)) results <- rbind(results, sarima_res)
    
    return(results)
  })
  
  output$metrics_table <- renderDT({
    results <- all_metrics()
    if(nrow(results) > 0) {
      datatable(results,
                options = list(pageLength = 10, dom = 't'),
                rownames = FALSE)
    }
  })
  
  output$errors_plot <- renderPlotly({
    fc <- forecast_best()
    
    if(!is.null(fc)) {
      errors <- as.numeric(test) - as.numeric(fc$mean)
      
      df <- data.frame(
        Mois = 1:length(errors),
        Erreur = errors
      )
      
      p <- ggplot(df, aes(x = Mois, y = Erreur)) +
        geom_bar(stat = "identity", fill = "steelblue", alpha = 0.7) +
        geom_hline(yintercept = 0, color = "red", linetype = "dashed") +
        labs(title = "Erreurs de Prevision", x = "Mois", y = "Erreur (USD)") +
        theme_minimal()
      
      ggplotly(p)
    }
  })
  
  output$error_distribution <- renderPlotly({
    fc <- forecast_best()
    
    if(!is.null(fc)) {
      errors <- as.numeric(test) - as.numeric(fc$mean)
      
      p <- ggplot(data.frame(Erreur = errors), aes(x = Erreur)) +
        geom_histogram(aes(y = after_stat(density)), bins = 15, 
                       fill = "steelblue", alpha = 0.7, color = "white") +
        geom_density(color = "red", linewidth = 1) +
        labs(title = "Distribution des Erreurs", x = "Erreur (USD)", y = "Densite") +
        theme_minimal()
      
      ggplotly(p)
    }
  })
  
  # ===== TAB RAPPORT =====
  output$report_summary <- renderPrint({
    cat("Periode d'entraînement: 1995 a 2013\n")
    cat(paste("Periode de test:", format(start(test), "%Y"), "a", format(end(test), "%Y"), "\n"))
    cat(paste("Meilleur modele:", best_model_name, "\n"))
    cat(paste("Horizon de prevision:", length(test), "mois\n"))
  })
  
  output$report_metrics <- renderPrint({
    metrics <- best_metrics()
    if(!is.na(metrics$MAE)) {
      cat(paste("MAE (Mean Absolute Error):", metrics$MAE, "USD\n"))
      cat(paste("RMSE (Root Mean Square Error):", metrics$RMSE, "USD\n"))
      cat(paste("MAPE (Mean Absolute Percentage Error):", metrics$MAPE, "%\n"))
    } else {
      cat("Metriques non disponibles\n")
    }
  })
  
  output$report_conclusion <- renderPrint({
    cat("Les previsions indiquent une tendance a moyen terme,\n")
    cat("avec une incertitude croissante dans le temps.\n\n")
    cat("Recommandations:\n")
    cat("1. Utiliser le modele selectionne pour les previsions a court terme\n")
    cat("2. Mettre a jour les previsions mensuellement\n")
    cat("3. Combiner avec d'autres indicateurs economiques\n")
  })
}

# ============================================
# LANCEMENT DE L'APPLICATION
# ============================================

shinyApp(ui = ui, server = server)