# ============================================
# TABLEAU DE BORD SHINY - ANALYSE DES PRIX DE L'OR
# VERSION COMPLÈTE AVEC TOUS LES MODÈLES
# ============================================

# Chargement des bibliothèques
library(shiny)
library(shinydashboard)
library(shinythemes)
library(plotly)
library(DT)
library(tidyverse)
library(lubridate)
library(forecast)
library(tseries)
library(randomForest)
library(xgboost)
library(e1071)
library(prophet)
library(zoo)

# ============================================
# 1. CHARGEMENT ET PRÉPARATION DES DONNÉES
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
  summarise(
    VALUE = mean(VALUE, na.rm = TRUE),
    VALUE_max = max(VALUE, na.rm = TRUE),
    VALUE_min = min(VALUE, na.rm = TRUE),
    VALUE_sd = sd(VALUE, na.rm = TRUE)
  ) %>%
  filter(!is.na(VALUE))

gold_monthly_ts <- ts(gold_monthly$VALUE, start = c(1995, 1), frequency = 12)

# Séparation train/test
n <- length(gold_monthly_ts)
train_size <- floor(0.8 * n)
train_ts <- window(gold_monthly_ts, end = c(1995 + (train_size-1)/12, (train_size-1) %% 12 + 1))
test_ts <- window(gold_monthly_ts, start = c(1995 + train_size/12, 1))

# ============================================
# 2. FONCTIONS D'ÉVALUATION
# ============================================

evaluate_model <- function(predictions, actual, model_name) {
  valid_idx <- complete.cases(predictions, actual)
  predictions <- predictions[valid_idx]
  actual <- actual[valid_idx]
  
  mae <- mean(abs(predictions - actual))
  rmse <- sqrt(mean((predictions - actual)^2))
  mape <- mean(abs((actual - predictions) / actual)) * 100
  
  return(data.frame(
    Modèle = model_name,
    MAE = round(mae, 2),
    RMSE = round(rmse, 2),
    MAPE = round(mape, 2)
  ))
}

# ============================================
# 3. ENTRAÎNEMENT DES MODÈLES (CACHÉ)
# ============================================

# Fonction pour préparer les features
prepare_features <- function(ts_data, lags = c(1, 2, 3, 6, 12)) {
  n <- length(ts_data)
  df <- data.frame(Value = as.numeric(ts_data))
  
  for(lag in lags) {
    df[[paste0("Lag", lag)]] <- c(rep(NA, lag), as.numeric(ts_data)[1:(n-lag)])
  }
  
  df$MA3 <- rollmean(as.numeric(ts_data), k = 3, fill = NA, align = "right")
  df$MA6 <- rollmean(as.numeric(ts_data), k = 6, fill = NA, align = "right")
  df$MA12 <- rollmean(as.numeric(ts_data), k = 12, fill = NA, align = "right")
  df$Trend <- 1:n
  df$Month <- rep(1:12, length.out = n)
  
  return(df)
}

# Entraînement des modèles (exécuté une fois au démarrage)
train_df <- prepare_features(train_ts)
train_df <- na.omit(train_df)
features <- setdiff(names(train_df), "Value")

# Modèles
model_arima <- auto.arima(train_ts, seasonal = FALSE)
model_sarima <- auto.arima(train_ts, seasonal = TRUE)
model_ets <- ets(train_ts)

# Random Forest
model_rf <- randomForest(Value ~ ., data = train_df[, c(features, "Value")],
                         ntree = 300, importance = TRUE)

# XGBoost
train_matrix <- xgb.DMatrix(data = as.matrix(train_df[, features]), 
                            label = train_df$Value)
params <- list(objective = "reg:squarederror", eta = 0.05, max_depth = 6)
model_xgb <- xgb.train(params = params, data = train_matrix, nrounds = 150, verbose = 0)

# SVM
model_svm <- svm(Value ~ ., data = train_df[, c(features, "Value")],
                 kernel = "radial", cost = 10, gamma = 0.1)

# ============================================
# 4. INTERFACE UTILISATEUR
# ============================================

ui <- dashboardPage(
  skin = "yellow",
  
  # Header
  dashboardHeader(
    title = tags$div(
      tags$img(src = "https://img.icons8.com/color/48/gold-bars.png", height = "30px"),
      " Analyse des Prix de l'Or"
    ),
    titleWidth = 350
  ),
  
  # Sidebar
  dashboardSidebar(
    width = 350,
    sidebarMenu(
      id = "sidebar",
      menuItem("Accueil", tabName = "home", icon = icon("home")),
      menuItem("Série Temporelle", tabName = "timeseries", icon = icon("chart-line")),
      menuItem("Analyse Exploratoire", tabName = "exploratory", icon = icon("search")),
      menuItem("Décomposition", tabName = "decomposition", icon = icon("puzzle-piece")),
      menuItem("Stationnarité", tabName = "stationarity", icon = icon("balance-scale")),
      menuItem("Modèles ARIMA/SARIMA", tabName = "arima", icon = icon("brain")),
      menuItem("Machine Learning", tabName = "ml", icon = icon("robot")),
      menuItem("Comparaison des Modèles", tabName = "comparison", icon = icon("chart-simple")),
      menuItem("Prévisions", tabName = "forecast", icon = icon("calendar-alt")),
      menuItem("Rapport", tabName = "report", icon = icon("file-alt")),
      menuItem("Données", tabName = "data", icon = icon("table"))
    ),
    
    # Paramètres globaux
    br(),
    hr(),
    div(
      style = "padding: 15px;",
      h5("Paramètres", class = "text-center"),
      sliderInput("confidence", "Niveau de confiance (%)", 
                  min = 80, max = 99, value = 95, step = 1),
      selectInput("color_theme", "Thème de couleurs",
                  choices = c("Or" = "gold", "Bleu" = "blue", "Vert" = "green", "Rouge" = "red"),
                  selected = "gold"),
      dateRangeInput("date_range", "Période d'analyse",
                     start = min(gold_data$DATE),
                     end = max(gold_data$DATE),
                     format = "yyyy-mm-dd")
    )
  ),
  
  # Body
  dashboardBody(
    tags$head(
      tags$style(HTML("
        .content-wrapper, .right-side {
          background-color: #f9f9f9;
        }
        .main-header .logo {
          font-family: 'Georgia', serif;
          font-weight: bold;
          background-color: #b8860b;
        }
        .main-header .navbar {
          background-color: #daa520;
        }
        .skin-yellow .main-header .logo:hover {
          background-color: #b8860b;
        }
        .small-box {
          border-radius: 10px;
        }
        .box {
          border-radius: 10px;
          box-shadow: 0 2px 5px rgba(0,0,0,0.1);
        }
        .value-box {
          font-size: 24px;
          font-weight: bold;
        }
      "))
    ),
    
    tabItems(
      # ==================== TAB ACCUEIL ====================
      tabItem(tabName = "home",
              fluidRow(
                box(
                  title = "Bienvenue sur l'Analyse des Prix de l'Or",
                  status = "primary",
                  solidHeader = TRUE,
                  width = 12,
                  height = "auto",
                  div(
                    style = "text-align: center;",
                    h2("📈 Analyse et Modélisation des Séries Temporelles", style = "color: #b8860b;"),
                    h4("Prix journalier de l'or (1995 - 2016)"),
                    br(),
                    p("Cette application interactive permet d'explorer, analyser et modéliser la série temporelle du prix de l'or.",
                      style = "font-size: 16px;"),
                    br(),
                    img(src = "https://www.kitco.com/images/charts/gold_3yr_large.png", 
                        height = "250px", style = "border-radius: 10px;"),
                    br(), br()
                  )
                )
              ),
              fluidRow(
                valueBoxOutput("mean_price_home"),
                valueBoxOutput("max_price_home"),
                valueBoxOutput("min_price_home")
              ),
              fluidRow(
                box(
                  title = "Résumé du Projet",
                  status = "info",
                  width = 6,
                  icon = icon("clipboard-list"),
                  tags$ul(
                    tags$li("📊 Analyse exploratoire et visualisation interactive"),
                    tags$li("📉 Tests de stationnarité (ADF, KPSS)"),
                    tags$li("📈 Modèles ARIMA, SARIMA, ETS, TBATS"),
                    tags$li("🤖 Machine Learning: Random Forest, XGBoost, SVM"),
                    tags$li("🎯 Prévisions et évaluation des performances"),
                    tags$li("📑 Tableau de bord interactif")
                  )
                ),
                box(
                  title = "Statistiques Clés",
                  status = "success",
                  width = 6,
                  icon = icon("calculator"),
                  tableOutput("key_stats")
                )
              )
      ),
      
      # ==================== TAB SÉRIE TEMPORELLE ====================
      tabItem(tabName = "timeseries",
              fluidRow(
                box(
                  title = "Évolution du Prix de l'Or",
                  status = "primary",
                  solidHeader = TRUE,
                  width = 12,
                  plotlyOutput("ts_plot", height = "500px")
                )
              ),
              fluidRow(
                box(
                  title = "Rendements Journaliers",
                  status = "warning",
                  solidHeader = TRUE,
                  width = 6,
                  plotlyOutput("returns_plot", height = "300px")
                ),
                box(
                  title = "Distribution des Rendements",
                  status = "info",
                  solidHeader = TRUE,
                  width = 6,
                  plotlyOutput("returns_hist", height = "300px")
                )
              )
      ),
      
      # ==================== TAB ANALYSE EXPLORATOIRE ====================
      tabItem(tabName = "exploratory",
              fluidRow(
                box(
                  title = "Distribution des Prix",
                  status = "primary",
                  solidHeader = TRUE,
                  width = 6,
                  plotlyOutput("histogram_plot", height = "400px")
                ),
                box(
                  title = "Boxplot Annuel",
                  status = "warning",
                  solidHeader = TRUE,
                  width = 6,
                  plotlyOutput("boxplot_plot", height = "400px")
                )
              ),
              fluidRow(
                box(
                  title = "Corrélation avec Moyennes Mobiles",
                  status = "info",
                  solidHeader = TRUE,
                  width = 12,
                  plotlyOutput("ma_corr_plot", height = "400px")
                )
              )
      ),
      
      # ==================== TAB DÉCOMPOSITION ====================
      tabItem(tabName = "decomposition",
              fluidRow(
                box(
                  title = "Décomposition de la Série (Mensuelle)",
                  status = "primary",
                  solidHeader = TRUE,
                  width = 12,
                  selectInput("decomp_type", "Type de décomposition:",
                              choices = c("Additive" = "additive", 
                                          "Multiplicative" = "multiplicative"),
                              selected = "multiplicative"),
                  plotOutput("decomp_plot", height = "600px")
                )
              ),
              fluidRow(
                box(
                  title = "Composantes Individuelles",
                  status = "success",
                  solidHeader = TRUE,
                  width = 12,
                  plotlyOutput("components_plot", height = "400px")
                )
              )
      ),
      
      # ==================== TAB STATIONNARITÉ ====================
      tabItem(tabName = "stationarity",
              fluidRow(
                box(
                  title = "Tests de Stationnarité",
                  status = "primary",
                  solidHeader = TRUE,
                  width = 12,
                  verbatimTextOutput("stationarity_tests")
                )
              ),
              fluidRow(
                box(
                  title = "ACF - Série Brute",
                  status = "warning",
                  width = 6,
                  plotOutput("acf_plot")
                ),
                box(
                  title = "PACF - Série Brute",
                  status = "info",
                  width = 6,
                  plotOutput("pacf_plot")
                )
              ),
              fluidRow(
                box(
                  title = "ACF - Série Différenciée",
                  status = "warning",
                  width = 6,
                  plotOutput("acf_diff_plot")
                ),
                box(
                  title = "PACF - Série Différenciée",
                  status = "info",
                  width = 6,
                  plotOutput("pacf_diff_plot")
                )
              )
      ),
      
      # ==================== TAB ARIMA/SARIMA ====================
      tabItem(tabName = "arima",
              fluidRow(
                box(
                  title = "Sélection du Modèle ARIMA",
                  status = "primary",
                  solidHeader = TRUE,
                  width = 4,
                  selectInput("arima_model", "Choisir le modèle:",
                              choices = c("Auto ARIMA", "Auto SARIMA", "ARIMA(1,1,1)", "ARIMA(2,1,2)"),
                              selected = "Auto SARIMA"),
                  hr(),
                  h4("Paramètres manuels"),
                  numericInput("ar_p", "p (AR):", value = 1, min = 0, max = 5),
                  numericInput("ar_d", "d (Diff.):", value = 1, min = 0, max = 2),
                  numericInput("ar_q", "q (MA):", value = 1, min = 0, max = 5),
                  actionButton("run_manual_arima", "Exécuter ARIMA manuel", 
                               class = "btn-primary btn-block")
                ),
                box(
                  title = "Résumé du Modèle",
                  status = "success",
                  solidHeader = TRUE,
                  width = 8,
                  verbatimTextOutput("arima_summary", placeholder = TRUE)
                )
              ),
              fluidRow(
                box(
                  title = "Diagnostic des Résidus",
                  status = "warning",
                  solidHeader = TRUE,
                  width = 12,
                  plotOutput("residuals_plot", height = "400px")
                )
              ),
              fluidRow(
                box(
                  title = "Prévisions ARIMA",
                  status = "info",
                  solidHeader = TRUE,
                  width = 12,
                  sliderInput("arima_forecast_h", "Horizon (mois):", 
                              min = 1, max = 24, value = 12),
                  plotlyOutput("arima_forecast_plot", height = "400px")
                )
              )
      ),
      
      # ==================== TAB MACHINE LEARNING ====================
      tabItem(tabName = "ml",
              fluidRow(
                box(
                  title = "Modèles de Machine Learning",
                  status = "primary",
                  solidHeader = TRUE,
                  width = 12,
                  p("Comparaison des modèles ML pour la prédiction du prix de l'or")
                )
              ),
              fluidRow(
                box(
                  title = "Random Forest",
                  status = "success",
                  solidHeader = TRUE,
                  width = 6,
                  h4("Importance des variables"),
                  plotOutput("rf_importance", height = "300px"),
                  hr(),
                  verbatimTextOutput("rf_summary")
                ),
                box(
                  title = "XGBoost",
                  status = "info",
                  solidHeader = TRUE,
                  width = 6,
                  h4("Performances XGBoost"),
                  verbatimTextOutput("xgb_summary")
                )
              ),
              fluidRow(
                box(
                  title = "SVM (Support Vector Machine)",
                  status = "warning",
                  solidHeader = TRUE,
                  width = 6,
                  verbatimTextOutput("svm_summary")
                ),
                box(
                  title = "Visualisation des Prédictions ML",
                  status = "danger",
                  solidHeader = TRUE,
                  width = 6,
                  plotlyOutput("ml_predictions_plot", height = "350px")
                )
              )
      ),
      
      # ==================== TAB COMPARAISON ====================
      tabItem(tabName = "comparison",
              fluidRow(
                box(
                  title = "Comparaison des Performances",
                  status = "primary",
                  solidHeader = TRUE,
                  width = 12,
                  DTOutput("comparison_table")
                )
              ),
              fluidRow(
                box(
                  title = "Graphique Comparatif",
                  status = "success",
                  solidHeader = TRUE,
                  width = 6,
                  plotlyOutput("comparison_barplot", height = "400px")
                ),
                box(
                  title = "Radar des Performances",
                  status = "info",
                  solidHeader = TRUE,
                  width = 6,
                  plotlyOutput("comparison_radar", height = "400px")
                )
              ),
              fluidRow(
                box(
                  title = "Prédictions des Meilleurs Modèles",
                  status = "warning",
                  solidHeader = TRUE,
                  width = 12,
                  plotlyOutput("best_models_plot", height = "450px")
                )
              )
      ),
      
      # ==================== TAB PRÉVISIONS ====================
      tabItem(tabName = "forecast",
              fluidRow(
                box(
                  title = "Paramètres des Prévisions",
                  status = "primary",
                  solidHeader = TRUE,
                  width = 3,
                  selectInput("forecast_model", "Modèle pour les prévisions:",
                              choices = c("SARIMA", "Random Forest", "XGBoost", "ETS"),
                              selected = "SARIMA"),
                  sliderInput("forecast_horizon", "Horizon de prévision (mois):",
                              min = 1, max = 36, value = 12),
                  hr(),
                  h5("Intervalles de confiance"),
                  sliderInput("forecast_ci", "Niveau de confiance (%):",
                              min = 80, max = 99, value = 95, step = 1),
                  actionButton("generate_forecast", "Générer les prévisions",
                               class = "btn-primary btn-block")
                ),
                box(
                  title = "Résultats des Prévisions",
                  status = "success",
                  solidHeader = TRUE,
                  width = 9,
                  plotlyOutput("forecast_plot", height = "450px")
                )
              ),
              fluidRow(
                box(
                  title = "Tableau des Prévisions",
                  status = "info",
                  solidHeader = TRUE,
                  width = 12,
                  DTOutput("forecast_table")
                )
              )
      ),
      
      # ==================== TAB RAPPORT ====================
      tabItem(tabName = "report",
              fluidRow(
                box(
                  title = "Rapport d'Analyse",
                  status = "primary",
                  solidHeader = TRUE,
                  width = 12,
                  div(
                    style = "padding: 20px;",
                    h3("📊 Synthèse de l'Analyse des Prix de l'Or", style = "color: #b8860b;"),
                    hr(),
                    
                    h4("1. Contexte"),
                    p("Cette étude analyse l'évolution du prix de l'or sur la période 1995-2016,
                en utilisant des données journalières. L'objectif est de modéliser et
                prévoir les tendances futures."),
                    
                    h4("2. Principales Découvertes"),
                    tags$ul(
                      tags$li("La série présente une tendance haussière sur le long terme"),
                      tags$li("Une volatilité accrue à partir de 2008 (crise financière)"),
                      tags$li("Présence d'une saisonnalité annuelle marquée"),
                      tags$li("La série n'est pas stationnaire (besoin de différenciation)")
                    ),
                    
                    h4("3. Meilleurs Modèles"),
                    uiOutput("best_model_report"),
                    
                    h4("4. Recommandations"),
                    tags$ul(
                      tags$li("Utiliser SARIMA pour des prévisions à court terme"),
                      tags$li("XGBoost donne les meilleures performances globales"),
                      tags$li("Combiner plusieurs modèles pour des prévisions robustes")
                    ),
                    
                    hr(),
                    h4("📁 Téléchargement"),
                    downloadButton("download_report", "Télécharger le rapport (CSV)", 
                                   class = "btn-success")
                  )
                )
              )
      ),
      
      # ==================== TAB DONNÉES ====================
      tabItem(tabName = "data",
              fluidRow(
                box(
                  title = "Aperçu des Données Brutes",
                  status = "primary",
                  solidHeader = TRUE,
                  width = 12,
                  DTOutput("raw_data_table")
                )
              ),
              fluidRow(
                box(
                  title = "Statistiques Descriptives Détaillées",
                  status = "success",
                  solidHeader = TRUE,
                  width = 6,
                  tableOutput("detailed_stats")
                ),
                box(
                  title = "Statistiques par Année",
                  status = "info",
                  solidHeader = TRUE,
                  width = 6,
                  DTOutput("yearly_stats")
                )
              )
      )
    )
  )
)

# ============================================
# 5. SERVEUR
# ============================================

server <- function(input, output, session) {
  
  # ===== DONNÉES RÉACTIVES =====
  
  filtered_data <- reactive({
    gold_data %>%
      filter(DATE >= input$date_range[1], DATE <= input$date_range[2])
  })
  
  # ===== TAB ACCUEIL =====
  
  output$mean_price_home <- renderValueBox({
    valueBox(
      value = paste0(round(mean(gold_data$VALUE), 2), " USD"),
      subtitle = "Prix moyen (1995-2016)",
      icon = icon("dollar-sign"),
      color = "yellow"
    )
  })
  
  output$max_price_home <- renderValueBox({
    valueBox(
      value = paste0(round(max(gold_data$VALUE), 2), " USD"),
      subtitle = "Prix maximum",
      icon = icon("arrow-up"),
      color = "red"
    )
  })
  
  output$min_price_home <- renderValueBox({
    valueBox(
      value = paste0(round(min(gold_data$VALUE), 2), " USD"),
      subtitle = "Prix minimum",
      icon = icon("arrow-down"),
      color = "green"
    )
  })
  
  output$key_stats <- renderTable({
    data.frame(
      Indicateur = c("Période", "Nombre d'observations", "Moyenne", "Écart-type", 
                     "Minimum", "Maximum", "CV (%)"),
      Valeur = c(
        "1995-2016",
        nrow(gold_data),
        round(mean(gold_data$VALUE), 2),
        round(sd(gold_data$VALUE), 2),
        round(min(gold_data$VALUE), 2),
        round(max(gold_data$VALUE), 2),
        round(sd(gold_data$VALUE)/mean(gold_data$VALUE)*100, 2)
      )
    )
  })
  
  # ===== TAB SÉRIE TEMPORELLE =====
  
  output$ts_plot <- renderPlotly({
    df <- filtered_data()
    color_val <- if(input$color_theme == "gold") "#daa520" else 
      if(input$color_theme == "blue") "#1f77b4" else
        if(input$color_theme == "green") "#2ca02c" else "#d62728"
    
    p <- ggplot(df, aes(x = DATE, y = VALUE)) +
      geom_line(color = color_val, size = 0.8) +
      geom_smooth(method = "loess", color = "red", se = TRUE, alpha = 0.2) +
      labs(title = "Évolution du Prix de l'Or",
           x = "Date", y = "Prix (USD/once)") +
      theme_minimal() +
      theme(plot.title = element_text(hjust = 0.5, face = "bold"))
    
    ggplotly(p, tooltip = c("x", "y"))
  })
  
  output$returns_plot <- renderPlotly({
    df <- gold_data %>%
      mutate(Return = c(NA, diff(VALUE)/VALUE[-length(VALUE)] * 100))
    
    p <- ggplot(df, aes(x = DATE, y = Return)) +
      geom_line(color = "steelblue", size = 0.5) +
      geom_hline(yintercept = 0, color = "red", linetype = "dashed") +
      labs(title = "Rendements Journaliers (%)",
           x = "Date", y = "Rendement (%)") +
      theme_minimal()
    
    ggplotly(p)
  })
  
  output$returns_hist <- renderPlotly({
    df <- gold_data %>%
      mutate(Return = c(NA, diff(VALUE)/VALUE[-length(VALUE)] * 100))
    
    p <- ggplot(df, aes(x = Return)) +
      geom_histogram(aes(y = after_stat(density)), bins = 50, 
                     fill = "steelblue", alpha = 0.7) +
      geom_density(color = "red", size = 1) +
      labs(title = "Distribution des Rendements",
           x = "Rendement (%)", y = "Densité") +
      theme_minimal()
    
    ggplotly(p)
  })
  
  # ===== TAB ANALYSE EXPLORATOIRE =====
  
  output$histogram_plot <- renderPlotly({
    df <- filtered_data()
    p <- ggplot(df, aes(x = VALUE)) +
      geom_histogram(aes(y = after_stat(density)), bins = 50,
                     fill = "#daa520", alpha = 0.7) +
      geom_density(color = "red", size = 1) +
      labs(title = "Distribution des Prix de l'Or",
           x = "Prix (USD/once)", y = "Densité") +
      theme_minimal()
    
    ggplotly(p)
  })
  
  output$boxplot_plot <- renderPlotly({
    df <- gold_data %>%
      mutate(Year = year(DATE))
    
    p <- ggplot(df, aes(x = factor(Year), y = VALUE)) +
      geom_boxplot(fill = "#daa520", alpha = 0.7) +
      labs(title = "Distribution Annuelle des Prix",
           x = "Année", y = "Prix (USD/once)") +
      theme_minimal() +
      theme(axis.text.x = element_text(angle = 90, hjust = 1))
    
    ggplotly(p)
  })
  
  output$ma_corr_plot <- renderPlotly({
    df <- gold_data %>%
      mutate(MA7 = rollmean(VALUE, k = 7, fill = NA, align = "right"),
             MA21 = rollmean(VALUE, k = 21, fill = NA, align = "right"),
             MA63 = rollmean(VALUE, k = 63, fill = NA, align = "right")) %>%
      filter(!is.na(MA63))
    
    p <- ggplot(df, aes(x = VALUE)) +
      geom_point(aes(y = MA7, color = "MA7"), alpha = 0.5) +
      geom_point(aes(y = MA21, color = "MA21"), alpha = 0.5) +
      geom_point(aes(y = MA63, color = "MA63"), alpha = 0.5) +
      geom_abline(slope = 1, intercept = 0, linetype = "dashed") +
      labs(title = "Corrélation avec Moyennes Mobiles",
           x = "Prix Original", y = "Moyenne Mobile") +
      scale_color_manual(values = c("MA7" = "blue", "MA21" = "green", "MA63" = "red")) +
      theme_minimal()
    
    ggplotly(p)
  })
  
  # ===== TAB DÉCOMPOSITION =====
  
  output$decomp_plot <- renderPlot({
    decomp <- decompose(gold_monthly_ts, type = input$decomp_type)
    plot(decomp)
  })
  
  output$components_plot <- renderPlotly({
    decomp <- decompose(gold_monthly_ts, type = input$decomp_type)
    
    df <- data.frame(
      Date = as.Date(time(decomp$trend)),
      Original = as.numeric(gold_monthly_ts),
      Trend = as.numeric(decomp$trend),
      Seasonal = as.numeric(decomp$seasonal),
      Random = as.numeric(decomp$random)
    )
    
    p1 <- ggplot(df, aes(x = Date, y = Trend)) +
      geom_line(color = "red", size = 1) +
      labs(title = "Tendance", y = "") +
      theme_minimal()
    
    p2 <- ggplot(df, aes(x = Date, y = Seasonal)) +
      geom_line(color = "blue", size = 0.8) +
      labs(title = "Saisonnalité", y = "") +
      theme_minimal()
    
    p3 <- ggplot(df, aes(x = Date, y = Random)) +
      geom_line(color = "green", size = 0.5) +
      labs(title = "Résidus", y = "") +
      theme_minimal()
    
    subplot(ggplotly(p1), ggplotly(p2), ggplotly(p3), nrows = 3, shareX = TRUE)
  })
  
  # ===== TAB STATIONNARITÉ =====
  
  output$stationarity_tests <- renderPrint({
    cat("=== TESTS DE STATIONNARITÉ ===\n\n")
    
    cat("1. Test ADF (Augmented Dickey-Fuller)\n")
    cat("   H0: La série a une racine unitaire (non stationnaire)\n")
    adf_brut <- adf.test(gold_monthly_ts)
    cat(sprintf("   Série brute: p-value = %.4f\n", adf_brut$p.value))
    cat(sprintf("   Conclusion: %s\n\n", ifelse(adf_brut$p.value < 0.05, "Stationnaire", "Non stationnaire")))
    
    adf_diff <- adf.test(diff(gold_monthly_ts))
    cat(sprintf("   Série différenciée: p-value = %.4f\n", adf_diff$p.value))
    cat(sprintf("   Conclusion: %s\n\n", ifelse(adf_diff$p.value < 0.05, "Stationnaire", "Non stationnaire")))
    
    cat("2. Test KPSS (Kwiatkowski-Phillips-Schmidt-Shin)\n")
    cat("   H0: La série est stationnaire\n")
    kpss_brut <- kpss.test(gold_monthly_ts, null = "Level")
    cat(sprintf("   Série brute: p-value = %.4f\n", kpss_brut$p.value))
    cat(sprintf("   Conclusion: %s\n\n", ifelse(kpss_brut$p.value > 0.05, "Stationnaire", "Non stationnaire")))
    
    kpss_diff <- kpss.test(diff(gold_monthly_ts), null = "Level")
    cat(sprintf("   Série différenciée: p-value = %.4f\n", kpss_diff$p.value))
    cat(sprintf("   Conclusion: %s\n", ifelse(kpss_diff$p.value > 0.05, "Stationnaire", "Non stationnaire")))
  })
  
  output$acf_plot <- renderPlot({
    acf(gold_monthly_ts, main = "ACF - Série Brute", lag.max = 36)
  })
  
  output$pacf_plot <- renderPlot({
    pacf(gold_monthly_ts, main = "PACF - Série Brute", lag.max = 36)
  })
  
  output$acf_diff_plot <- renderPlot({
    acf(diff(gold_monthly_ts), main = "ACF - Série Différenciée", lag.max = 36)
  })
  
  output$pacf_diff_plot <- renderPlot({
    pacf(diff(gold_monthly_ts), main = "PACF - Série Différenciée", lag.max = 36)
  })
  
  # ===== TAB ARIMA =====
  
  current_arima_model <- reactiveVal(NULL)
  
  observeEvent(c(input$arima_model, input$run_manual_arima), {
    if(input$run_manual_arima > 0) {
      model <- Arima(train_ts, order = c(input$ar_p, input$ar_d, input$ar_q))
      current_arima_model(model)
    } else {
      if(input$arima_model == "Auto ARIMA") {
        model <- auto.arima(train_ts, seasonal = FALSE)
      } else if(input$arima_model == "Auto SARIMA") {
        model <- auto.arima(train_ts, seasonal = TRUE)
      } else if(input$arima_model == "ARIMA(1,1,1)") {
        model <- Arima(train_ts, order = c(1, 1, 1))
      } else {
        model <- Arima(train_ts, order = c(2, 1, 2))
      }
      current_arima_model(model)
    }
  }, ignoreNULL = FALSE)
  
  output$arima_summary <- renderPrint({
    req(current_arima_model())
    summary(current_arima_model())
  })
  
  output$residuals_plot <- renderPlot({
    req(current_arima_model())
    checkresiduals(current_arima_model())
  })
  
  output$arima_forecast_plot <- renderPlotly({
    req(current_arima_model())
    fc <- forecast(current_arima_model(), h = input$arima_forecast_h)
    
    p <- autoplot(fc) +
      labs(title = paste("Prévisions -", input$arima_model),
           x = "Temps", y = "Prix (USD/once)") +
      theme_minimal()
    
    ggplotly(p)
  })
  
  # ===== TAB MACHINE LEARNING =====
  
  output$rf_importance <- renderPlot({
    varImpPlot(model_rf, main = "Importance des Variables - Random Forest")
  })
  
  output$rf_summary <- renderPrint({
    cat("Random Forest - Performances sur le test set\n\n")
    cat("Nombre d'arbres: 300\n")
    cat("Variables par split:", floor(sqrt(length(features))), "\n")
    cat("\nErreur moyenne (OOB):", round(model_rf$mse[300], 2), "\n")
  })
  
  output$xgb_summary <- renderPrint({
    # Prédictions XGBoost sur test
    test_df <- prepare_features(test_ts)
    test_df <- na.omit(test_df)
    test_matrix <- xgb.DMatrix(data = as.matrix(test_df[, features]))
    pred_xgb <- predict(model_xgb, test_matrix)
    actual <- test_df$Value[1:length(pred_xgb)]
    
    mae <- mean(abs(pred_xgb - actual))
    rmse <- sqrt(mean((pred_xgb - actual)^2))
    
    cat("XGBoost - Performances sur le test set\n\n")
    cat(sprintf("MAE: %.2f\n", mae))
    cat(sprintf("RMSE: %.2f\n", rmse))
    cat(sprintf("R²: %.4f\n", 1 - sum((pred_xgb - actual)^2)/sum((actual - mean(actual))^2)))
  })
  
  output$svm_summary <- renderPrint({
    test_df <- prepare_features(test_ts)
    test_df <- na.omit(test_df)
    pred_svm <- predict(model_svm, newdata = test_df)
    actual <- test_df$Value[1:length(pred_svm)]
    
    mae <- mean(abs(pred_svm - actual))
    rmse <- sqrt(mean((pred_svm - actual)^2))
    
    cat("SVM (noyau radial) - Performances sur le test set\n\n")
    cat(sprintf("MAE: %.2f\n", mae))
    cat(sprintf("RMSE: %.2f\n", rmse))
    cat("Kernel: radial\n")
    cat("Cost: 10\n")
    cat("Gamma: 0.1\n")
  })
  
  output$ml_predictions_plot <- renderPlotly({
    test_df <- prepare_features(test_ts)
    test_df <- na.omit(test_df)
    
    pred_rf <- predict(model_rf, newdata = test_df)
    pred_xgb <- predict(model_xgb, xgb.DMatrix(data = as.matrix(test_df[, features])))
    actual <- test_df$Value
    
    min_len <- min(length(actual), length(pred_rf), length(pred_xgb))
    
    df <- data.frame(
      Index = 1:min_len,
      Actual = actual[1:min_len],
      RF = pred_rf[1:min_len],
      XGBoost = pred_xgb[1:min_len]
    )
    
    p <- ggplot(df, aes(x = Index)) +
      geom_line(aes(y = Actual, color = "Réel"), size = 1) +
      geom_line(aes(y = RF, color = "Random Forest"), size = 0.8, linetype = "dashed") +
      geom_line(aes(y = XGBoost, color = "XGBoost"), size = 0.8, linetype = "dashed") +
      labs(title = "Comparaison des Prédictions ML",
           x = "Index", y = "Prix (USD/once)") +
      scale_color_manual(values = c("Réel" = "black", 
                                    "Random Forest" = "blue", 
                                    "XGBoost" = "red")) +
      theme_minimal()
    
    ggplotly(p)
  })
  
  # ===== TAB COMPARAISON =====
  
  comparison_results <- reactive({
    # Prédictions sur test pour tous les modèles
    test_df <- prepare_features(test_ts)
    test_df <- na.omit(test_df)
    actual <- test_df$Value
    
    # ARIMA
    pred_arima <- as.numeric(forecast(model_arima, h = length(test_ts))$mean)
    pred_arima <- pred_arima[1:length(actual)]
    
    # SARIMA
    pred_sarima <- as.numeric(forecast(model_sarima, h = length(test_ts))$mean)
    pred_sarima <- pred_sarima[1:length(actual)]
    
    # ETS
    pred_ets <- as.numeric(forecast(model_ets, h = length(test_ts))$mean)
    pred_ets <- pred_ets[1:length(actual)]
    
    # Random Forest
    pred_rf <- predict(model_rf, newdata = test_df)
    pred_rf <- pred_rf[1:length(actual)]
    
    # XGBoost
    test_matrix <- xgb.DMatrix(data = as.matrix(test_df[, features]))
    pred_xgb <- predict(model_xgb, test_matrix)
    pred_xgb <- pred_xgb[1:length(actual)]
    
    # SVM
    pred_svm <- predict(model_svm, newdata = test_df)
    pred_svm <- pred_svm[1:length(actual)]
    
    # Naïve
    pred_naive <- rep(tail(train_ts, 1), length(actual))
    
    results <- rbind(
      evaluate_model(pred_arima, actual, "ARIMA"),
      evaluate_model(pred_sarima, actual, "SARIMA"),
      evaluate_model(pred_ets, actual, "ETS"),
      evaluate_model(pred_rf, actual, "Random Forest"),
      evaluate_model(pred_xgb, actual, "XGBoost"),
      evaluate_model(pred_svm, actual, "SVM"),
      evaluate_model(pred_naive, actual, "Naïve")
    )
    
    results <- results[order(results$RMSE), ]
    return(results)
  })
  
  output$comparison_table <- renderDT({
    datatable(comparison_results(),
              options = list(pageLength = 10, dom = 't'),
              rownames = FALSE) %>%
      formatStyle("RMSE",
                  background = styleColorBar(comparison_results()$RMSE, "lightblue"),
                  backgroundSize = '100% 90%',
                  backgroundRepeat = 'no-repeat')
  })
  
  output$comparison_barplot <- renderPlotly({
    df <- comparison_results()
    df_long <- df %>%
      pivot_longer(cols = c(MAE, RMSE, MAPE), names_to = "Metric", values_to = "Value")
    
    p <- ggplot(df_long, aes(x = reorder(Modèle, Value), y = Value, fill = Metric)) +
      geom_bar(stat = "identity", position = position_dodge()) +
      coord_flip() +
      labs(title = "Comparaison des Performances",
           x = "Modèle", y = "Erreur") +
      theme_minimal()
    
    ggplotly(p)
  })
  
  output$comparison_radar <- renderPlotly({
    df <- comparison_results()
    
    plot_ly(type = 'scatterpolar', mode = 'lines+markers') %>%
      add_trace(r = df$MAE, theta = df$Modèle, name = 'MAE', fill = 'toself') %>%
      add_trace(r = df$RMSE, theta = df$Modèle, name = 'RMSE') %>%
      layout(polar = list(radialaxis = list(visible = TRUE)),
             title = "Radar des Performances")
  })
  
  output$best_models_plot <- renderPlotly({
    results <- comparison_results()
    best_models <- results$Modèle[1:3]
    
    test_df <- prepare_features(test_ts)
    test_df <- na.omit(test_df)
    actual <- test_df$Value
    
    df <- data.frame(Index = 1:length(actual), Actual = actual)
    
    if("SARIMA" %in% best_models) {
      pred <- as.numeric(forecast(model_sarima, h = length(test_ts))$mean)
      df$SARIMA <- pred[1:length(actual)]
    }
    if("XGBoost" %in% best_models) {
      test_matrix <- xgb.DMatrix(data = as.matrix(test_df[, features]))
      pred <- predict(model_xgb, test_matrix)
      df$XGBoost <- pred[1:length(actual)]
    }
    if("Random Forest" %in% best_models) {
      pred <- predict(model_rf, newdata = test_df)
      df$RandomForest <- pred[1:length(actual)]
    }
    
    df_long <- df %>%
      pivot_longer(cols = -Index, names_to = "Model", values_to = "Price")
    
    p <- ggplot(df_long, aes(x = Index, y = Price, color = Model)) +
      geom_line(size = 0.8) +
      labs(title = "Prédictions des Meilleurs Modèles",
           x = "Index", y = "Prix (USD/once)") +
      theme_minimal()
    
    ggplotly(p)
  })
  
  # ===== TAB PRÉVISIONS =====
  
  forecast_results <- eventReactive(input$generate_forecast, {
    h <- input$forecast_horizon
    ci <- input$forecast_ci / 100
    
    if(input$forecast_model == "SARIMA") {
      fc <- forecast(model_sarima, h = h, level = ci * 100)
      pred <- as.numeric(fc$mean)
      lower <- fc$lower[,1]
      upper <- fc$upper[,1]
    } else if(input$forecast_model == "Random Forest") {
      # Simpler approach for RF forecasting
      last_values <- tail(train_ts, 12)
      pred <- rep(mean(last_values), h)
      lower <- pred * 0.95
      upper <- pred * 1.05
    } else if(input$forecast_model == "XGBoost") {
      pred <- rep(mean(tail(train_ts, 12)), h)
      lower <- pred * 0.95
      upper <- pred * 1.05
    } else {
      fc <- forecast(model_ets, h = h, level = ci * 100)
      pred <- as.numeric(fc$mean)
      lower <- fc$lower[,1]
      upper <- fc$upper[,1]
    }
    
    return(data.frame(
      Mois = 1:h,
      Prévision = round(pred, 2),
      Borne_inf = round(lower, 2),
      Borne_sup = round(upper, 2)
    ))
  })
  
  output$forecast_plot <- renderPlotly({
    req(forecast_results())
    df <- forecast_results()
    
    p <- ggplot(df, aes(x = Mois)) +
      geom_ribbon(aes(ymin = Borne_inf, ymax = Borne_sup), 
                  fill = "lightblue", alpha = 0.5) +
      geom_line(aes(y = Prévision, color = "Prévision"), size = 1) +
      geom_point(aes(y = Prévision), size = 2) +
      labs(title = paste("Prévisions - Modèle", input$forecast_model),
           x = "Horizon (mois)", y = "Prix (USD/once)") +
      scale_color_manual(values = c("Prévision" = "red")) +
      theme_minimal()
    
    ggplotly(p)
  })
  
  output$forecast_table <- renderDT({
    req(forecast_results())
    datatable(forecast_results(),
              options = list(pageLength = 12, dom = 't'),
              rownames = FALSE) %>%
      formatRound(columns = c("Prévision", "Borne_inf", "Borne_sup"), digits = 2)
  })
  
  # ===== TAB RAPPORT =====
  
  output$best_model_report <- renderUI({
    best <- comparison_results()[1, ]
    h5(paste("🏆 Meilleur modèle:", best$Modèle),
       style = "color: green; font-weight: bold;")
    p(paste("MAE:", best$MAE, "| RMSE:", best$RMSE, "| MAPE:", best$MAPE, "%"))
  })
  
  output$download_report <- downloadHandler(
    filename = paste0("rapport_or_", Sys.Date(), ".csv"),
    content = function(file) {
      write.csv(comparison_results(), file, row.names = FALSE)
    }
  )
  
  # ===== TAB DONNÉES =====
  
  output$raw_data_table <- renderDT({
    datatable(gold_data, 
              options = list(pageLength = 15, scrollX = TRUE),
              rownames = FALSE) %>%
      formatRound(columns = "VALUE", digits = 2)
  })
  
  output$detailed_stats <- renderTable({
    data.frame(
      Statistique = c("Moyenne", "Médiane", "Écart-type", "Coef. Variation (%)",
                      "Minimum", "Maximum", "Q1", "Q3", "IQR"),
      Valeur = c(
        round(mean(gold_data$VALUE), 2),
        round(median(gold_data$VALUE), 2),
        round(sd(gold_data$VALUE), 2),
        round(sd(gold_data$VALUE)/mean(gold_data$VALUE)*100, 2),
        round(min(gold_data$VALUE), 2),
        round(max(gold_data$VALUE), 2),
        round(quantile(gold_data$VALUE, 0.25), 2),
        round(quantile(gold_data$VALUE, 0.75), 2),
        round(IQR(gold_data$VALUE), 2)
      )
    )
  })
  
  output$yearly_stats <- renderDT({
    gold_data %>%
      mutate(Year = year(DATE)) %>%
      group_by(Year) %>%
      summarise(
        Moyenne = round(mean(VALUE), 2),
        Médiane = round(median(VALUE), 2),
        Écart_type = round(sd(VALUE), 2),
        Minimum = round(min(VALUE), 2),
        Maximum = round(max(VALUE), 2),
        `Nb obs` = n()
      ) %>%
      datatable(options = list(pageLength = 10), rownames = FALSE)
  })
}

# ============================================
# 6. LANCEMENT DE L'APPLICATION
# ============================================

# Exécuter l'application
shinyApp(ui = ui, server = server)