# ============================================
# APPLICATION SHINY - TESTS DE STATIONNARITÉ
# PRIX DE L'OR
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
library(urca)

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

# ============================================
# INTERFACE UTILISATEUR (UI)
# ============================================

ui <- dashboardPage(
  dashboardHeader(title = "📊 Tests de Stationnarité - Prix de l'Or"),
  
  dashboardSidebar(
    sidebarMenu(
      menuItem("Tests Statistiques", tabName = "tests", icon = icon("chart-line")),
      menuItem("Visualisation ACF/PACF", tabName = "acf", icon = icon("chart-bar")),
      menuItem("Transformations", tabName = "transformations", icon = icon("magic")),
      menuItem("Comparaison", tabName = "comparison", icon = icon("chart-simple")),
      menuItem("Interprétation", tabName = "interpretation", icon = icon("book"))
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
        .small-box {
          border-radius: 10px;
        }
      "))
    ),
    
    tabItems(
      # ==================== TAB TESTS STATISTIQUES ====================
      tabItem(tabName = "tests",
              fluidRow(
                box(
                  title = "📈 Tests de Stationnarité",
                  status = "primary",
                  solidHeader = TRUE,
                  width = 12,
                  div(
                    style = "text-align: center;",
                    h4("Série Mensuelle du Prix de l'Or (1995-2016)"),
                    plotlyOutput("series_overview", height = "300px")
                  )
                )
              ),
              fluidRow(
                box(
                  title = "Test ADF (Augmented Dickey-Fuller)",
                  status = "warning",
                  solidHeader = TRUE,
                  width = 6,
                  uiOutput("adf_results")
                ),
                box(
                  title = "Test KPSS (Kwiatkowski-Phillips-Schmidt-Shin)",
                  status = "info",
                  solidHeader = TRUE,
                  width = 6,
                  uiOutput("kpss_results")
                )
              ),
              fluidRow(
                box(
                  title = "Résumé des Tests",
                  status = "success",
                  solidHeader = TRUE,
                  width = 12,
                  tableOutput("tests_summary")
                )
              )
      ),
      
      # ==================== TAB ACF/PACF ====================
      tabItem(tabName = "acf",
              fluidRow(
                box(
                  title = "Paramètres",
                  status = "primary",
                  solidHeader = TRUE,
                  width = 3,
                  selectInput("series_type", "Type de série:",
                              choices = c("Série brute" = "raw",
                                          "Série différenciée (d=1)" = "diff",
                                          "Log transformé" = "log",
                                          "Log + différencié" = "logdiff"),
                              selected = "raw"),
                  sliderInput("lag_max", "Nombre de lags:",
                              min = 10, max = 48, value = 36, step = 2),
                  hr(),
                  h5("Interprétation:"),
                  p("✔ Décroissance rapide → Stationnarité"),
                  p("✗ Décroissance lente → Non stationnarité")
                ),
                box(
                  title = "Fonction d'Autocorrélation (ACF)",
                  status = "success",
                  solidHeader = TRUE,
                  width = 4,
                  plotOutput("acf_plot_stationarity", height = "350px")
                ),
                box(
                  title = "Fonction d'Autocorrélation Partielle (PACF)",
                  status = "info",
                  solidHeader = TRUE,
                  width = 5,
                  plotOutput("pacf_plot_stationarity", height = "350px")
                )
              ),
              fluidRow(
                box(
                  title = "Interprétation ACF/PACF",
                  status = "warning",
                  solidHeader = TRUE,
                  width = 12,
                  uiOutput("acf_interpretation")
                )
              )
      ),
      
      # ==================== TAB TRANSFORMATIONS ====================
      tabItem(tabName = "transformations",
              fluidRow(
                box(
                  title = "Transformations disponibles",
                  status = "primary",
                  solidHeader = TRUE,
                  width = 3,
                  selectInput("transform_select", "Choisir une transformation:",
                              choices = c("Originale" = "original",
                                          "Différenciation (d=1)" = "diff",
                                          "Logarithme" = "log",
                                          "Log + Différenciation" = "logdiff",
                                          "Différenciation saisonnière" = "seasdiff"),
                              selected = "original"),
                  hr(),
                  h5("Résultat du test de stationnarité:"),
                  verbatimTextOutput("transform_test_result")
                ),
                box(
                  title = "Visualisation de la série transformée",
                  status = "success",
                  solidHeader = TRUE,
                  width = 9,
                  plotlyOutput("transform_plot", height = "450px")
                )
              ),
              fluidRow(
                box(
                  title = "Comparaison des transformations",
                  status = "info",
                  solidHeader = TRUE,
                  width = 12,
                  plotlyOutput("transform_comparison", height = "400px")
                )
              )
      ),
      
      # ==================== TAB COMPARAISON ====================
      tabItem(tabName = "comparison",
              fluidRow(
                box(
                  title = "Comparaison des 4 transformations",
                  status = "primary",
                  solidHeader = TRUE,
                  width = 12,
                  plotOutput("comparison_plots", height = "600px")
                )
              ),
              fluidRow(
                box(
                  title = "Tableau comparatif des tests",
                  status = "success",
                  solidHeader = TRUE,
                  width = 12,
                  DTOutput("comparison_table")
                )
              )
      ),
      
      # ==================== TAB INTERPRÉTATION ====================
      tabItem(tabName = "interpretation",
              fluidRow(
                box(
                  title = "📖 Interprétation des résultats",
                  status = "primary",
                  solidHeader = TRUE,
                  width = 12,
                  div(
                    style = "padding: 20px;",
                    h3("Conclusion sur la Stationnarité", style = "color: #b8860b;"),
                    hr(),
                    
                    h4("1. Série brute"),
                    p("• La série brute présente une tendance haussière claire"),
                    p("• La variance augmente avec le temps (hétéroscédasticité)"),
                    p("• Tests ADF et KPSS confirment la NON stationnarité"),
                    p("• Valeur p > 0.05 pour ADF, < 0.05 pour KPSS"),
                    
                    br(),
                    h4("2. Après différenciation (d=1)"),
                    p("• La tendance est éliminée"),
                    p("• La série devient stationnaire en moyenne"),
                    p("• Test ADF: p-value < 0.05 → Rejet de H0 (stationnaire)"),
                    p("• Test KPSS: p-value > 0.05 → Non rejet de H0 (stationnaire)"),
                    
                    br(),
                    h4("3. Transformation logarithmique"),
                    p("• Stabilise la variance (effet multiplicateur)"),
                    p("• Réduit l'hétéroscédasticité"),
                    p("• Souvent combinée avec la différenciation"),
                    
                    br(),
                    h4("4. Log + Différenciation"),
                    p("• Série idéale pour la modélisation ARIMA"),
                    p("• Variance stable et tendance éliminée"),
                    p("• Tests confirment la stationnarité"),
                    
                    br(),
                    hr(),
                    h4("🎯 Recommandation finale"),
                    div(
                      style = "background-color: #f0f0f0; padding: 15px; border-radius: 10px;",
                      p("Pour la modélisation, utiliser:", style = "font-weight: bold;"),
                      p("• Différenciation d=1 pour éliminer la tendance"),
                      p("• Transformation log pour stabiliser la variance"),
                      p("• Modèle SARIMA avec paramètres saisonniers (période=12)")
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
  
  # ===== DONNÉES TRANSFORMÉES =====
  transformed_series <- reactive({
    ts_data <- gold_monthly_ts
    
    switch(input$transform_select,
           "original" = ts_data,
           "diff" = diff(ts_data, differences = 1),
           "log" = log(ts_data),
           "logdiff" = diff(log(ts_data), differences = 1),
           "seasdiff" = diff(ts_data, lag = 12)
    )
  })
  
  # ===== TESTS DE STATIONNARITÉ =====
  
  # Test ADF - Série brute
  adf_raw <- reactive({
    tryCatch(adf.test(gold_monthly_ts, alternative = "stationary"), 
             error = function(e) NULL)
  })
  
  # Test KPSS - Série brute
  kpss_raw <- reactive({
    tryCatch(kpss.test(gold_monthly_ts, null = "Level"), 
             error = function(e) NULL)
  })
  
  # Test ADF - Série différenciée
  adf_diff <- reactive({
    tryCatch(adf.test(diff(gold_monthly_ts, differences = 1), 
                      alternative = "stationary"), 
             error = function(e) NULL)
  })
  
  # Test KPSS - Série différenciée
  kpss_diff <- reactive({
    tryCatch(kpss.test(diff(gold_monthly_ts, differences = 1), 
                       null = "Level"), 
             error = function(e) NULL)
  })
  
  # ===== OUTPUTS TAB TESTS =====
  
  output$series_overview <- renderPlotly({
    df <- gold_monthly
    p <- ggplot(df, aes(x = Month, y = VALUE)) +
      geom_line(color = "#daa520", size = 1) +
      geom_smooth(method = "lm", color = "red", linetype = "dashed") +
      labs(title = "Série Mensuelle du Prix de l'Or", 
           x = "Date", y = "Prix moyen (USD/once)") +
      theme_minimal()
    ggplotly(p)
  })
  
  output$adf_results <- renderUI({
    adf <- adf_raw()
    if(!is.null(adf)) {
      p_value <- adf$p.value
      is_stationary <- p_value < 0.05
      
      div(
        h4("Test ADF - Série brute"),
        hr(),
        p(strong("Statistique de Dickey-Fuller:"), round(adf$statistic, 4)),
        p(strong("p-value:"), round(p_value, 4)),
        p(strong("Lag utilisé:"), adf$parameter),
        hr(),
        div(
          style = paste("padding: 10px; border-radius: 5px; background-color:", 
                        ifelse(is_stationary, "#d4edda", "#f8d7da"), ";"),
          h5(ifelse(is_stationary, "✅ Série stationnaire", "❌ Série non stationnaire")),
          p(ifelse(is_stationary, 
                   "La série est stationnaire (rejet de H0)",
                   "La série n'est pas stationnaire (non rejet de H0)"))
        )
      )
    }
  })
  
  output$kpss_results <- renderUI({
    kpss <- kpss_raw()
    if(!is.null(kpss)) {
      p_value <- kpss$p.value
      is_stationary <- p_value > 0.05
      
      div(
        h4("Test KPSS - Série brute"),
        hr(),
        p(strong("Statistique KPSS:"), round(kpss$statistic, 4)),
        p(strong("p-value:"), round(p_value, 4)),
        hr(),
        div(
          style = paste("padding: 10px; border-radius: 5px; background-color:", 
                        ifelse(is_stationary, "#d4edda", "#f8d7da"), ";"),
          h5(ifelse(is_stationary, "✅ Série stationnaire", "❌ Série non stationnaire")),
          p(ifelse(is_stationary, 
                   "La série est stationnaire (non rejet de H0)",
                   "La série n'est pas stationnaire (rejet de H0)"))
        )
      )
    }
  })
  
  output$tests_summary <- renderTable({
    adf_raw_val <- adf_raw()
    kpss_raw_val <- kpss_raw()
    adf_diff_val <- adf_diff()
    kpss_diff_val <- kpss_diff()
    
    data.frame(
      Série = c("Série brute", "Série différenciée (d=1)"),
      `ADF p-value` = c(
        ifelse(!is.null(adf_raw_val), round(adf_raw_val$p.value, 4), NA),
        ifelse(!is.null(adf_diff_val), round(adf_diff_val$p.value, 4), NA)
      ),
      `ADF Conclusion` = c(
        ifelse(!is.null(adf_raw_val) && adf_raw_val$p.value < 0.05, "Stationnaire", "Non stationnaire"),
        ifelse(!is.null(adf_diff_val) && adf_diff_val$p.value < 0.05, "Stationnaire", "Non stationnaire")
      ),
      `KPSS p-value` = c(
        ifelse(!is.null(kpss_raw_val), round(kpss_raw_val$p.value, 4), NA),
        ifelse(!is.null(kpss_diff_val), round(kpss_diff_val$p.value, 4), NA)
      ),
      `KPSS Conclusion` = c(
        ifelse(!is.null(kpss_raw_val) && kpss_raw_val$p.value > 0.05, "Stationnaire", "Non stationnaire"),
        ifelse(!is.null(kpss_diff_val) && kpss_diff_val$p.value > 0.05, "Stationnaire", "Non stationnaire")
      )
    )
  })
  
  # ===== OUTPUTS TAB ACF/PACF =====
  
  acf_data <- reactive({
    ts_data <- gold_monthly_ts
    
    series <- switch(input$series_type,
                     "raw" = ts_data,
                     "diff" = diff(ts_data, differences = 1),
                     "log" = log(ts_data),
                     "logdiff" = diff(log(ts_data), differences = 1)
    )
    
    return(series)
  })
  
  output$acf_plot_stationarity <- renderPlot({
    series <- acf_data()
    acf(series, main = paste("ACF -", input$series_type), 
        lag.max = input$lag_max, col = "darkblue", ci = 0.95)
  })
  
  output$pacf_plot_stationarity <- renderPlot({
    series <- acf_data()
    pacf(series, main = paste("PACF -", input$series_type), 
         lag.max = input$lag_max, col = "darkred", ci = 0.95)
  })
  
  output$acf_interpretation <- renderUI({
    series_type <- input$series_type
    
    interpretations <- list(
      raw = div(
        h5("📉 Interprétation - Série brute"),
        p("• L'ACF décroît très lentement (forme de 'scie')"),
        p("• Présence d'une forte autocorrélation persistante"),
        p("• La PACF montre un pic significatif au lag 1"),
        p("→ Caractéristiques d'une série NON stationnaire avec tendance")
      ),
      diff = div(
        h5("📈 Interprétation - Série différenciée"),
        p("• L'ACF montre une décroissance rapide après 1-2 lags"),
        p("• La PACF a un pic significatif au lag 1 puis s'annule"),
        p("• Comportement typique d'un processus AR(1) stationnaire"),
        p("→ La série est maintenant stationnaire ✅")
      ),
      log = div(
        h5("📊 Interprétation - Log transformé"),
        p("• L'ACF décroît encore lentement (tendance persistante)"),
        p("• La variance est stabilisée mais tendance toujours présente"),
        p("→ Nécessite une différenciation supplémentaire")
      ),
      logdiff = div(
        h5("✅ Interprétation - Log + Différencié"),
        p("• L'ACF décroît rapidement"),
        p("• La PACF montre peu de corrélations significatives"),
        p("• Série idéale pour la modélisation ARIMA"),
        p("→ Série stationnaire et variance stabilisée ✅")
      )
    )
    
    interpretations[[series_type]]
  })
  
  # ===== OUTPUTS TAB TRANSFORMATIONS =====
  
  output$transform_plot <- renderPlotly({
    ts_data <- transformed_series()
    
    df <- data.frame(
      Index = time(ts_data),
      Value = as.numeric(ts_data)
    )
    
    title <- switch(input$transform_select,
                    "original" = "Série originale",
                    "diff" = "Série différenciée (d=1)",
                    "log" = "Série log transformée",
                    "logdiff" = "Série log + différenciée",
                    "seasdiff" = "Série différenciée saisonnière"
    )
    
    p <- ggplot(df, aes(x = Index, y = Value)) +
      geom_line(color = "#daa520", size = 0.8) +
      geom_hline(yintercept = 0, linetype = "dashed", color = "gray50") +
      labs(title = title, x = "Temps", y = "Valeur") +
      theme_minimal()
    
    ggplotly(p)
  })
  
  output$transform_test_result <- renderPrint({
    ts_data <- transformed_series()
    
    adf_test <- tryCatch(adf.test(ts_data, alternative = "stationary"), 
                         error = function(e) NULL)
    
    if(!is.null(adf_test)) {
      cat("Test ADF:\n")
      cat(sprintf("p-value = %.4f\n", adf_test$p.value))
      cat(sprintf("Conclusion: %s\n", 
                  ifelse(adf_test$p.value < 0.05, "Stationnaire ✅", "Non stationnaire ❌")))
    } else {
      cat("Test non disponible\n")
    }
  })
  
  output$transform_comparison <- renderPlotly({
    # Créer les 4 séries
    original <- data.frame(Type = "Original", Value = as.numeric(gold_monthly_ts), Index = time(gold_monthly_ts))
    diff_series <- data.frame(Type = "Différencié", Value = as.numeric(diff(gold_monthly_ts)), Index = time(diff(gold_monthly_ts)))
    log_series <- data.frame(Type = "Log", Value = as.numeric(log(gold_monthly_ts)), Index = time(gold_monthly_ts))
    logdiff_series <- data.frame(Type = "Log+Diff", Value = as.numeric(diff(log(gold_monthly_ts))), Index = time(diff(log(gold_monthly_ts))))
    
    all_series <- bind_rows(original, diff_series, log_series, logdiff_series)
    
    p <- ggplot(all_series, aes(x = Index, y = Value, color = Type)) +
      geom_line(size = 0.8) +
      facet_wrap(~Type, scales = "free_y", ncol = 2) +
      labs(title = "Comparaison des transformations", x = "Temps", y = "Valeur") +
      theme_minimal() +
      theme(legend.position = "none")
    
    ggplotly(p)
  })
  
  # ===== OUTPUTS TAB COMPARAISON =====
  
  output$comparison_plots <- renderPlot({
    par(mfrow = c(2, 2))
    
    plot(gold_monthly_ts, main = "Original", col = "darkgoldenrod3", 
         ylab = "Prix", xlab = "Temps")
    plot(log(gold_monthly_ts), main = "Log Transformé", col = "darkgoldenrod3",
         ylab = "Log(Prix)", xlab = "Temps")
    plot(diff(gold_monthly_ts), main = "Différencié (d=1)", col = "darkgoldenrod3",
         ylab = "Variation", xlab = "Temps")
    plot(diff(log(gold_monthly_ts)), main = "Log + Différencié", col = "darkgoldenrod3",
         ylab = "Variation du Log", xlab = "Temps")
  })
  
  output$comparison_table <- renderDT({
    transformations <- c("Originale", "Différenciée", "Log", "Log + Différenciée")
    adf_pvalues <- c()
    kpss_pvalues <- c()
    
    for(transf in list(gold_monthly_ts, diff(gold_monthly_ts), 
                       log(gold_monthly_ts), diff(log(gold_monthly_ts)))) {
      adf_test <- tryCatch(adf.test(transf, alternative = "stationary"), error = function(e) NULL)
      kpss_test <- tryCatch(kpss.test(transf, null = "Level"), error = function(e) NULL)
      
      adf_pvalues <- c(adf_pvalues, ifelse(!is.null(adf_test), round(adf_test$p.value, 4), NA))
      kpss_pvalues <- c(kpss_pvalues, ifelse(!is.null(kpss_test), round(kpss_test$p.value, 4), NA))
    }
    
    df <- data.frame(
      Transformation = transformations,
      `ADF p-value` = adf_pvalues,
      `ADF (α=0.05)` = ifelse(adf_pvalues < 0.05, "Stationnaire ✅", "Non stationnaire ❌"),
      `KPSS p-value` = kpss_pvalues,
      `KPSS (α=0.05)` = ifelse(kpss_pvalues > 0.05, "Stationnaire ✅", "Non stationnaire ❌")
    )
    
    datatable(df, options = list(dom = 't', pageLength = 5), rownames = FALSE) %>%
      formatStyle(c("ADF.p.value", "KPSS.p.value"),
                  background = styleColorBar(c(0, 1), "lightblue"))
  })
}

# ============================================
# LANCEMENT DE L'APPLICATION
# ============================================

shinyApp(ui = ui, server = server)