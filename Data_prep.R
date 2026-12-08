# ============================================
# APPLICATION SHINY - PRÉPARATION DES DONNÉES
# PRIX DE L'OR
# ============================================

# Chargement des bibliothèques
library(shiny)
library(shinydashboard)
library(tidyverse)
library(lubridate)
library(plotly)
library(DT)

# ============================================
# INTERFACE UTILISATEUR (UI)
# ============================================

ui <- dashboardPage(
  dashboardHeader(title = "📊 Data Preparation - Prix de l'Or"),
  
  dashboardSidebar(
    sidebarMenu(
      menuItem("Importation", tabName = "import", icon = icon("upload")),
      menuItem("Aperçu", tabName = "preview", icon = icon("eye")),
      menuItem("Statistiques", tabName = "stats", icon = icon("chart-bar")),
      menuItem("Visualisation", tabName = "viz", icon = icon("chart-line")),
      menuItem("Nettoyage", tabName = "clean", icon = icon("broom")),
      menuItem("Export", tabName = "export", icon = icon("download"))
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
      # ==================== TAB IMPORTATION ====================
      tabItem(tabName = "import",
              fluidRow(
                box(
                  title = "📁 Importation des Données",
                  status = "primary",
                  solidHeader = TRUE,
                  width = 12,
                  div(
                    style = "text-align: center; padding: 20px;",
                    h4("Données importées avec succès !"),
                    br(),
                    icon("check-circle", class = "fa-5x", style = "color: green;"),
                    br(), br(),
                    p("Fichier: Gold (1).csv"),
                    p(paste("Chemin:", "C:/Users/bouba/Desktop/Ts_project/Gold (1).csv")),
                    p(paste("Date d'import:", Sys.time())),
                    br(),
                    fluidRow(
                      infoBox("Lignes", nrow(gold_data), icon = icon("table"), color = "yellow"),
                      infoBox("Colonnes", ncol(gold_data), icon = icon("columns"), color = "green"),
                      infoBox("Période", paste(range(gold_data$DATE)[1], "à", range(gold_data$DATE)[2]), 
                              icon = icon("calendar"), color = "blue")
                    )
                  )
                )
              ),
              fluidRow(
                box(
                  title = "Aperçu rapide",
                  status = "info",
                  solidHeader = TRUE,
                  width = 12,
                  DTOutput("quick_preview")
                )
              )
      ),
      
      # ==================== TAB APERÇU ====================
      tabItem(tabName = "preview",
              fluidRow(
                box(
                  title = "🔍 Aperçu des Données Brutes",
                  status = "primary",
                  solidHeader = TRUE,
                  width = 12,
                  DTOutput("full_preview")
                )
              ),
              fluidRow(
                box(
                  title = "Structure des Données",
                  status = "success",
                  solidHeader = TRUE,
                  width = 6,
                  verbatimTextOutput("data_structure")
                ),
                box(
                  title = "Types de Variables",
                  status = "info",
                  solidHeader = TRUE,
                  width = 6,
                  tableOutput("variable_types")
                )
              )
      ),
      
      # ==================== TAB STATISTIQUES ====================
      tabItem(tabName = "stats",
              fluidRow(
                box(
                  title = "📊 Statistiques Descriptives",
                  status = "primary",
                  solidHeader = TRUE,
                  width = 12,
                  tableOutput("descriptive_stats")
                )
              ),
              fluidRow(
                box(
                  title = "Statistiques par Année",
                  status = "success",
                  solidHeader = TRUE,
                  width = 12,
                  DTOutput("yearly_stats_clean")
                )
              ),
              fluidRow(
                box(
                  title = "Résumé des Valeurs Manquantes",
                  status = "warning",
                  solidHeader = TRUE,
                  width = 12,
                  tableOutput("missing_stats")
                )
              )
      ),
      
      # ==================== TAB VISUALISATION ====================
      tabItem(tabName = "viz",
              fluidRow(
                box(
                  title = "📈 Visualisation de la Série",
                  status = "primary",
                  solidHeader = TRUE,
                  width = 12,
                  plotlyOutput("series_plot", height = "500px")
                )
              ),
              fluidRow(
                box(
                  title = "📊 Distribution des Prix",
                  status = "success",
                  solidHeader = TRUE,
                  width = 6,
                  plotlyOutput("histogram_plot_clean", height = "400px")
                ),
                box(
                  title = "📦 Boxplot par Année",
                  status = "info",
                  solidHeader = TRUE,
                  width = 6,
                  plotlyOutput("boxplot_clean", height = "400px")
                )
              ),
              fluidRow(
                box(
                  title = "📉 Densité des Prix",
                  status = "warning",
                  solidHeader = TRUE,
                  width = 12,
                  plotlyOutput("density_plot", height = "400px")
                )
              )
      ),
      
      # ==================== TAB NETTOYAGE ====================
      tabItem(tabName = "clean",
              fluidRow(
                box(
                  title = "🧹 Opérations de Nettoyage",
                  status = "primary",
                  solidHeader = TRUE,
                  width = 4,
                  div(
                    style = "padding: 15px;",
                    h4("Actions disponibles:"),
                    br(),
                    actionButton("remove_na", "Supprimer les NA", 
                                 class = "btn-warning btn-block", 
                                 icon = icon("trash")),
                    br(),
                    actionButton("remove_outliers", "Supprimer les outliers (3 sigma)", 
                                 class = "btn-danger btn-block", 
                                 icon = icon("chart-line")),
                    br(),
                    actionButton("reset_data", "Réinitialiser les données", 
                                 class = "btn-primary btn-block", 
                                 icon = icon("undo"))
                  )
                ),
                box(
                  title = "Résultat du Nettoyage",
                  status = "success",
                  solidHeader = TRUE,
                  width = 8,
                  uiOutput("clean_results"),
                  br(),
                  tableOutput("clean_comparison")
                )
              ),
              fluidRow(
                box(
                  title = "Détection des Outliers",
                  status = "warning",
                  solidHeader = TRUE,
                  width = 12,
                  plotlyOutput("outliers_plot", height = "400px")
                )
              )
      ),
      
      # ==================== TAB EXPORT ====================
      tabItem(tabName = "export",
              fluidRow(
                box(
                  title = "💾 Export des Données",
                  status = "primary",
                  solidHeader = TRUE,
                  width = 12,
                  div(
                    style = "text-align: center; padding: 40px;",
                    h4("Exporter les données nettoyées"),
                    br(),
                    downloadButton("download_csv", "Télécharger en CSV", 
                                   class = "btn-success btn-lg", 
                                   icon = icon("file-csv")),
                    br(), br(),
                    downloadButton("download_rds", "Télécharger en RDS", 
                                   class = "btn-info btn-lg", 
                                   icon = icon("r-project")),
                    br(), br(),
                    hr(),
                    h5("Informations sur l'export:"),
                    textOutput("export_info")
                  )
                )
              ),
              fluidRow(
                box(
                  title = "Aperçu des données à exporter",
                  status = "info",
                  solidHeader = TRUE,
                  width = 12,
                  DTOutput("export_preview")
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
  
  # ===== CHARGEMENT DES DONNÉES BRUTES =====
  raw_data <- reactive({
    df <- read.csv("C:/Users/bouba/Desktop/Ts_project/Gold (1).csv", 
                   stringsAsFactors = FALSE)
    df$DATE <- as.Date(df$DATE)
    df$VALUE <- as.numeric(df$VALUE)
    return(df)
  })
  
  # ===== DONNÉES NETTOYÉES (réactives) =====
  cleaned_data <- reactiveVal()
  
  # Initialisation avec les données brutes
  observe({
    cleaned_data(raw_data())
  })
  
  # ===== SUPPRESSION DES NA =====
  observeEvent(input$remove_na, {
    df <- cleaned_data()
    before <- nrow(df)
    df <- df %>% filter(!is.na(VALUE))
    after <- nrow(df)
    cleaned_data(df)
    
    showNotification(
      paste("✅ NA supprimés :", before - after, "lignes supprimées"),
      type = "success",
      duration = 3
    )
  })
  
  # ===== SUPPRESSION DES OUTLIERS (3 sigma) =====
  observeEvent(input$remove_outliers, {
    df <- cleaned_data()
    before <- nrow(df)
    
    mean_val <- mean(df$VALUE, na.rm = TRUE)
    sd_val <- sd(df$VALUE, na.rm = TRUE)
    
    df <- df %>% filter(abs(VALUE - mean_val) <= 3 * sd_val)
    after <- nrow(df)
    cleaned_data(df)
    
    showNotification(
      paste("✅ Outliers supprimés :", before - after, "lignes supprimées"),
      type = "success",
      duration = 3
    )
  })
  
  # ===== RÉINITIALISATION =====
  observeEvent(input$reset_data, {
    cleaned_data(raw_data())
    showNotification("✅ Données réinitialisées", type = "info", duration = 3)
  })
  
  # ===== TAB IMPORTATION =====
  output$quick_preview <- renderDT({
    datatable(head(raw_data(), 10),
              options = list(pageLength = 10, dom = 't'),
              rownames = FALSE) %>%
      formatRound(columns = "VALUE", digits = 2)
  })
  
  # ===== TAB APERÇU =====
  output$full_preview <- renderDT({
    datatable(cleaned_data(),
              options = list(pageLength = 15, scrollX = TRUE),
              rownames = FALSE) %>%
      formatRound(columns = "VALUE", digits = 2)
  })
  
  output$data_structure <- renderPrint({
    str(cleaned_data())
  })
  
  output$variable_types <- renderTable({
    data.frame(
      Variable = names(cleaned_data()),
      Type = sapply(cleaned_data(), class),
      "Valeurs uniques" = sapply(cleaned_data(), function(x) length(unique(x)))
    )
  })
  
  # ===== TAB STATISTIQUES =====
  output$descriptive_stats <- renderTable({
    df <- cleaned_data()
    stats <- data.frame(
      Statistique = c("Moyenne", "Médiane", "Écart-type", "CV (%)", 
                      "Minimum", "Maximum", "Q1", "Q3", "IQR", "Asymétrie"),
      Valeur = c(
        round(mean(df$VALUE, na.rm = TRUE), 2),
        round(median(df$VALUE, na.rm = TRUE), 2),
        round(sd(df$VALUE, na.rm = TRUE), 2),
        round(sd(df$VALUE, na.rm = TRUE)/mean(df$VALUE, na.rm = TRUE)*100, 2),
        round(min(df$VALUE, na.rm = TRUE), 2),
        round(max(df$VALUE, na.rm = TRUE), 2),
        round(quantile(df$VALUE, 0.25, na.rm = TRUE), 2),
        round(quantile(df$VALUE, 0.75, na.rm = TRUE), 2),
        round(IQR(df$VALUE, na.rm = TRUE), 2),
        round(moments::skewness(df$VALUE, na.rm = TRUE), 4)
      )
    )
    stats
  })
  
  output$yearly_stats_clean <- renderDT({
    cleaned_data() %>%
      mutate(Year = year(DATE)) %>%
      group_by(Year) %>%
      summarise(
        Nombre = n(),
        Moyenne = round(mean(VALUE, na.rm = TRUE), 2),
        Médiane = round(median(VALUE, na.rm = TRUE), 2),
        `Écart-type` = round(sd(VALUE, na.rm = TRUE), 2),
        Minimum = round(min(VALUE, na.rm = TRUE), 2),
        Maximum = round(max(VALUE, na.rm = TRUE), 2),
        `Croissance (%)` = round((last(VALUE) - first(VALUE)) / first(VALUE) * 100, 2)
      ) %>%
      datatable(options = list(pageLength = 10, scrollX = TRUE), rownames = FALSE)
  })
  
  output$missing_stats <- renderTable({
    df <- cleaned_data()
    data.frame(
      Variable = names(df),
      `Valeurs manquantes` = sapply(df, function(x) sum(is.na(x))),
      `Pourcentage (%)` = sapply(df, function(x) round(sum(is.na(x))/nrow(df)*100, 2))
    )
  })
  
  # ===== TAB VISUALISATION =====
  output$series_plot <- renderPlotly({
    df <- cleaned_data()
    p <- ggplot(df, aes(x = DATE, y = VALUE)) +
      geom_line(color = "#daa520", size = 0.8) +
      geom_smooth(method = "loess", color = "red", se = TRUE, alpha = 0.2) +
      labs(title = "Évolution du Prix de l'Or",
           x = "Date", y = "Prix (USD/once)") +
      theme_minimal()
    ggplotly(p)
  })
  
  output$histogram_plot_clean <- renderPlotly({
    df <- cleaned_data()
    p <- ggplot(df, aes(x = VALUE)) +
      geom_histogram(aes(y = after_stat(density)), bins = 50,
                     fill = "#daa520", alpha = 0.7, color = "white") +
      geom_density(color = "red", size = 1) +
      labs(title = "Distribution des Prix", x = "Prix (USD/once)", y = "Densité") +
      theme_minimal()
    ggplotly(p)
  })
  
  output$boxplot_clean <- renderPlotly({
    df <- cleaned_data() %>%
      mutate(Year = year(DATE))
    
    p <- ggplot(df, aes(x = factor(Year), y = VALUE)) +
      geom_boxplot(fill = "#daa520", alpha = 0.7) +
      labs(title = "Distribution Annuelle", x = "Année", y = "Prix (USD/once)") +
      theme_minimal() +
      theme(axis.text.x = element_text(angle = 90, hjust = 1))
    
    ggplotly(p)
  })
  
  output$density_plot <- renderPlotly({
    df <- cleaned_data()
    
    # Décennies pour comparaison
    df$Decade <- floor(year(df$DATE)/10) * 10
    
    p <- ggplot(df, aes(x = VALUE, fill = factor(Decade))) +
      geom_density(alpha = 0.5) +
      labs(title = "Densité des Prix par Décennie",
           x = "Prix (USD/once)", y = "Densité",
           fill = "Décennie") +
      theme_minimal()
    
    ggplotly(p)
  })
  
  # ===== TAB NETTOYAGE =====
  output$clean_results <- renderUI({
    df_clean <- cleaned_data()
    df_raw <- raw_data()
    
    div(
      h5("📊 Résumé du nettoyage:"),
      tags$ul(
        tags$li(paste("Lignes initiales:", nrow(df_raw))),
        tags$li(paste("Lignes actuelles:", nrow(df_clean))),
        tags$li(paste("Lignes supprimées:", nrow(df_raw) - nrow(df_clean))),
        tags$li(paste("Pourcentage conservé:", round(nrow(df_clean)/nrow(df_raw)*100, 2), "%"))
      )
    )
  })
  
  output$clean_comparison <- renderTable({
    df_clean <- cleaned_data()
    df_raw <- raw_data()
    
    data.frame(
      Métrique = c("Moyenne", "Écart-type", "Minimum", "Maximum"),
      Avant = c(
        round(mean(df_raw$VALUE), 2),
        round(sd(df_raw$VALUE), 2),
        round(min(df_raw$VALUE), 2),
        round(max(df_raw$VALUE), 2)
      ),
      Après = c(
        round(mean(df_clean$VALUE), 2),
        round(sd(df_clean$VALUE), 2),
        round(min(df_clean$VALUE), 2),
        round(max(df_clean$VALUE), 2)
      ),
      Différence = c(
        round(mean(df_clean$VALUE) - mean(df_raw$VALUE), 2),
        round(sd(df_clean$VALUE) - sd(df_raw$VALUE), 2),
        round(min(df_clean$VALUE) - min(df_raw$VALUE), 2),
        round(max(df_clean$VALUE) - max(df_raw$VALUE), 2)
      )
    )
  })
  
  output$outliers_plot <- renderPlotly({
    df <- cleaned_data()
    mean_val <- mean(df$VALUE)
    sd_val <- sd(df$VALUE)
    
    df <- df %>%
      mutate(
        IsOutlier = abs(VALUE - mean_val) > 3 * sd_val,
        Type = ifelse(IsOutlier, "Outlier", "Normal")
      )
    
    p <- ggplot(df, aes(x = DATE, y = VALUE, color = Type)) +
      geom_point(alpha = 0.6, size = 1) +
      geom_hline(yintercept = mean_val, linetype = "dashed", color = "blue") +
      geom_hline(yintercept = mean_val + 3*sd_val, linetype = "dotted", color = "red") +
      geom_hline(yintercept = mean_val - 3*sd_val, linetype = "dotted", color = "red") +
      labs(title = "Détection des Outliers (3 sigma)",
           x = "Date", y = "Prix (USD/once)") +
      scale_color_manual(values = c("Normal" = "steelblue", "Outlier" = "red")) +
      theme_minimal()
    
    ggplotly(p)
  })
  
  # ===== TAB EXPORT =====
  output$export_info <- renderText({
    df <- cleaned_data()
    paste(nrow(df), "lignes,", ncol(df), "colonnes -", Sys.Date())
  })
  
  output$export_preview <- renderDT({
    datatable(head(cleaned_data(), 20),
              options = list(pageLength = 10, scrollX = TRUE),
              rownames = FALSE) %>%
      formatRound(columns = "VALUE", digits = 2)
  })
  
  output$download_csv <- downloadHandler(
    filename = function() {
      paste0("gold_data_cleaned_", Sys.Date(), ".csv")
    },
    content = function(file) {
      write.csv(cleaned_data(), file, row.names = FALSE)
    }
  )
  
  output$download_rds <- downloadHandler(
    filename = function() {
      paste0("gold_data_cleaned_", Sys.Date(), ".rds")
    },
    content = function(file) {
      saveRDS(cleaned_data(), file)
    }
  )
}

# ============================================
# LANCEMENT DE L'APPLICATION
# ============================================

# Vérifier que les données existent avant de lancer
gold_data <- tryCatch({
  read.csv("C:/Users/bouba/Desktop/Ts_project/Gold (1).csv", stringsAsFactors = FALSE)
}, error = function(e) {
  cat("⚠️ Erreur: Fichier non trouvé. Vérifiez le chemin.\n")
  cat("Chemin actuel:", getwd(), "\n")
  NULL
})

if(!is.null(gold_data)) {
  # Lancer l'application
  shinyApp(ui = ui, server = server)
} else {
  cat("\n========================================\n")
  cat("❌ IMPOSSIBLE DE LANCER L'APPLICATION\n")
  cat("========================================\n")
  cat("Vérifiez que le fichier 'Gold (1).csv' est présent dans:\n")
  cat("C:/Users/bouba/Desktop/Ts_project/\n")
  cat("\nOu modifiez le chemin dans le code.\n")
}
