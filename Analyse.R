# ============================================
# ANALYSE EXPLORATOIRE
# ============================================

# Graphique de la série temporelle
p1 <- ggplot(gold_data, aes(x = DATE, y = VALUE)) +
  geom_line(color = "darkgoldenrod3", size = 0.8) +
  labs(title = "Évolution du Prix de l'Or (1995-2016)",
       x = "Date", y = "Prix (USD/once)") +
  theme_minimal() +
  theme(plot.title = element_text(hjust = 0.5, face = "bold"))

ggplotly(p1)

# Distribution des prix
p2 <- ggplot(gold_data, aes(x = VALUE)) +
  geom_histogram(aes(y = after_stat(density)), bins = 50, 
                 fill = "darkgoldenrod3", alpha = 0.7) +
  geom_density(color = "red", linewidth = 1) +
  labs(title = "Distribution des Prix de l'Or",
       x = "Prix (USD/once)", y = "Densité") +
  theme_minimal()

ggplotly(p2)

# Boxplot par année (pour voir l'évolution de la variance)
gold_data$Year <- year(gold_data$DATE)
p3 <- ggplot(gold_data, aes(x = factor(Year), y = VALUE)) +
  geom_boxplot(fill = "darkgoldenrod3", alpha = 0.7) +
  labs(title = "Distribution Annuelle des Prix de l'Or",
       x = "Année", y = "Prix (USD/once)") +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 90, hjust = 1))

ggplotly(p3)

# DÉCOMPOSITION DE LA SÉRIE
# Agréger par mois pour une meilleure visualisation de la saisonnalité
gold_monthly <- gold_data %>%
  mutate(Month = floor_date(DATE, "month")) %>%
  group_by(Month) %>%
  summarise(VALUE = mean(VALUE, na.rm = TRUE))

gold_monthly_ts <- ts(gold_monthly$VALUE, 
                      start = c(1995, 1), 
                      frequency = 12)

# Décomposition additive
decomp_add <- decompose(gold_monthly_ts, type = "additive")
plot(decomp_add)

# Décomposition multiplicative (plus appropriée si la variance augmente avec le niveau)
decomp_mult <- decompose(gold_monthly_ts, type = "multiplicative")
plot(decomp_mult)

# Extraction des composantes
trend <- decomp_mult$trend
seasonal <- decomp_mult$seasonal
random <- decomp_mult$random

# Visualisation interactive de la décomposition
decomp_df <- data.frame(
  Date = as.Date(time(decomp_mult$trend)),
  Original = as.numeric(gold_monthly_ts),
  Trend = as.numeric(trend),
  Seasonal = as.numeric(seasonal),
  Random = as.numeric(random)
)

p4 <- ggplot(decomp_df, aes(x = Date)) +
  geom_line(aes(y = Original, color = "Original"), alpha = 0.5) +
  geom_line(aes(y = Trend, color = "Tendance"), size = 1) +
  labs(title = "Série Originale vs Tendance",
       x = "Date", y = "Prix moyen mensuel (USD/once)") +
  scale_color_manual(values = c("Original" = "gray50", "Tendance" = "red")) +
  theme_minimal()

ggplotly(p4)

# Composante saisonnière
p5 <- ggplot(decomp_df[1:36, ], aes(x = Date, y = Seasonal)) +
  geom_line(color = "blue", size = 1) +
  geom_point(color = "blue", size = 1.5) +
  labs(title = "Composante Saisonnière (3 premières années)",
       x = "Date", y = "Effet saisonnier") +
  theme_minimal()

ggplotly(p5)