# 📊 Rapport Complet du Projet : Analyse et Modélisation des Prix de l'Or (1995-2016)

---

## 1. 🎯 Contexte et Objectifs du Projet

Ce projet vise à analyser l'évolution du prix de l'or sur la période **1995-2016** à partir de données journalières, et à développer des modèles de prévision robustes. Il s'articule autour de quatre applications Shiny complémentaires :

| Application | Rôle |
|---|---|
| **Data_prep.R** | Importation, nettoyage et exploration initiale des données |
| **Analyse.R** | Analyse exploratoire et décomposition de la série |
| **ARIMA-SARIMA.R** | Modélisation ARIMA/SARIMA avec interface interactive |
| **dashboard.R** | Tableau de bord complet intégrant ML et comparaison de modèles |

---

## 2. 📁 Données

### 2.1 Source et Structure
- **Fichier** : `Gold (1).csv`
- **Variables** : `DATE` (date journalière) et `VALUE` (prix de l'or en USD/once)
- **Période** : 3 janvier 1995 → 2016 (environ 22 ans)
- **Fréquence initiale** : journalière (jours ouvrés)
- **Volume** : plusieurs milliers d'observations

### 2.2 Préparation
- Conversion de `DATE` en format Date et `VALUE` en numérique
- **Agrégation mensuelle** : moyenne des prix par mois → série `gold_monthly_ts` de fréquence 12
- **Séparation train/test** : 80% entraînement (1995-2013, ~228 mois) / 20% test (2014-2016, ~57 mois)

---

## 3. 🔍 Analyse Exploratoire (Analyse.R)

### 3.1 Visualisations produites
1. **Série temporelle** : évolution du prix avec tendance haussière marquée
2. **Histogramme + densité** : distribution des prix (asymétrie à droite)
3. **Boxplots annuels** : mise en évidence de l'augmentation de la variance au fil du temps

### 3.2 Décomposition de la série
- **Décomposition additive** et **multiplicative** (cette dernière plus appropriée car la variance croît avec le niveau)
- **Composantes extraites** :
  - **Tendance** : croissance forte, notamment après 2008
  - **Saisonnalité** : cycle annuel détectable
  - **Résidus** : bruit blanc autour de zéro

### 3.3 Constats clés
- Tendance haussière sur le long terme
- Volatilité accrue à partir de 2008 (crise financière)
- Saisonnalité annuelle présente
- Série **non stationnaire** en niveau (nécessite différenciation)

---

## 4. ⚖️ Tests de Stationnarité (dashboard.R)

| Test | Série brute | Série différenciée |
|---|---|---|
| **ADF** (H0 : racine unitaire) | p-value > 0.05 → **Non stationnaire** | p-value < 0.05 → **Stationnaire** |
| **KPSS** (H0 : stationnaire) | p-value < 0.05 → **Non stationnaire** | p-value > 0.05 → **Stationnaire** |

**Conclusion** : la différenciation d'ordre 1 (d=1) rend la série stationnaire → justifie l'usage d'ARIMA/SARIMA avec d=1.

Les graphiques **ACF/PACF** (bruts et différenciés) confirment ces diagnostics et guident le choix des ordres p, q, P, Q.

---

## 5. 🤖 Modélisation ARIMA/SARIMA (ARIMA-SARIMA.R)

### 5.1 Modèles entraînés
- **Auto ARIMA** : `auto.arima(train, seasonal = FALSE)` — sélection automatique (stepwise, ML)
- **Auto SARIMA** : `auto.arima(train, seasonal = TRUE)` — capture la saisonnalité annuelle
- **Modèle manuel** : paramètres p, d, q, P, D, Q, période configurables via l'interface

### 5.2 Fonctionnalités de l'application
- Entraînement interactif avec notifications
- Affichage des résumés (`summary`) et ordres sélectionnés
- **Diagnostic des résidus** : graphique des résidus, ACF, histogramme, test de Ljung-Box
- **Prévisions** avec horizon et niveau de confiance ajustables

### 5.3 Diagnostic
- **Test de Ljung-Box** : vérifie l'indépendance des résidus (H0 : bruit blanc)
- **ACF des résidus** : détection de corrélations résiduelles
- Interprétation automatique (✅/❌) selon la p-value

---

## 6. 🧠 Modèles Machine Learning (dashboard.R)

En plus des modèles classiques, le dashboard intègre des modèles ML avec **ingénierie de features** :

### 6.1 Features construites
- **Lags** : 1, 2, 3, 6, 12 mois
- **Moyennes mobiles** : MA3, MA6, MA12
- **Tendance** (index temporel) et **Mois** (saisonnalité)

### 6.2 Modèles comparés

| Modèle | Type | Configuration |
|---|---|---|
| **ARIMA** | Statistique | auto.arima, sans saisonnalité |
| **SARIMA** | Statistique | auto.arima, avec saisonnalité |
| **ETS** | Lissage exponentiel | `ets()` |
| **Random Forest** | ML | 300 arbres, importance des variables |
| **XGBoost** | ML | eta=0.05, max_depth=6, 150 rounds |
| **SVM** | ML | noyau radial, cost=10, gamma=0.1 |
| **Naïve** | Baseline | dernière valeur connue |

### 6.3 Évaluation
Métriques calculées sur le jeu de test :
- **MAE** (erreur absolue moyenne)
- **RMSE** (racine de l'erreur quadratique moyenne)
- **MAPE** (erreur absolue moyenne en pourcentage)
- **AICc / BIC** pour les modèles statistiques

Les modèles sont classés par **RMSE croissant** pour identifier le meilleur.

---

## 7. 📈 Prévisions

### 7.1 Dans ARIMA-SARIMA.R
- Sélection du modèle (Auto ARIMA / Auto SARIMA)
- Horizon : 1 à 24 mois
- Niveau de confiance : 80% à 99%
- Visualisation interactive (plotly) + tableau des prévisions avec bornes inf/sup

### 7.2 Dans dashboard.R
- Modèles disponibles : SARIMA, Random Forest, XGBoost, ETS
- Horizon : 1 à 36 mois
- Graphique avec intervalle de confiance (ribbon)
- Tableau détaillé des prévisions

---

## 8. 📊 Comparaison des Modèles (dashboard.R)

### 8.1 Visualisations
- **Tableau DT** avec mise en forme conditionnelle (color bar sur RMSE)
- **Barplot comparatif** MAE/RMSE/MAPE par modèle
- **Radar des performances** (plotly)
- **Graphique des prédictions** des 3 meilleurs modèles vs réel

### 8.2 Sélection du meilleur modèle
Le meilleur modèle est automatiquement identifié (RMSE minimal) et affiché dans :
- L'onglet Comparaison
- L'onglet Rapport (synthèse)

---

## 9. 🖥️ Architecture des Applications Shiny

### 9.1 Data_prep.R — 6 onglets
1. **Importation** : infos fichier, aperçu rapide
2. **Aperçu** : données complètes, structure, types
3. **Statistiques** : descriptives, par année, valeurs manquantes
4. **Visualisation** : série, histogramme, boxplot, densité par décennie
5. **Nettoyage** : suppression NA, outliers (3σ), réinitialisation
6. **Export** : téléchargement CSV et RDS

### 9.2 ARIMA-SARIMA.R — 6 onglets
1. **Modèles Auto** : Auto ARIMA et Auto SARIMA
2. **Modèles Manuels** : paramétrage complet + prévisions
3. **Comparaison** : tableau + graphique + meilleur modèle
4. **Diagnostic** : résidus, ACF, Ljung-Box, histogramme
5. **Prévisions** : paramètres + graphique + tableau
6. **Résultats** : synthèse, performances, recommandations

### 9.3 dashboard.R — 11 onglets
1. **Accueil** : valueBoxes (moyenne, max, min), résumé projet, stats clés
2. **Série Temporelle** : évolution + rendements journaliers + distribution
3. **Analyse Exploratoire** : histogramme, boxplot annuel, corrélation MA
4. **Décomposition** : additive/multiplicative + composantes individuelles
5. **Stationnarité** : tests ADF/KPSS + ACF/PACF bruts et différenciés
6. **ARIMA/SARIMA** : sélection, paramètres manuels, résidus, prévisions
7. **Machine Learning** : RF (importance), XGBoost, SVM, prédictions comparées
8. **Comparaison** : tableau, barplot, radar, meilleurs modèles
9. **Prévisions** : paramètres, graphique avec IC, tableau
10. **Rapport** : synthèse + téléchargement CSV
11. **Données** : données brutes, stats détaillées, stats annuelles

---

## 10. 🎨 Design et Expérience Utilisateur

- **Thème** : shinydashboard skin "yellow" avec couleurs or (#b8860b, #daa520)
- **Interactivité** : graphiques plotly (zoom, tooltip, survol)
- **Tableaux** : DT avec pagination, recherche, mise en forme
- **Notifications** : retour utilisateur sur les actions (succès/erreur)
- **Responsive** : boxes et fluidRow adaptatifs
- **Personnalisation** : thème de couleurs, période d'analyse, niveau de confiance

---

## 11. 📌 Résultats et Recommandations

### 11.1 Principaux résultats
- La série du prix de l'or est **non stationnaire** en niveau, stationnaire après différenciation d'ordre 1
- **SARIMA** capture mieux la structure (tendance + saisonnalité) qu'ARIMA simple
- Les modèles ML (**XGBoost**, Random Forest) offrent des performances compétitives grâce aux features de lags et moyennes mobiles
- La **volatilité** augmente fortement après 2008

### 11.2 Recommandations
- ✅ Utiliser **SARIMA** pour les prévisions à court/moyen terme (interprétable, IC fiables)
- ✅ **XGBoost** pour des prévisions ponctuelles performantes (mais moins d'IC)
- ✅ **Combiner** les modèles (ensemble) pour des prévisions robustes
- ✅ Toujours **valider** sur le jeu de test avant déploiement
- ⚠️ Attention aux **outliers** et à la **non-stationnarité** de la variance

---

## 12. 🛠️ Technologies Utilisées

| Catégorie | Packages |
|---|---|
| **Shiny** | shiny, shinydashboard, shinythemes |
| **Visualisation** | ggplot2, plotly, DT |
| **Séries temporelles** | forecast, tseries, zoo |
| **Machine Learning** | randomForest, xgboost, e1071 |
| **Manipulation** | tidyverse, lubridate |
| **Autres** | prophet (préparé), moments |

---

## 13. 📝 Conclusion

Ce projet constitue une **plateforme complète d'analyse de séries temporelles** appliquée au prix de l'or. Il couvre l'ensemble du pipeline : **importation → nettoyage → exploration → stationnarité → modélisation (statistique et ML) → évaluation → prévision → reporting**. L'architecture modulaire (4 applications Shiny) permet une utilisation pédagogique et professionnelle, avec une interface riche et interactive.

Les résultats confirment la supériorité des approches capturant tendance et saisonnalité (SARIMA) et la pertinence des méthodes ML pour des prévisions alternatives, ouvrant la voie à des **approches hybrides** pour des prévisions encore plus robustes.

---

*Rapport généré le 8 décembre 2026 — Projet Ts_project / Analyse des Prix de l'Or 1995-2016*
