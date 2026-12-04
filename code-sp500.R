#bibliothèques
library(dplyr)
library(stringr)
library(corrplot)
library(ggplot2)
library(tidyr)
library(zoo)
library(gridExtra)

# ----------------------------------------------------------------------------
# 1. IMPORTATION DES DONNÉES
# ----------------------------------------------------------------------------

df_action <- read.csv("S&P 500 Historical Data.csv")
df_dollar <- read.csv("US Dollar Index Historical Data.csv")
df_10ans <- read.csv("United States 10-Year Bond Yield Historical Data.csv")
df_vix <- read.csv("CBOE Volatility Index Historical Data.csv")

# Nettoyage : suppression des virgules (format américain)
df_action$Pricesp <- as.numeric(gsub(",", "", df_action$Pricesp))

# ----------------------------------------------------------------------------
# 2. FONCTION DE TRANSFORMATION EN LOG-RENTABILITÉS
# ----------------------------------------------------------------------------

lg <- function(df){
  df_log <- df %>%
    mutate(Date = as.Date(Date, format = "%m/%d/%Y")) %>%
    arrange(Date) %>%
    transmute(
      Date = Date, 
      across(starts_with("Price"), 
             ~ log(. / lag(.)), 
             .names = "log{.col}") 
    ) %>%
    na.omit()
  
  return(df_log)
}

# appel de la fonction
df_log <- lg(df_action)
df_dollar <- lg(df_dollar)
df_10ans <- lg(df_10ans)
df_vix <- lg(df_vix)

# ----------------------------------------------------------------------------
# 3. FUSION DES DATASETS
# ----------------------------------------------------------------------------
# On fusionne tous les datasets par date (intersection des dates communes)
data_final1 <- merge(df_log, df_dollar, by = "Date", all = FALSE)
data_final2 <- merge(data_final1, df_10ans, by = "Date", all = FALSE)
data_final <- merge(data_final2, df_vix, by = "Date", all = FALSE)

cat("\n=== DIMENSIONS DU DATASET FINAL ===\n")
cat("Nombre d'observations :", nrow(data_final), "\n")
cat("Nombre de variables :", ncol(data_final), "\n\n")

# ----------------------------------------------------------------------------
# 4. PRÉPARATION DES VARIABLES POUR LA MODÉLISATION
# ----------------------------------------------------------------------------
# Création d'un dataset propre avec noms explicites
data_model <- data_final %>%
  select(
    Date, 
    Y = logPricesp,            
    X1 = logPriceoracle,        
    X2 = logPricecaterpillar,    
    X3 = logPricedisney,
    X4 = logPricewalmart,       
    X5 = logPricegoldman,       
    X6 = logPriceexxon,          
    X7 = logPricehome,           
    X8 = logPricedollar,         
    X9 = logPrice10ans,          
    X10 = logPricevix  )


# Extraction des variables individuelles (pour compatibilité avec ancien code)
Y <- data_model$Y
X1 <- data_model$X1
X2 <- data_model$X2
X3 <- data_model$X3
X4 <- data_model$X4
X5 <- data_model$X5
X6 <- data_model$X6
X7 <- data_model$X7
X8 <- data_model$X8
X9 <- data_model$X9
X10 <- data_model$X10

# ============================================================================
# PARTIE I : ANALYSE EXPLORATOIRE
# ============================================================================

# ----------------------------------------------------------------------------
# 1.1 RELATION VIX vs S&P 500 (Régression simple)
# ----------------------------------------------------------------------------
cat("\n=== RÉGRESSION : VIX → S&P 500 ===\n")
result_vix <- lm(Y ~ X10)
summary(result_vix)

# Graphique VIX vs S&P
data_graph_vix <- data.frame(VIX = X10, SP500 = Y)
ggplot(data_graph_vix, aes(x = VIX, y = SP500)) +
  geom_point(alpha = 0.5, color = "steelblue", size = 2) +
  geom_smooth(method = "lm", color = "firebrick", fill = "grey", linewidth = 0.7) +
  theme_minimal() +
  labs(
    title = "Impact de la Volatilité (VIX) sur le S&P 500",
    subtitle = "Corrélation négative forte : Quand la peur monte, le marché baisse",
    x = "Log-Rentabilité du VIX",
    y = "Log-Rentabilité du S&P 500",
    caption = "Source : Données Investing.com"
  ) +
  theme(plot.title = element_text(face = "bold", size = 14))

# Identification des pics de volatilité
cat("\nMax VIX :", max(data_model$X10), "à la date :", 
    as.character(data_model$Date[which.max(data_model$X10)]), "\n")
cat("Max S&P :", max(data_model$Y), "à la date :", 
    as.character(data_model$Date[which.max(data_model$Y)]), "\n")

#Table de contingence
data_contingence <- data.frame(
  SP500_Dir = ifelse(data_model$Y > 0, "Hausse", "Baisse"),
  VIX_Dir = ifelse(data_model$X10 > 0, "Hausse", "Baisse")
)

table_croisee <- table(data_contingence$VIX_Dir, data_contingence$SP500_Dir)
names(dimnames(table_croisee)) <- c("Mouvement du VIX", "Mouvement du S&P 500")

print("=== TABLE DE CONTINGENCE ===")
print(table_croisee)
table_pct <- round(prop.table(table_croisee, 1) * 100, 2)

print("=== PROBABILITÉS CONDITIONNELLES (%) ===")
print(table_pct)

#Test du Chi 2 
chisq_result <- chisq.test(table_croisee)
print(chisq_result)

# ----------------------------------------------------------------------------
# 1.2 MATRICE DE CORRÉLATION
# ----------------------------------------------------------------------------
cat("\n=== MATRICE DE CORRÉLATION ===\n")
matrice_cor <- cor(cbind(Y,X1,X2,X3,X4,X5,X6,X7,X8,X9,X10)) 

par(mfrow = c(1, 1)) 
corrplot(matrice_cor, 
         method = "color",      
         type = "upper",         
         addCoef.col = "black",
         tl.col = "black",    
         tl.srt = 45,           
         diag = FALSE,
         title = "Corrélations entre variables",
         mar = c(0,0,2,0))

# ----------------------------------------------------------------------------
#  CORRÉLATIONS GLISSANTES PAR SECTEUR
# ----------------------------------------------------------------------------
cat("\n=== CORRÉLATIONS GLISSANTES (Fenêtre 60 jours) ===\n")

window_width <- 60

# Fonction pour calculer corrélation glissante
calc_roll_cor <- function(data, x_col, y_col) {
  rollapply(data[, c(y_col, x_col)], width = window_width,
            function(m) cor(m[,1], m[,2]), by.column = FALSE, fill = NA)
}

# Calcul pour tous les secteurs
df_all_sectors <- data.frame(
  Date = data_model$Date,
  Tech_Oracle = calc_roll_cor(data_model, "X1", "Y"),
  Industrie_Caterpillar = calc_roll_cor(data_model, "X2", "Y"),
  Com_Disney = calc_roll_cor(data_model, "X3", "Y"),
  ConsoBase_Walmart = calc_roll_cor(data_model, "X4", "Y"),
  Finance_Goldman = calc_roll_cor(data_model, "X5", "Y"),
  Energie_Exxon = calc_roll_cor(data_model, "X6", "Y"),
  ConsoDiscret_HomeDepot = calc_roll_cor(data_model, "X7", "Y")
)

# Format long pour ggplot
df_long_all <- df_all_sectors %>%
  pivot_longer(cols = -Date, names_to = "Secteur", values_to = "Correlation") %>%
  na.omit()

ggplot(df_long_all, aes(x = Date, y = Correlation, color = Secteur)) +
  geom_line(linewidth = 1, alpha = 0.8) +
  geom_hline(yintercept = 0, linetype = "dashed", color = "black") +
  theme_minimal() +
  labs(
    title = "Évolution des corrélations sectorielles avec le S&P 500",
    subtitle = "Fenêtre glissante de 60 jours",
    y = "Corrélation",
    x = "Date",
    color = "Secteurs"
  ) +
  theme(legend.position = "bottom", legend.title = element_text(face="bold")) +
  scale_color_brewer(palette = "Dark2")

# ----------------------------------------------------------------------------
# 1.5 IDENTIFICATION DES DATES EXTRÊMES
# ----------------------------------------------------------------------------
cat("\n=== DATES DES VALEURS EXTRÊMES ===\n")

max(df_log$logPricedisney)
df_log$Date[which.max(df_log$logPricedisney)]

max(df_log$logPricecaterpillar)
df_log$Date[which.max(df_log$logPricecaterpillar)]

max(df_log$logPriceexxon)
df_log$Date[which.max(df_log$logPriceexxon)]

max(df_log$logPricegoldman)
df_log$Date[which.max(df_log$logPricegoldman)]

max(df_log$logPricehome)
df_log$Date[which.max(df_log$logPricehome)]

max(df_log$logPriceoracle)
df_log$Date[which.max(df_log$logPriceoracle)]

max(df_log$logPricewalmart)
df_log$Date[which.max(df_log$logPricewalmart)]

min(df_log$logPricedisney)
df_log$Date[which.min(df_log$logPricedisney)]

min(df_log$logPricecaterpillar)
df_log$Date[which.min(df_log$logPricecaterpillar)]

min(df_log$logPriceexxon)
df_log$Date[which.min(df_log$logPriceexxon)]

min(df_log$logPricegoldman)
df_log$Date[which.min(df_log$logPricegoldman)]


min(df_log$logPricehome)
df_log$Date[which.min(df_log$logPricehome)]

min(df_log$logPriceoracle)
df_log$Date[which.min(df_log$logPriceoracle)]

min(df_log$logPricewalmart)
df_log$Date[which.min(df_log$logPricewalmart)]

# ============================================================================
# PARTIE II : MODÉLISATION PAR RÉGRESSION LINÉAIRE
# ============================================================================

# ----------------------------------------------------------------------------
# 2.2 MODÈLE DE REGRESSIONS
# ----------------------------------------------------------------------------
result <- lm(Y~X1+X2+X3+X4+X5+X6+X7+X8+X9+X10)
summary(result)

result2 <- lm(Y~X8+X9+X10)
summary(result2)

result3 <- lm(Y~X1+X2+X3+X4+X5+X6+X7)
summary(result3)

result_final <- lm(Y ~ X1 + X2 + X3 + X4 + X5 + X7 + X10)
summary(result_final)

modele_optimal <- step(result, direction = "both")

# Affiche le résumé du "gagnant"
summary(modele_optimal)

# ----------------------------------------------------------------------------
# 2.1 MODÈLES SIMPLES (Régressions univariées)
# ----------------------------------------------------------------------------
cat("\n\n=== RÉGRESSIONS SIMPLES (1 variable à la fois) ===\n")

result1 <- lm(Y~X1)
result2 <- lm(Y~X2)
result3 <- lm(Y~X3)
result4 <- lm(Y~X4)
result5 <- lm(Y~X5)
result6 <- lm(Y~X6)
result7 <- lm(Y~X7)

par(mfrow = c(3, 3)) 

plot(X1,Y, main = "Oracle")
abline(result1, col="red") 
plot(X2,Y, main = "Caterpillar")
abline(result2, col="red") 
plot(X3,Y,  main = "Disney")
abline(result3, col="red") 
plot(X4,Y,  main = "Walmart")
abline(result4, col="red") 
plot(X5,Y ,  main = "Goldman")
abline(result5, col="red") 
plot(X6,Y ,  main = "Exxon")
abline(result6, col="red") 
plot(X7,Y ,  main = "Home Depot")
abline(result7, col="red")

# ============================================================================
# PARTIE III : DIAGNOSTIC DU MODÈLE
# ============================================================================

# ----------------------------------------------------------------------------
# 3.1 ANALYSE DES RÉSIDUS
# ----------------------------------------------------------------------------
cat("\n\n=== ANALYSE DES RÉSIDUS ===\n")

sigma <- sqrt(sum(result_final$residuals^2) / (length(Y) - length(coef(result_final))))
cat("Écart-type des résidus (sigma) :", round(sigma, 6), "\n")

# Identification des outliers (au-delà de ±2*sigma)
outliers_indices <- which(abs(result_final$residuals) > 2 * sigma)
cat("Nombre d'outliers détectés :", length(outliers_indices), "\n")
cat("Pourcentage d'outliers :", round(100 * length(outliers_indices) / length(Y), 2), "%\n")

# Graphique des résidus
par(mfrow = c(1, 1)) 
N <- length(Y)
couleur <- rep("purple", N)
couleur[outliers_indices] <- "red"

plot(result_final$residuals, col = couleur, pch = 19,
     main = "Résidus avec détection des outliers (±2σ)",
     ylab = "Résidus", xlab = "Observation")
abline(h = 2 * sigma, lty = 2, col = "blue", lwd = 2)
abline(h = -2 * sigma, lty = 2, col = "blue", lwd = 2)
abline(h = 0, col = "red", lwd = 2)
legend("topright", legend = c("Résidus normaux", "Outliers", "Limites ±2σ"), 
       col = c("purple", "red", "blue"), pch = c(19, 19, NA), lty = c(NA, NA, 2))

# ----------------------------------------------------------------------------
# 3.2 TEST DE NORMALITÉ DES RÉSIDUS
# ----------------------------------------------------------------------------
cat("\n=== TEST DE NORMALITÉ (KOLMOGOROV-SMIRNOV) ===\n")

hist(result_final$residuals, prob = TRUE, 
     col = colorRampPalette(c("lightblue", "purple"))(30),
     border = "white",
     main = 'Distribution des résidus',
     xlab = "Résidus", ylab = "Densité")
curve(dnorm(x, mean(result_final$residuals), sd(result_final$residuals)),
      col = "purple", add = TRUE, lwd = 2)
legend("topright", legend = "Loi normale théorique", col = "purple", lwd = 2)

ks_test <- ks.test(result_final$residuals, "pnorm", 
                   mean(result_final$residuals), sd(result_final$residuals))
print(ks_test)

# ============================================================================
# PARTIE IV : PRÉDICTION ET VALIDATION
# ============================================================================

# ----------------------------------------------------------------------------
# 4.1 PRÉDICTION "NAÏVE" (Avec données du même jour - NON RÉALISTE)
# ----------------------------------------------------------------------------
cat("\n\n=== PRÉDICTION NAÏVE (Données contemporaines) ===\n")

n <- nrow(data_model)
taille_fenetre <- 60
Y_reel_naive <- NULL
Y_pred_naive <- NULL
Date_test_naive <- NULL

for (i in 1:(n - taille_fenetre)) {
  base_apprentissage <- data_model[i:(i + taille_fenetre - 1), ]
  base_test <- data_model[i + taille_fenetre, ]
  
  modele_naive <- lm(Y ~ X1 + X2 + X3 + X4 + X5 + X7 + X10, data = base_apprentissage)
  prediction <- predict(modele_naive, newdata = base_test)
  
  Y_reel_naive <- c(Y_reel_naive, base_test$Y)
  Y_pred_naive <- c(Y_pred_naive, prediction)
  Date_test_naive <- c(Date_test_naive, base_test$Date)
}

resultats_naive <- data.frame(
  Date = as.Date(Date_test_naive),
  Y_reel = Y_reel_naive,
  Y_pred = Y_pred_naive
)

base_initiale <- 100
resultats_naive$Prix_Reel_Indice <- base_initiale * exp(cumsum(resultats_naive$Y_reel))
resultats_naive$Prix_Pred_Indice <- base_initiale * exp(cumsum(resultats_naive$Y_pred))

ggplot(resultats_naive, aes(x = Date)) +
  geom_line(aes(y = Prix_Reel_Indice, color = "S&P 500 Réel"), linewidth = 0.8) +
  geom_line(aes(y = Prix_Pred_Indice, color = "S&P 500 Prédit"), linewidth = 0.8) +
  scale_color_manual(values = c("S&P 500 Réel" = "black", "S&P 500 Prédit" = "red")) +
  theme_minimal() +
  labs(title = "Trajectoire du S&P 500 : Réalité vs Modèle (NAÏF)",
       subtitle = "Prédiction avec données contemporaines (non réaliste)",
       y = "Valeur de l'indice (base 100)", x = "Date", color = "") +
  theme(legend.position = "top")


# ----------------------------------------------------------------------------
# 4.2 PRÉDICTION RÉALISTE (Avec données de J-1 - LAGGED)
# ----------------------------------------------------------------------------
cat("\n=== PRÉDICTION RÉALISTE (Données décalées J-1) ===\n")

data_model_lagged <- data_model %>%
  mutate(
    Y = Y,
    X1_hier = lag(X1),
    X2_hier = lag(X2),
    X3_hier = lag(X3),
    X4_hier = lag(X4),
    X5_hier = lag(X5),
    X7_hier = lag(X7),
    X10_hier = lag(X10)
  ) %>%
  na.omit()

n <- nrow(data_model_lagged)
Y_reel <- NULL
Y_pred <- NULL
Date_test <- NULL

for (i in 1:(n - taille_fenetre)) {
  base_apprentissage <- data_model_lagged[i:(i + taille_fenetre - 1), ]
  base_test <- data_model_lagged[i + taille_fenetre, ]
  
  modele_lagged <- lm(
    Y ~ X1_hier + X2_hier + X3_hier + X4_hier + X5_hier + X7_hier + X10_hier,
    data = base_apprentissage
  )
  
  prediction <- predict(modele_lagged, newdata = base_test)
  
  Y_reel <- c(Y_reel, base_test$Y)
  Y_pred <- c(Y_pred, prediction)
  Date_test <- c(Date_test, base_test$Date)
}

resultats_trader <- data.frame(
  Date = as.Date(Date_test),
  Y_reel = Y_reel,
  Y_pred = Y_pred
)

resultats_trader$Prix_Reel_Indice <- base_initiale * exp(cumsum(resultats_trader$Y_reel))
resultats_trader$Prix_Pred_Indice <- base_initiale * exp(cumsum(resultats_trader$Y_pred))

ggplot(resultats_trader, aes(x = Date)) +
  geom_line(aes(y = Prix_Reel_Indice, color = "S&P 500 Réel"), linewidth = 0.8) +
  geom_line(aes(y = Prix_Pred_Indice, color = "Prédiction (Lagged)"), linewidth = 0.8) +
  scale_color_manual(values = c("S&P 500 Réel" = "black", "Prédiction (Lagged)" = "blue")) +
  theme_minimal() +
  labs(title = "Trajectoire Réaliste du S&P 500",
       subtitle = "Prédiction basée uniquement sur les données de J-1",
       y = "Valeur de l'indice (base 100)", x = "Date", color = "") +
  theme(legend.position = "top")

rmse_global <- sqrt(mean((resultats_trader$Y_pred - resultats_trader$Y_reel)^2))
print(paste("RMSE Global :", rmse_global))

# ----------------------------------------------------------------------------
# 4.3 COMPARAISON PÉRIODE CALME vs PÉRIODE CRISE
# ----------------------------------------------------------------------------
cat("\n=== COMPARAISON CALME vs CRISE ===\n")

date_debut_calme <- as.Date("2024-01-01")
date_fin_calme   <- as.Date("2024-06-01")
date_debut_crise <- as.Date("2025-03-10")
date_fin_crise   <- as.Date("2025-05-12")

zoom_calme <- resultats_trader %>%
  filter(Date >= date_debut_calme & Date <= date_fin_calme)

zoom_crise <- resultats_trader %>%
  filter(Date >= date_debut_crise & Date <= date_fin_crise)

cor_calme <- cor(zoom_calme$Y_reel, zoom_calme$Y_pred)
cor_crise <- cor(zoom_crise$Y_reel, zoom_crise$Y_pred)

cat("Corrélation Période Calme :", round(cor_calme, 3), "\n")
cat("Corrélation Période Crise :", round(cor_crise, 3), "\n")

p1 <- ggplot(zoom_calme, aes(x = Date)) +
  geom_line(aes(y = Prix_Reel_Indice, color = "Réel"), linewidth = 1) +
  geom_line(aes(y = Prix_Pred_Indice, color = "Prédiction"), linewidth = 1, linetype = "dashed") +
  scale_color_manual(values = c("Réel" = "black", "Prédiction" = "blue")) +
  theme_minimal() +
  labs(title = paste0("PÉRIODE CALME (Corr: ", round(cor_calme, 2), ")"),
       subtitle = "Jan 2024 - Juin 2024",
       y = "Prix Indice", x = "", color = "") +
  theme(legend.position = "none")

p2 <- ggplot(zoom_crise, aes(x = Date)) +
  geom_line(aes(y = Prix_Reel_Indice, color = "Réel"), linewidth = 1) +
  geom_line(aes(y = Prix_Pred_Indice, color = "Prédiction"), linewidth = 1, linetype = "dashed") +
  scale_color_manual(values = c("Réel" = "black", "Prédiction" = "red")) +
  theme_minimal() +
  labs(title = paste0("PÉRIODE CRISE (Corr: ", round(cor_crise, 2), ")"),
       subtitle = "Mars 2025 - Mai 2025 (Crise)",
       y = "Prix Indice", x = "", color = "") +
  theme(legend.position = "bottom")

grid.arrange(p1, p2, ncol = 2)







