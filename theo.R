library(ggplot2)
load("data/GermanCredit.rda")

nb_eval <- 100
error_matrix <- matrix(NA, nb_eval, 2)
colnames(error_matrix) <- c("MAX priori", "GLM")

# --- 1. INITIALISATION DES COMPTEURS (POUR LES 2 MODÈLES) ---
# Compteurs pour GLM
glm_counts <- c(VP=0, FP=0, VN=0, FN=0)
# Compteurs pour Max A Priori
max_counts <- c(VP=0, FP=0, VN=0, FN=0)

for (num_eval in 1:nb_eval) {
  
  # Découpage
  tr <- sample(1:nrow(GermanCredit), as.integer(0.7*nrow(GermanCredit)))
  train <- GermanCredit[tr,]
  test <- GermanCredit[-tr,]
  ytrue <- test$Class
  test_size <- nrow(test)
  
  # ==================== A. MAX A PRIORI ====================
  bads <- sum(train$Class == "Bad")
  goods <- sum(train$Class == "Good")
  
  # Prédiction naïve (tout le monde dans la classe majoritaire)
  if (bads > goods) {
    ypred_max = rep("Bad", test_size)
  } else {
    ypred_max = rep("Good", test_size)
  }
  
  # Calcul erreur
  error_matrix[num_eval, 1] <- sum(ytrue != ypred_max)/length(ypred_max)
  
  # Accumulation Confusion Max Priori
  max_counts['VP'] <- max_counts['VP'] + sum(ytrue=="Good" & ypred_max=="Good")
  max_counts['FP'] <- max_counts['FP'] + sum(ytrue=="Bad" & ypred_max=="Good")
  max_counts['VN'] <- max_counts['VN'] + sum(ytrue=="Bad" & ypred_max=="Bad")
  max_counts['FN'] <- max_counts['FN'] + sum(ytrue=="Good" & ypred_max=="Bad")
  
  
  # ==================== B. GLM ====================
  g <- glm(Class~ ., data=train, family=binomial)
  ypred_prob <- predict(g, newdata=test, type="response")
  ypred_glm <- ifelse(ypred_prob > 0.5, "Good", "Bad")
  
  # Calcul erreur
  error_matrix[num_eval, 2] <- sum(ytrue != ypred_glm)/length(ypred_glm)
  
  # Accumulation Confusion GLM
  glm_counts['VP'] <- glm_counts['VP'] + sum(ytrue=="Good" & ypred_glm=="Good")
  glm_counts['FP'] <- glm_counts['FP'] + sum(ytrue=="Bad" & ypred_glm=="Good")
  glm_counts['VN'] <- glm_counts['VN'] + sum(ytrue=="Bad" & ypred_glm=="Bad")
  glm_counts['FN'] <- glm_counts['FN'] + sum(ytrue=="Good" & ypred_glm=="Bad")
}

# --- 2. PRÉPARATION DES DONNÉES POUR LE GRAPHIQUE ---

# Fonction pour créer un dataframe propre à partir des compteurs
create_cm_data <- function(counts, model_name) {
  # Moyenne des comptes
  avg_counts <- round(counts / nb_eval)
  
  data.frame(
    Reference = factor(c("Good", "Bad", "Good", "Bad"), levels = c("Good", "Bad")),
    Prediction = factor(c("Good", "Good", "Bad", "Bad"), levels = c("Good", "Bad")),
    Freq = c(avg_counts['VP'], avg_counts['FP'], avg_counts['FN'], avg_counts['VN']), # Ordre important!
    Model = model_name
  )
}

# On crée les deux tableaux et on les colle ensemble
df_max <- create_cm_data(max_counts, "1. Max A Priori (Naïf)")
df_glm <- create_cm_data(glm_counts, "2. GLM (Logistique)")
df_final <- rbind(df_max, df_glm)

# --- 3. AFFICHAGE DU GRAPHIQUE COMPARATIF ---

ggplot(df_final, aes(x = Prediction, y = Reference, fill = Freq)) +
  geom_tile(color = "white") +
  geom_text(aes(label = Freq), color = "white", size = 8, fontface = "bold") +
  scale_fill_gradient(low = "#ffcccc", high = "#cc0000") +
  # C'est ici que la magie opère : on sépare par Modèle
  facet_wrap(~Model) + 
  labs(title = "Comparaison des Matrices de Confusion",
       subtitle = paste("Moyenne sur", nb_eval, "itérations"),
       x = "Prédiction",
       y = "Réalité") +
  theme_minimal() +
  theme(plot.title = element_text(hjust = 0.5, face="bold", size=16),
        strip.text = element_text(size=14, face="bold"), # Taille des titres de panneaux
        axis.text = element_text(size=12))

# --- 4. BOXPLOT DES ERREURS (Toujours utile) ---
boxplot(error_matrix, col=c("lightgray", "lightblue"),
        main="Comparaison des Taux d'Erreur Globaux", ylab="Taux d'erreur")
grid()