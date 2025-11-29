

load("data/GermanCredit.rda")

nb_eval <- 100
nb_classif <- 2 
error_matrix <- matrix(NA, nb_eval, nb_classif)
colnames(error_matrix) <- c("MAX priori", "GLM")

levels(GermanCredit$Purpose)

for (num_eval in 1:nb_eval) {
  
  tr <- sample(1:nrow(GermanCredit), as.integer(0.7*nrow(GermanCredit)))
  train <- GermanCredit[tr,]
  test <- GermanCredit[-tr,]
  ytrue <- test$Class
  train_size <- nrow(train)
  test_size <- nrow(test)
  
  ###################### Max à priori ###################### 
  
  bads <- sum(train$Class == "Bad")
  goods <- sum(train$Class == "Good")
  
  if (bads > goods) {
    ypred = rep("Bad", test_size)
  } else {
    ypred = rep("Good", test_size)
  } 
  
  VP <- sum(ytrue=="Good" & ypred=="Good")
  FP <- sum(ytrue=="Bad" & ypred=="Good")
  VN <- sum(ytrue=="Bad" & ypred=="Bad")
  FN <- sum(ytrue=="Good" & ypred=="Bad")
  VP/(VP + FN) # taux de vrais positifs LOO 
  FP/(FP + VN) # taux de faux positifs LOO
  
  sum(ytrue == ypred)/length(ypred)
  
  error <- sum(ytrue != ypred)/length(ypred)
  
  error_matrix[num_eval, 1] <- error
  
  
  ###################### GLM ###################### 
  
  g <- glm(Class~ ., data = train, family=binomial) # generalized linear model
  coef(g) # coefficients du score linéaire
  
  
  ypred <- predict(g, newdata = test, type = "response")
  ypred <- ifelse(ypred > 0.5, "Good", "Bad")
  
  VP <- sum(ytrue=="Good" & ypred=="Good")
  FP <- sum(ytrue=="Bad" & ypred=="Good")
  VN <- sum(ytrue=="Bad" & ypred=="Bad")
  FN <- sum(ytrue=="Good" & ypred=="Bad")
  VP/(VP + FN) # taux de vrais positifs LOO 
  FP/(FP + VN) # taux de faux positifs LOO
  
  sum(ytrue == ypred)/length(ypred)
  
  error <- sum(ytrue != ypred)/length(ypred)
  error_matrix[num_eval, 2] <- error
  
}


boxplot(error_matrix, ylab="Taux d'erreur sur le dataset test", col=2,
        main=sprintf("nb_eval=%.0f découpages apprentissage/test", nb_eval), cex.main=1)


