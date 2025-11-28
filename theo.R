

load("data/GermanCredit.rda")

set.seed(1)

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
sum(ytrue != ypred)/length(ypred)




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
# 87% des good risk sont bien predit
FP/(FP + VN) # taux de faux positifs LOO
# 56% des Bad Risk sont predit en Good

sum(ytrue == ypred)/length(ypred)
sum(ytrue != ypred)/length(ypred)
# 73,6% de bien predit
# 26,3% d'erreur



