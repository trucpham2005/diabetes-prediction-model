setwd("/Users/trucpham/Desktop/DSA1101_Data")
data <- read.csv("diabetes-dataset.csv")

# 2
dim(data)
str(data)
data$blood_glucose_level <- as.numeric(data$blood_glucose_level)
data$diabetes <- as.numeric(data$diabetes)
data$hypertension <- as.numeric(data$hypertension)
data$heart_disease <- as.numeric(data$heart_disease)
data$gender <- as.factor(data$gender)
data$smoking_history <- as.factor(data$smoking_history)
summary(data)

# Input variables
# Age: 
# Numerical summary:  Min.   : 0.08   1st Qu.:24.00    Median :43.00   
#                     Mean   :41.89   3rd Qu.:60.00    Max.   :80.00
range(data$age) # 80.00 - 0.08 = 79.92
var(data$age) # 507.0081
sd(data$age) # 22.51684
IQR(data$age) # 36

hist(data$age, freq=TRUE, main = paste("Histogram of Age"), xlab = "age", ylab="Frequency", ylim = c(0, 9000), col = "blue", yaxt = "n")
axis(side = 2, at = seq(0, 9000, by = 1000))

# bmi: 
# Numerical summary:  Min.   :10.01   1st Qu.:23.63    Median :27.32     
#                     Mean   :27.32   3rd Qu.:29.58    Max.   :95.69
range(data$bmi) # 95.69 - 10.01 = 85.68
var(data$bmi) # 44.04689
sd(data$bmi) # 6.636783 
IQR(data$bmi) # 5.95

boxplot(data$bmi, main = paste("Box Plot of BMI"), xlab = "bmi", col = "blue")

# HbA1c_level: 
# Numerical summary:  Min.   :3.500.  1st Qu.:4.800.   Median :5.800
#                     Mean   :5.528.  3rd Qu.:6.200    Max.   :9.000
range(data$HbA1c_level) # 9.0 - 3.5 = 5.5
var(data$HbA1c_level) # 1.146339
sd(data$HbA1c_level) # 1.070672
IQR(data$HbA1c_level) # 1.4

hist(data$HbA1c_level, freq=TRUE, main = paste("Histogram of HbA1c Level"), xlab = "HbA1c_level", ylab="Frequency", col = "blue")

# blood_glucose_level: 
# Numerical summary:  Min.   : 80.0   1st Qu.:100.0    Median :140.0
#                     Mean   :138.1.  3rd Qu.:159.0.   Max.   :300.0
range(data$blood_glucose_level) # 300 - 80 = 220
var(data$blood_glucose_level) # 1657.152
sd(data$blood_glucose_level) # 40.70814 
IQR(data$blood_glucose_level) # 59

hist(data$blood_glucose_level, freq=TRUE, main = paste("Histogram of Blood Glucose Level"), xlab = "blood_glucose_level", ylab="Frequency", col = "blue") 

# hypertension
table(data$hypertension)
#      0      1 
#  92515   7485
prop.table(table(data$hypertension))
#        0        1 
#  0.92515  0.07485 

# heart_disease
table(data$heart_disease)
#     0      1 
# 96058   3942
prop.table(table(data$heart_disease))
#        0        1 
#  0.96058. 0.03942 

# gender
table(data$gender)
# Female    Male    Other 
# 58552    41430       18 
prop.table(table(data$gender))
#   Female      Male     Other 
#  0.58552   0.41430   0.00018 

# smoking_history
table(data$smoking_history)
# current        ever      former       never     No Info  not current 
#    9286        4004        9352       35095       35816         6447 
prop.table(table(data$smoking_history))
#   current        ever      former       never     No Info   not current 
#   0.09286     0.04004     0.09352     0.35095     0.35816       0.06447

# Response variable: diabetes
table(data$diabetes)
prop.table(table(data$diabetes))

# 3 - Checking association 

# Age and Diabetes
boxplot(data$age ~ data$diabetes, col = "darkgreen")
# BMI and Diabetes
boxplot(data$bmi ~ data$diabetes, col = "darkgreen")
# HbA1c Level and Diabetes
boxplot(data$HbA1c_level ~ data$diabetes, col = "darkgreen")
# Blood Glucose Level and Diabetes
boxplot(data$blood_glucose_level ~ data$diabetes, col = "darkgreen")

# Hypertension and Diabetes
tab_hypertension <- prop.table(table(data$hypertension, data$diabetes), margin = 1)
odds_hypertension = (tab_hypertension[1]/tab_hypertension[2])/(tab_hypertension[3]/tab_hypertension[4]); odds_hypertension
# Heart Disease and Diabetes
tab_heart_disease <- prop.table(table(data$heart_disease, data$diabetes), margin = 1)
odd_heart_disease = (tab_heart_disease[1]/tab_heart_disease[2])/(tab_heart_disease[3]/tab_heart_disease[4]); odd_heart_disease
# Gender and Diabetes
prop.table(table(data$gender, data$diabetes), margin = 1)
# Smoking History and Diabetes
prop.table(table(data$smoking_history, data$diabetes), margin = 1)

# 4
library(class)
set.seed(611) 
sample_index <- sample(1:nrow(data), size = 0.1 * nrow(data))
data_sample <- data[sample_index, ]

head(data_sample)
str(data_sample)
n_folds=5 

set.seed (611)
folds <- sample(rep(1:n_folds, length.out = dim(data_sample)[1] )) 

table(folds)

X_num = data_sample[,c("age","hypertension","heart_disease","bmi","HbA1c_level","blood_glucose_level")]
Y = data_sample[,9]
X_cat <- model.matrix(~ gender + smoking_history - 1, data = data_sample)

# Choosing best k value for KNN
X <- scale(cbind(X_num, X_cat))
K = 50 

type1=numeric(K)
fpr_knn <- numeric(n_folds)
for (i in 1:K){
  for (j in 1:n_folds) {
    test.index <- which(folds == j)
    pred <- knn(
      train = X[-test.index, ],
      test = X[test.index, ],
      cl = Y[-test.index],
      k = i)
    fpr_knn[j] <- mean(pred[Y[test.index] == 0] == 1)
  }
  
  type1[i] = mean(fpr_knn)
}

min(type1)
index = which(type1 == min(type1)) ; index 

plot(x=1:50, type1, xlab = "K")
abline(v = index, col = "red", )
# Using the elbow method, choosing best k = 11

# Choosing best maxdepth for decision tree
library("rpart")
library("rpart.plot")

set.seed(611)
n_folds <- 5
folds <- sample(rep(1:n_folds, length.out = nrow(data_sample)))

maxdepth_values <- 1:30
avg_fpr_dt <- numeric(length(maxdepth_values))

for (d in 1:length(maxdepth_values)) {
  fold_fpr_dt <- numeric(n_folds)
  
  for (i in 1:n_folds) {
    test_index <- which(folds == i)
    train_data <- data_sample[-test_index, ]
    test_data  <- data_sample[test_index, ]
    
    dt_model <- rpart(diabetes ~ gender + age + hypertension + heart_disease +
                      smoking_history + bmi + HbA1c_level + blood_glucose_level,
                      data = train_data, method = "class",
                      control = rpart.control(cp = 0, maxdepth = maxdepth_values[d]))
    
    preds <- predict(dt_model, test_data, type = "class")
    preds <- as.numeric(as.character(preds))
    Y_true <- as.numeric(as.character(test_data$diabetes))
    FP <- sum(preds[Y_true == 0] == 1)
    TN <- sum(preds[Y_true == 0] == 0)
    fold_fpr_dt[i] <- ifelse((FP + TN) > 0, FP / (FP + TN), NA)
  }
  
  avg_fpr_dt[d] <- mean(fold_fpr_dt, na.rm = TRUE)
}

best_maxdepth <- maxdepth_values[which (avg_fpr_dt == max(avg_fpr_dt))]; best_maxdepth
# Selecting maxdepth = 13 

# Choosing features for logistic regression
formulas <- list(
  drop_2_variables = diabetes ~ age + bmi + HbA1c_level + hypertension + blood_glucose_level + heart_disease,
  full = diabetes ~ gender + age + hypertension + heart_disease + smoking_history + bmi + HbA1c_level + blood_glucose_level
)
n_folds <- 5
set.seed(611)
folds <- sample(rep(1:n_folds, length.out = nrow(data_sample)))

avg_type1 <- numeric(length(formulas))
names(avg_type1) <- names(formulas)

for (m in names(formulas)) {
  fold_type1 <- numeric(n_folds)
  
  for (i in 1:n_folds) {
    test_index <- which(folds == i)
    train_data <- data_sample[-test_index, ]
    test_data  <- data_sample[test_index, ]
    
    model <- glm(formulas[[m]], data = train_data, family = binomial)
    
    probs <- predict(model, test_data, type = "response")
    
    preds <- ifelse(probs > 0.5, 1, 0)
    Y_true <- as.numeric(as.character(test_data$diabetes))
    FP <- sum(preds[Y_true == 0] == 1)
    TN <- sum(preds[Y_true == 0] == 0)
    
    cm <- table(Predicted = preds, Actual = as.numeric(test_data$diabetes))
    fold_type1[i] <- ifelse((FP + TN) > 0, FP / (FP + TN), NA)
  }
  
  avg_type1[m] <- mean(fold_type1, na.rm = TRUE)
}

avg_type1

# drop_2_variables             full 
#      0.008808390      0.008972148 
# Hence, for logistic regression, we will drop the input variables Gender and Smoking History due to their low association
# with Diabetes and also their lower FPR

# 5
# Goodness of fit for KNN
library(class)
library(ROCR)
library(e1071)
set.seed (611)
X_num <- data[, c("age","hypertension","heart_disease","bmi","HbA1c_level","blood_glucose_level")]
X_cat <- model.matrix(~ gender + smoking_history - 1, data = data)
X <- scale(cbind(X_num, X_cat))
Y <- data$diabetes

train_index <- sample(1:nrow(data), 0.8 * nrow(data))
X_train <- X[train_index, ]
Y_train <- Y[train_index]
X_test <- X[-train_index, ]
Y_test <- Y[-train_index]

knn_pred <- knn(
  train = X_train,
  test = X_test,
  cl = Y_train,
  k = 11,
  prob = TRUE
)

knn_pred_num <- as.numeric(knn_pred) - 1
knn_prob <- attr(knn_pred, "prob")
knn_prob_class1 <- ifelse(knn_pred_num == 1, knn_prob, 1 - knn_prob)

cm_knn <- table(True = Y_test, Pred = knn_pred_num)
cm_knn
TP_knn <- cm_knn[2, 2]
FP_knn <- cm_knn[1, 2]
FN_knn <- cm_knn[2, 1]
TN_knn <- cm_knn[1, 1]

TPR_knn <- ifelse((TP_knn + FN_knn) > 0, TP_knn / (TP_knn + FN_knn), NA)      
Precision_knn <- ifelse((TP_knn + FP_knn) > 0, TP_knn / (TP_knn + FP_knn), NA) 
FPR_knn <- ifelse((FP_knn + TN_knn) > 0, FP_knn / (FP_knn + TN_knn), NA)       

knn_prediction <- prediction(knn_prob_class1, Y_test)
roc_knn <- performance(knn_prediction, "tpr", "fpr")
auc_knn <- performance(knn_prediction, "auc")@y.values[[1]]

TPR_knn; Precision_knn; auc_knn

# Goodness of fit for DT
set.seed(611)
DT <- rpart(
  diabetes ~ gender + age + hypertension + heart_disease +
    smoking_history + bmi + HbA1c_level + blood_glucose_level,
  data = data,
  method = "class",
  control = rpart.control(maxdepth = 13, cp=0.02)
)

rpart.plot(DT, type = 4, extra = 2, faclen=0, clip.right.labs=FALSE)
pred_probs <- predict(DT, data, type = "prob")[,2]  
pred_class <- ifelse(pred_probs > 0.5, 1, 0)

Y_true_dt <- as.numeric(as.character(data$diabetes))

TP_dt <- sum(pred_class == 1 & Y_true_dt == 1)
FP_dt <- sum(pred_class == 1 & Y_true_dt == 0)
FN_dt <- sum(pred_class == 0 & Y_true_dt == 1)
TN_dt <- sum(pred_class == 0 & Y_true_dt == 0)

Precision_dt <- TP_dt / (TP_dt + FP_dt)
TPR_dt <- TP_dt / (TP_dt + FN_dt)

pred_obj <- prediction(pred_probs, Y_true_dt)
roc_dt <- performance(pred_obj, "tpr", "fpr")
auc_dt <- performance(pred_obj, "auc")@y.values[[1]]

TPR_dt; Precision_dt; auc_dt

# Goodness of fit for LR
LR <- glm(
  diabetes ~ age + bmi + HbA1c_level + hypertension + blood_glucose_level + heart_disease,
  data = data,
  family = binomial
)
probs <- predict(LR, data, type = "response")
preds <- ifelse(probs > 0.5, 1, 0)
Y_true <- as.numeric(as.character(data$diabetes))

TP_lr <- sum(preds[Y_true == 1] == 1)
TN_lr <- sum(preds[Y_true == 0] == 0)
FP_lr <- sum(preds[Y_true == 0] == 1)
FN_lr <- sum(preds[Y_true == 1] == 0)

TPR_lr <- TP_lr / (TP_lr + FN_lr)          
Precision_lr <- TP_lr / (TP_lr + FP_lr)    

pred_obj <- prediction(probs, Y_true)
roc_lr <- performance(pred_obj, "tpr", "fpr")
auc_lr <- performance(pred_obj, "auc")@y.values[[1]]
TPR_lr; Precision_lr; auc_lr

# Plot ROC curves for the 3 models
plot(roc_knn, col = "blue", xlab = "FPR", ylab = "TPR")
plot(roc_dt, col = "black", add=TRUE)
plot(roc_lr, col = "red", add=TRUE)
legend(
  x = "bottomright",
  c("KNN", "Decision Tree", "Logistic Regression"),
  col = c("blue", "black", "red"),
  lty = 1
)