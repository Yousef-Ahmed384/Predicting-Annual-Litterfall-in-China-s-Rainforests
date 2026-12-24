# install.packages("readxl")

library(readxl)

# Load dataset interactively and keep a renamed raw copy for comparison
file_path <- "Total annual litterfall SI.xlsx"
df <- read_excel(file_path, sheet = "litterfall", na = c("", "NA", "#VALUE!", "NaN"))
litterfall <- as.data.frame(df)

# str(df)
#litterfall <- as.data.frame(df)
#nrow(litterfall)

chName<- function(litterfall){
  
  names(litterfall)[names(litterfall) == "Reproduction and Others(Mg per ha per yr)"] <- "Reproduction"
  names(litterfall)[names(litterfall) == "Altitude(m)"] <- "Altitude"
  names(litterfall)[names(litterfall) == "MAP(mm)"] <- "MAP"
  names(litterfall)[names(litterfall) == "Age(year)"] <- "Age"
  names(litterfall)[names(litterfall) == "DBH(cm)"] <- "DBH"
  names(litterfall)[names(litterfall) == "Height(m)"] <- "Height"
  names(litterfall)[names(litterfall) == "Density(trees per ha)"] <- "Density"
  names(litterfall)[names(litterfall) == "Leaf(Mg per ha per yr)"] <- "Leaf"
  names(litterfall)[names(litterfall) == "Branch(Mg per ha per yr)"] <- "Branch"
  names(litterfall)[names(litterfall) == "Total(Mg per ha per yr)"] <- "Total"
  names(litterfall)[names(litterfall) == "Forest type"] <- "ForestType"
  names(litterfall)[names(litterfall) == "Measurement interval"] <- "MeasurementINT"
  names(litterfall)[names(litterfall) == "Trap size(mm)"] <- "TrapSize"
  names(litterfall)[names(litterfall) == "Stand origin"] <- "StandOrigin"
  
  return (litterfall)
  
}

litterfall_raw <- chName(litterfall)

editInData<-function(litterfall){
  
  str(litterfall)
  #convert the data types
  litterfall$Reproduction<- as.numeric(litterfall$Reproduction)
  litterfall$ForestType <- as.factor(litterfall$ForestType)
  litterfall$StandOrigin<- as.factor(litterfall$StandOrigin)
  litterfall$MeasurementINT<- as.factor(litterfall$MeasurementINT)
  litterfall$TrapSize<- as.factor(litterfall$TrapSize)
  
  
  
  #======================================================================
  #drop features that arenot effective
  litterfall$ID<-NULL
  litterfall$Source<-NULL
  litterfall$DBH<-NULL
  litterfall$Density<-NULL
  litterfall$Height<-NULL
  litterfall$Reproduction<-NULL
  litterfall$Leaf<-NULL
  litterfall$Branch<-NULL
  litterfall$site<-NULL
  litterfall$MeasurementINT<-NULL
  litterfall$TrapSize<-NULL
  
  return (litterfall)
  
}

handleNullValues<-function(litterfall){
  nameColumns <- c("Latitude", "Longitude", "Altitude","MAT", "MAP", "Age","Total")
  
  for (col in nameColumns) {
    newValue <- median(litterfall[[col]], na.rm = TRUE)
    litterfall[[col]][is.na(litterfall[[col]])] <- newValue
  }
  
  
  litterfall <- na.omit(litterfall)
  #print(nrow(litterfall))
  #str(litterfall)
  #summary(litterfall)
  
  return(litterfall)
}

rmOutliers<-function(litterfall){
  nameColumns <- c( "Latitude", "Longitude", "Altitude","MAT", "MAP", "Age", "Total")
  
  for (col in nameColumns) {
    q1 <- quantile(litterfall[[col]], 0.25)
    q3 <- quantile(litterfall[[col]], 0.75)
    IQR <- q3 - q1
    low.bound <- q1 - (2 * IQR)
    high.bound <- q3 + (2 * IQR)
    litterfall[[col]][litterfall[[col]] < low.bound] <- low.bound
    litterfall[[col]][litterfall[[col]] > high.bound] <- high.bound
  }
  
  return (litterfall)
  
}


preprocessing<-function(litterfall){
  litterfall<-chName(litterfall)
  litterfall<-editInData(litterfall)
  litterfall<-handleNullValues(litterfall)
  litterfall<-rmOutliers(litterfall)
  litterfall <- unique(litterfall)
  return (litterfall)
  
}


litterfall<-preprocessing(litterfall)

#
# Print cleaned row count and remaining missing values per column
cat("Total rows after preprocessing:", nrow(litterfall), "\n")
print(colSums(is.na(litterfall)))

# Plot Total before cleaning vs after preprocessing prior to train/test split
boxplot(
  litterfall_raw$Total, litterfall$Total,
  names = c("Before Cleaning", "After Preprocessing"),
  main = "Total Litterfall: Before vs After Preprocessing",
  ylab = "Total",
  col = c("#f8d7da", "#d1e7dd")
)


# Inspect overall structure and summary statistics of cleaned data before modeling
str(litterfall)
print(summary(litterfall))



# Plot pairwise relationships across key numeric variables before modeling
num_vars <- litterfall[, c("Total", "Latitude", "Longitude", "Altitude", "MAT", "MAP", "Age")]
pairs(
  num_vars,
  main = "Overall Data Overview Before Modeling",
  col = "#2b6cb0",
  pch = 16,
  cex = 0.6
)

# Split data into 70% train and 30% test sets reproducibly
set.seed(123)
n <- nrow(litterfall)
trainIndex <- sample(seq_len(n), size = floor(0.70 * n), replace = FALSE)

litterfallTrainDt <- litterfall[trainIndex, ]
litterfallTestDt  <- litterfall[-trainIndex, ]


#------------------ LINEAR REGRESSION ------------------#

# Fit a linear regression model on the training set
lm_model <- lm(
  Total ~ Latitude + Longitude + Altitude + MAT + MAP + Age + ForestType + StandOrigin,
  data = litterfallTrainDt
)



# Generate predictions on training and test sets
train_pred <- predict(lm_model, newdata = litterfallTrainDt)
test_pred  <- predict(lm_model, newdata = litterfallTestDt)



# Compute R-squared from actual and predicted values
calc_R2 <- function(actual, predicted) {
  1 - sum((actual - predicted)^2) / sum((actual - mean(actual))^2)
}



# Evaluate performance metrics and plot test predictions against actuals
train_R2  <- calc_R2(litterfallTrainDt$Total, train_pred)
adj_R2    <- summary(lm_model)$adj.r.squared
test_R2   <- calc_R2(litterfallTestDt$Total, test_pred)
test_rmse <- sqrt(mean((litterfallTestDt$Total - test_pred)^2))
test_mae  <- mean(abs(litterfallTestDt$Total - test_pred))

cat("Train R2:     ", round(train_R2, 2), "\n")
cat("Adj Train R2: ", round(adj_R2, 2), "\n")
cat("Test R2:      ", round(test_R2, 2), "\n")
cat("Test RMSE:    ", round(test_rmse, 2), "\n")
cat("Test MAE:     ", round(test_mae, 2), "\n")

par(mfrow = c(1, 2))
plot(
  litterfallTestDt$Total, test_pred,
  xlab = "Actual Total (Test)",
  ylab = "Predicted Total (Test)",
  main = "Linear Regression: Actual vs Predicted Total",
  col = "blue", pch = 16
)
abline(0, 1, col = "red", lwd = 2)

plot(
  lm_model, which = 1,
  main = "Residuals vs Fitted"
)
par(mfrow = c(1, 1))


#------------------ SVM ------------------#

library(e1071)

# Fit SVM regression on the 70% training data
svmModel <- svm(
  Total ~ Latitude + Longitude + Altitude + MAT + MAP +
    Age + ForestType + StandOrigin,
  data = litterfallTrainDt,
  type = "eps-regression",
  kernel = "radial",
  scale = TRUE
)

# Predict Total for the held-out 30% test data
svmPredictions <- predict(
  svmModel,
  newdata = litterfallTestDt
)

# Compare predictions with observed Total values in the test data
actual <- litterfallTestDt$Total
predicted <- as.numeric(svmPredictions)



# Calculate test-set metrics for the SVM
svmMAE <- mean(abs(actual - predicted))
svmRMSE <- sqrt(mean((actual - predicted)^2))
svmR2 <- 1 - sum((actual - predicted)^2) / sum((actual - mean(actual))^2)


cat("SVM test MAE:", svmMAE, "\n")
cat("SVM test RMSE:", svmRMSE, "\n")
cat("SVM test R-squared:", svmR2, "\n")

# Plot observed values against SVM predictions
plot(
  actual, predicted,
  xlab = "Observed Total",
  ylab = "SVM-predicted Total",
  main = "SVM Predictions vs Observed Test Values",
  pch = 19,
  col = "steelblue"
)

# Equal values fall on this line
abline(a = 0, b = 1, col = "red", lwd = 2)
legend(
  "topleft",
  legend = c("Test observations", "Perfect prediction"),
  pch = c(19, NA),
  lty = c(NA, 1),
  col = c("steelblue", "red"),
  bty = "n"
  
)

########### LASSO REGRESSION ########### 
install.packages("glmnet")
library(glmnet)

allData <- rbind(litterfallTrainDt, litterfallTestDt)

lassoX <- model.matrix(
  ~ Latitude + Longitude + Altitude + MAT + MAP +
    Age + ForestType + StandOrigin,
  data = allData
)[, -1, drop = FALSE]

nTrain <- nrow(litterfallTrainDt)
lassoTrainX <- lassoX[seq_len(nTrain), , drop = FALSE]
lassoTestX <- lassoX[(nTrain + 1):nrow(lassoX), , drop = FALSE]

set.seed(123)
lassoModel <- cv.glmnet(
  x = lassoTrainX,
  y = litterfallTrainDt$Total,
  alpha = 1
)

lassoPredictions <- as.numeric(
  predict(lassoModel, newx = lassoTestX, s = "lambda.min")
)


actual <- litterfallTestDt$Total

lassoMAE <- mean(abs(actual - lassoPredictions))
lassoRMSE <- sqrt(mean((actual - lassoPredictions)^2))
lassoR2 <- 1 - sum((actual - lassoPredictions)^2) /
  sum((actual - mean(actual))^2)

cat("Lasso test MAE:", lassoMAE, "\n")
cat("Lasso test RMSE:", lassoRMSE, "\n")
cat("Lasso test R-squared:", lassoR2, "\n")


######################## Decision Tree 🌳 #######################################

install.packages("rpart")
install.packages("rpart.plot")

library(rpart)
library(rpart.plot)

#######################################################################

#DT_trainData <- litterfall

#DT_trainData<- DT_trainData[,!(names(DT_trainData)%in%c("TrapSize","MeasurementINT"))]

#######################################################################

train<-litterfallTrainDt

test<-litterfallTestDt

##################################################

fit <- rpart(Total ~ ., data = train, method = "anova",
             control = rpart.control(cp = 0.0001,       
                                     minsplit = 15,   
                                     minbucket = 7,  
                                     maxdepth = 7,    
                                     xval = 10))

summary(fit)

rpart.plot(fit)

###############################################################

cpt    <- fit$cptable
m      <- which.min(cpt[, "xerror"])
thr    <- cpt[m, "xerror"] + cpt[m, "xstd"]
cp_1se <- cpt[which(cpt[, "xerror"] <= thr)[1], "CP"]
cp_1se

fit_pruned <- prune(fit, cp = cp_1se)
printcp(fit_pruned)

rpart.plot(fit_pruned)

#######################################################

pred <- predict(fit_pruned, test)
obs  <- test$Total

rmse <- sqrt(mean((obs - pred)^2))
mae  <- mean(abs(obs - pred))
r2   <- 1 - sum((obs - pred)^2) / sum((obs - mean(obs))^2)

round(c(RMSE = rmse, MAE = mae, R2 = r2), 3)

#---------------------- Random Forest 🎄 ----------------------------------------

#install random forest pack and library 

install.packages("randomForest")
library(randomForest)  # installed yaaay!

# Train Random forest model

set.seed(123)

rfModel <- randomForest(Total ~ ., data = litterfallTrainDt,
                        ntree = 500, 
                        mtry = 3, 
                        importance = TRUE)

print(rfModel)
plot(rfModel)

# Make predictioins 

predictedRF <- predict(rfModel, newdata = litterfallTestDt)

actualRF  <- litterfallTestDt$Total

# Model Evaluation 

# RMSE
rmse_Rf <- sqrt(mean((actualRF - predictedRF)^2))

# MAE
mae_Rf  <- mean(abs(actualRF - predictedRF))

# R-squared
r2_Rf   <- 1 - sum((actualRF - predictedRF)^2) / sum((actualRF - mean(actualRF))^2)

# Display Evaluation Metrics
c(RMSE = rmse_Rf, MAE = mae_Rf, R2 = r2_Rf)

# Actual VS Predicted plot

plot(actualRF, predictedRF)
abline(0, 1, col = "red")

# Feature Importance plot and graph

importance(rfModel)

varImpPlot(rfModel)
