### 2. customer churn prediction: data analysis and algorithm implementation
## (1) load training data
train <- read.csv("sampledata.csv", header = TRUE)
summary(train)
head(train)
str(train)

## (2) plot box-plots for the variables
boxplot(log(tenure) ~ churn, data = train,
        main = "对数在网时长与客户流失", 
        xlab = "是否流失", 
        ylab = "对数在网时长"        
)   
boxplot(log(expense) ~ churn, data = train,
        main = "对数月度花费与客户流失", 
        xlab = "是否流失", 
        ylab = "对数月度花费"        
)   
boxplot(log(degree) ~ churn, data = train,
        main = "对数个体的度与客户流失", 
        xlab = "是否流失", 
        ylab = "对数个体的度"        
)   
boxplot(log(tightness) ~ churn, data = train,
        main = "对数联系强度与客户流失", 
        xlab = "是否流失", 
        ylab = "对数联系强度"        
)   
boxplot(entropy ~ churn, data = train,
        main = "个体信息熵与客户流失", 
        xlab = "是否流失", 
        ylab = "个体信息熵"        
)   
boxplot(chgdegree ~ churn, data = train,
        main = "个体度的变化和客户流失", 
        xlab = "是否流失", 
        ylab = "个体度的变化"        
)   
boxplot(chgexpense ~ churn, data = train,
        main = "花费的变化和客户流失", 
        xlab = "是否流失", 
        ylab = "花费的变化" 
)

## (3) standardize, build logistic regression model and interpret the results
# standardize train
independent_train_variable = train[ ,(colnames(train) != "churn") & (colnames(train) != "ID")]
scaled_train_variable = scale(independent_train_variable)
scaled_train = data.frame(ID = train$ID, as.data.frame(scaled_train_variable), churn = train$churn)
summary(scaled_train)
# logistic regression
logistic_reg_model = glm(churn ~ . - ID, data = scaled_train, family = "binomial")
summary(logistic_reg_model)

## (4) make predictions on the training and test sets
# predict train
train_pred_probs <- predict(logistic_reg_model, newdata = scaled_train, type = "response")
summary(train_pred_probs)
# standardize test
test <- read.csv("preddata.csv", header = TRUE)
independent_test_variable = test[ ,(colnames(test) != "churn") & (colnames(test) != "ID")]
train_means <- attr(scaled_train_variable, 'scaled:center')
train_sd <- attr(scaled_train_variable, 'scaled:scale')
scaled_test_variable <- scale(independent_test_variable, center = train_means, scale = train_sd)
# predict train
scaled_test <- data.frame(ID = test$ID, as.data.frame(scaled_test_variable), churn = test$churn)
test_pred_probs <- predict(logistic_reg_model, newdata = scaled_test, type = "response")
summary(test_pred_probs)

## (5) plot ROC, calculate AUC and evaluate the model
# compute AUC
roc_train = roc(response = scaled_train$churn, predictor = train_pred_probs)
auc_train = auc(roc_train)
sprintf("train AUC: %.4f", auc_train)
roc_test = roc(response = scaled_test$churn, predictor = test_pred_probs)
auc_test = auc(roc_test)
sprintf("test AUC: %.4f", auc_test)
# plot
plot.roc(roc_train, 
         main = "预测结果的 ROC 曲线",
         xlim = c(1, 0),
         ylim = c(0, 1),
         asp = 1,
         print.auc = TRUE,
         print.auc.y = 0.5,
         col = "blue")
plot.roc(roc_test, 
         add = TRUE, 
         print.auc = TRUE,
         print.auc.y = 0.4,
         col = "red")
legend("bottomright", 
       legend = c("train", "test"), 
       col = c("blue", "red"), 
       lwd = 2)

