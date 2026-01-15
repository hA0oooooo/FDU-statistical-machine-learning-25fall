### 3. simudata.csv
## (3.1) load and understand independent variables
table = read.csv("simudata.csv")
print(dim(table))
print(names(table))
summary(table)

## (3.2) boxplot creded and maxpay, then explain
table(table$black)
boxplot(
  creded ~ black,
  data = table,
  main = "借贷比率关于是否违约的箱线图",
  xlab = "是否违约",
  ylab = "借贷比率",
  names = c("未违约", "违约")
)
boxplot(
  maxpay ~ black,
  data = table,
  main = "所有行为最大值关于是否违约的箱线图",
  xlab = "是否违约",
  ylab = "所有行为最大值",
  names = c("未违约", "违约")
)

## (3.3) desision tree model, plot ROC and explain the confusion matrix
library(rpart)
library(pROC)
library(caret)

# get train and test set
set.seed(2024)
table$black = as.factor(table$black)
nrow <- nrow(table)
train_size <- floor(0.7 * nrow)
train_indices <- sample(1: nrow, size = train_size, replace = FALSE)
train_data <- table[train_indices, ]
test_data <- table[-train_indices, ]

# train decision tree and test
tree_controls <- rpart.control(maxdepth = 10,
                               xval = 10,
                               cp = 0.005,
                               minsplit = 50)
model_tree <- rpart(black ~ ., 
                    data = train_data,
                    method = "class",
                    control = tree_controls)
pred_probs <- predict(model_tree, newdata = test_data, type = "prob")
# the prob of black = 1
test_probs <- pred_probs[, 2]
pred_class <- predict(model_tree, newdata = test_data, type = "class")

# draw ROC and calculate AUC
roc_test = roc(response = test_data$black, 
               predictor = test_probs,
               levels = c("0", "1"),
               direction = "<")
auc_test <- auc(roc_test)
cat("test AUC:  ", round(auc_test, 4), "\n")
plot.roc(roc_test, 
         main = "测试集上的 ROC 曲线",
         xlim = c(1, 0),
         ylim = c(0, 1),
         asp = 1,
         print.auc = TRUE,
         print.auc.y = 0.5,
         col = "blue")

# confusion matrix
confusion_matrix <- confusionMatrix(data = pred_class, 
                                    reference = test_data$black, 
                                    positive = "1")
print(confusion_matrix)

## (3.4) draw the decision tree and explain
library(rpart.plot)
rpart.plot(model_tree, 
           main = "决策树",
           extra = 101,
           type = 5,
           under = TRUE,
           cex = 0.95) 
  
