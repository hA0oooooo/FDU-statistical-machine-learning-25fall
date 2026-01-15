### 3. mayor call 12345
## (3.1) load, preliminary statistics, plot and explain
train = read.csv("train_set.csv")
test = read.csv("test_set.csv")
print(dim(train))
print(dim(test))
print(train[1:7, 1:7])

# train plot
train_complaint_counts <- table(train$单位名称)
train_sorted_counts <- sort(train_complaint_counts, decreasing = TRUE)
print(length(train_sorted_counts))

barplot(
  train_sorted_counts, 
  main = "训练集各政府单位接受市民投诉量",
  xlab = "政府单位",
  ylab = "投诉条数")

# test plot
test_complaint_counts <- table(test$单位名称)
test_sorted_counts <- sort(test_complaint_counts, decreasing = TRUE)

barplot(
  test_sorted_counts, 
  main = "测试集各政府单位接受市民投诉量",
  xlab = "政府单位",
  ylab = "投诉条数")

## (3.2) histogram and explain
# train plot
train_total_word_count = rowSums(train[, 2: ncol(train)], na.rm = TRUE)
hist(
  train_total_word_count,
  main = "训练集投诉用词数分布直方图",
  xlab = "每条投诉总词数",
  ylab = "投诉条数",
  breaks = 80)

# test plot
test_total_word_count = rowSums(test[, 2: ncol(train)], na.rm = TRUE)
hist(
  test_total_word_count,
  main = "测试集投诉用词数分布直方图",
  xlab = "每条投诉总词数",
  xlim = c(0, 120),
  ylab = "投诉条数",
  breaks = 40)

## (3.3) boxplot ~ apartment and explain
# train plot
boxplot_train_frame <- data.frame(
  unit = train$单位名称,
  count = train_total_word_count
)
boxplot(
  count ~ unit,
  data = boxplot_train_frame,
  main = "训练集各单位每条投诉总词数箱线图",
  xlab = "政府单位",
  ylab = "每条投诉总词数"
)

train_group_count <- table(boxplot_train_frame$unit)
train_labels <- paste(table(boxplot_train_frame$unit), "条")
mtext(
  text = train_labels,    
  side = 1,         
  line = 2,
  at = 1:length(train_group_count), 
)

# test plot
boxplot_test_frame <- data.frame(
  unit = test$单位名称,
  count = test_total_word_count
)
boxplot(
  count ~ unit,
  data = boxplot_test_frame,
  main = "测试集各单位每条投诉总词数箱线图",
  xlab = "政府单位",
  ylab = "每条投诉总词数"
)

test_group_count <- table(boxplot_test_frame$unit)
test_labels <- paste(test_group_count, "条")
mtext(
  text = test_labels,    
  side = 1,         
  line = 2,
  at = 1:length(test_group_count), 
)

## (3.4) naive Bayesian classifier
library(e1071)  
library(pROC)  
library(ggplot2)

# preprocess the train matrix
train_labels = as.factor(train$单位名称) 
train_x <- train[2: ncol(train)]
train_x[train_x > 0] <- 1
for(i in 1: ncol(train_x)){
  train_x[, i] <- factor(train_x[, i], levels = c(0, 1))
}
train_y_x <- cbind(单位名称 = train_labels, train_x)

# train
model_nb <- naiveBayes(单位名称 ~ ., data = train_y_x, laplace = 0)

# test
test_labels = as.factor(test$单位名称)
test_x <- test[2: ncol(test)]
test_x[test_x > 0] <- 1
for(i in 1: ncol(train_x)){
  test_x[, i] <- factor(test_x[, i], levels = c(0, 1))
}
predictions <- predict(model_nb, newdata = test_x, type = "class")

# results
# confusion matrix
confusion_matrix <- table(Predicted = predictions, Actual = test_labels)
print(confusion_matrix)

# accuracy
accuracy <- sum(diag(confusion_matrix)) / sum(confusion_matrix)
print(paste("Accuracy: ", round(accuracy, 2)))

# heatmap of confusion matrix
confusion_df <- as.data.frame(confusion_matrix)
ggplot(data = confusion_df, aes(x = Actual, y = Predicted, fill = Freq)) +
  geom_tile(color = "white") +
  geom_text(aes(label = Freq)) +
  scale_fill_gradient(low = "white", high = "steelblue") +
  labs(
    x = "Actual",
    y = "Predicted") +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, vjust = 1, hjust = 1))

# (Micro-Average)ROC and AUC
predictions_prob <- predict(model_nb, newdata = test_x, type = "raw")
all_probs_vector <- as.vector(predictions_prob)
all_labels_matrix <- model.matrix(~ test_labels - 1)
all_labels_vector <- as.vector(all_labels_matrix)

micro_roc <- roc(all_labels_vector, all_probs_vector)
micro_auc <- auc(micro_roc)
print(paste("AUC (micro-average): ", round(micro_auc, 4)))

roc_data_micro <- data.frame(
  TPR = micro_roc$sensitivities,
  FPR = 1 - micro_roc$specificities 
)

ggplot(data = roc_data_micro, aes(x = FPR, y = TPR)) +
  geom_line(color = "blue") + 
  geom_abline(linetype = "dashed", color = "gray") +
  labs(
    title = "micro-average roc",
    subtitle = paste("AUC = ", round(micro_auc, 4)),
    x = "1 - specificity",
    y = "sensitivity"
  ) +
  theme_minimal() +
  theme(
    plot.title = element_text(hjust = 0.5),
    plot.subtitle = element_text(hjust = 0.5)
   ) +
  coord_cartesian(xlim = c(0, 1), ylim = c(0, 1))
  