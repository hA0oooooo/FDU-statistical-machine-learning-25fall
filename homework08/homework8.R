### NBA dataset
## 1. load NBA dataset
library(readxl)
nba <- read_excel("NBA.xlsx")
summary(nba)

## 2. principle component analysis, use scree plot to choose k and explain
nbaNoName <- nba[, -1]
pca_result <- princomp(nbaNoName, cor = TRUE, score = TRUE)
eigenvalues <- (pca_result$sdev)^2
# scree plot
plot(eigenvalues, type = "b", lwd = 1.5,
     main = "scree plot",
     xlab = "principle component",
     ylab = "the variance of principle component"
)
abline(h = 1, col = 'black', lty = 2, lwd = 1.5)
print(round(eigenvalues, 4))
k <- sum(eigenvalues > 1)
print(sprintf("by Kaiser criterion, choose k = %d", k))

## 3. calculate principle component score and explain
pca_scores <- pca_result$scores
pca3_scores <- pca_scores[, 1:3]

pca_loadings <- pca_result$loadings
pca3_loading <- pca_loadings[, 1:3]

summary(pca3_scores)
head(pca3_scores)

## 4. k-means and explain
ks <- c(2: 10)
nba_kmeans_list <- lapply(ks, function(k){kmeans(pca3_scores, centers = k, iter.max = 100, nstart = 25)})

n <- nrow(pca3_scores)
kmeans_results <- data.frame(
  k = ks,
  tot.withinss = sapply(nba_kmeans_list, function(x){x$tot.withinss}),
  betweenss = sapply(nba_kmeans_list, function(x){x$betweenss}),
  # Calinski-Harabasz Index
  chIndex = sapply(nba_kmeans_list, function(x){
    tot.withinss <- x$tot.withinss
    betweenss <- x$betweenss
    k <- length(x$size)
    return((betweenss / (k - 1)) / (tot.withinss / (n - k)))
  })
)
kMSE <- as.matrix(kmeans_results["tot.withinss"] / n)
plot(ks, kMSE, type = "b", lwd = 1.5,
     main = "k-MSE plot",
     xlab = "k",
     ylab = "value")
print(kmeans_results)

# we choose k = 3
final_k <- 3
final_kmeans <- kmeans(pca3_scores, centers = final_k, iter.max = 100, nstart = 25)
final_kmeans[["size"]]
final_kmeans[["centers"]]
final_kmeans[["cluster"]]
