# Week 4: data cleaning audit, visuals and robustness checks (base R only)
# Run from the project folder, then run week3_analysis.R for the modeling.

## 1. Data quality audit ----------------------------------------------------
df <- read.csv("data/breast_cancer.csv")
num <- df[, names(df) != "diagnosis"]          # numeric feature columns
dim(df)
sum(is.na(df))                                 # missing cells
sum(duplicated(df))                            # repeated rows
all(sapply(num, is.numeric))                   # data types
sum(sapply(num, function(x) sum(is.infinite(x))))
sum(num < 0)                                   # impossible negative values
table(df$diagnosis, useNA = "ifany")           # valid class labels
zero <- df$concave_points_mean == 0
table(df$diagnosis[zero]); all(df$concavity_mean[zero] == 0)

## 2. Outlier and skewness checks -------------------------------------------
V <- c("radius_mean", "texture_mean", "smoothness_mean",
       "compactness_mean", "concave_points_mean", "symmetry_mean")
flag <- sapply(df[, V], function(x) {          # 1.5 x IQR rule
  q <- quantile(x, c(.25, .75)); i <- diff(q)
  x < q[1] - 1.5 * i | x > q[2] + 1.5 * i
})
colSums(flag)
rowsum(flag * 1, df$diagnosis)                 # flags by class
table(df$diagnosis[rowSums(flag) > 0])         # keep rows, but inspect them
skew <- function(x) { n <- length(x); m <- x - mean(x)
  sqrt(n * (n - 1)) / (n - 2) * mean(m^3) / mean(m^2)^1.5 }
round(cbind(raw = sapply(df[, V], skew),
            log1p = sapply(log1p(df[, V]), skew)), 3)

## 3. Key visualisations ----------------------------------------------------
dir.create("figures_r", showWarnings = FALSE)
cols <- c(B = "#2a78d6", M = "#eb6834")
png("figures_r/classes.png", 900, 600, res = 130)
barplot(table(df$diagnosis), col = cols, ylab = "Cases", main = "Class distribution")
dev.off()
png("figures_r/scatter.png", 1100, 750, res = 130)
plot(df$radius_mean, df$concave_points_mean, col = cols[df$diagnosis],
     pch = ifelse(df$diagnosis == "M", 17, 16),
     xlab = "radius_mean", ylab = "concave_points_mean")
legend("topleft", c("Benign", "Malignant"), col = cols, pch = c(16, 17))
dev.off()
z <- scale(df[, V])                            # standard units
g <- rowsum(z, df$diagnosis) / as.vector(table(df$diagnosis))
png("figures_r/zmeans.png", 1300, 750, res = 130)
barplot(g, beside = TRUE, col = cols, las = 2, cex.names = 0.7,
        legend.text = c("Benign", "Malignant"))
dev.off()

## 4. Repeated stratified cross-validation ----------------------------------
df$y <- as.integer(df$diagnosis == "M")
set.seed(42)   # R folds differ from Python folds, so expect small differences
repeat_cv <- function(f, repeats = 20) {
  res <- replicate(repeats, {
    fold <- integer(nrow(df))
    for (k in 0:1) { i <- which(df$y == k)
      fold[i] <- sample(rep_len(1:10, length(i))) }
    sapply(1:10, function(j) {
      m <- glm(f, family = binomial, data = df[fold != j, ])
      p <- predict(m, df[fold == j, ], type = "response")
      a <- df$y[fold == j]
      r <- rank(p); n1 <- sum(a == 1); n0 <- sum(a == 0)
      c(accuracy = mean((p >= .5) == a), sensitivity = mean(p[a == 1] >= .5),
        AUC = (sum(r[a == 1]) - n1 * (n1 + 1) / 2) / (n1 * n0))
    })
  }, simplify = FALSE)
  all_folds <- do.call(cbind, res)
  rbind(mean = rowMeans(all_folds), sd = apply(all_folds, 1, sd))
}
repeat_cv(reformulate(V, "y"))
repeat_cv(y ~ radius_mean + texture_mean + smoothness_mean + concave_points_mean)

## 5. 95% Wilson intervals for test metrics ---------------------------------
# Counts come from the Week 3 test confusion matrix; confirm them in R first.
for (x in list(accuracy = c(104, 113), sensitivity = c(38, 42),
               specificity = c(66, 71), precision = c(38, 43)))
  print(prop.test(x[1], x[2], correct = FALSE)$conf.int)
