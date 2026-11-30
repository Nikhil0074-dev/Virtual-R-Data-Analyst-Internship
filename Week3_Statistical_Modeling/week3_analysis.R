# Week 3: Statistical Analysis and Predictive Modeling using R
# Data: Breast Cancer Wisconsin (Diagnostic), UCI. Base R only.
# Run from the project folder:  source("week3_analysis.R", echo = TRUE, max.deparse.length = Inf)

## 1. Load data -------------------------------------------------------------
df <- read.csv("data/breast_cancer.csv")
df$y <- as.integer(df$diagnosis == "M")          # 1 = malignant
vars <- c("radius_mean", "texture_mean", "smoothness_mean",
          "compactness_mean", "concave_points_mean", "symmetry_mean")
dir.create("figures_r", showWarnings = FALSE)
str(df[, c("diagnosis", vars)]); colSums(is.na(df[, vars])); table(df$diagnosis)

## 2. Summary statistics ----------------------------------------------------
summary(df[, vars])
sapply(df[, vars], sd)
aggregate(df[, vars], list(diagnosis = df$diagnosis), mean)
aggregate(df[, vars], list(diagnosis = df$diagnosis), median)

## 3. Distribution plots ----------------------------------------------------
png("figures_r/hist.png", 1600, 1000, res = 150); par(mfrow = c(2, 3))
for (v in vars) hist(df[[v]], breaks = 25, main = v, xlab = v)
dev.off()
png("figures_r/qq.png", 1600, 1000, res = 150); par(mfrow = c(2, 3))
for (v in vars) { qqnorm(df[[v]], main = v); qqline(df[[v]]) }
dev.off()
png("figures_r/boxplots.png", 1600, 1000, res = 150); par(mfrow = c(2, 3))
for (v in vars) boxplot(df[[v]] ~ df$diagnosis, main = v, xlab = "Diagnosis", ylab = v)
dev.off()

## 4. Assumption checks and hypothesis tests --------------------------------
results <- do.call(rbind, lapply(vars, function(v) {
  m <- df[[v]][df$y == 1]; b <- df[[v]][df$y == 0]
  pooled <- sqrt(((length(m) - 1) * var(m) + (length(b) - 1) * var(b)) /
                 (length(m) + length(b) - 2))
  tt <- t.test(m, b)                              # Welch
  wt <- wilcox.test(m, b)                         # Mann-Whitney U
  data.frame(variable = v,
             shapiro_p_M = shapiro.test(m)$p.value,
             shapiro_p_B = shapiro.test(b)$p.value,
             F_test_p = var.test(m, b)$p.value,
             welch_t = unname(tt$statistic), welch_p = tt$p.value,
             W = unname(wt$statistic), wilcox_p = wt$p.value,
             cohens_d = (mean(m) - mean(b)) / pooled,
             r_with_diagnosis = cor(df[[v]], df$y))
}))
results$wilcox_p_holm <- p.adjust(results$wilcox_p, method = "holm")
print(format(results, digits = 4))

# Chi-square: radius above the median vs diagnosis
tab <- table(large_radius = df$radius_mean > median(df$radius_mean), df$diagnosis)
tab; chisq.test(tab)

## 5. Correlation and multicollinearity -------------------------------------
cm <- cor(df[, vars]); round(cm, 3)
cor.test(df$radius_mean, df$concave_points_mean)
png("figures_r/pairs.png", 1600, 1600, res = 150)
pairs(df[, vars], col = ifelse(df$y == 1, "red", "blue"), pch = 20, cex = 0.5)
dev.off()
vif <- function(v) setNames(diag(solve(cor(df[, v]))), v)
vif(c("radius_mean", "perimeter_mean", "area_mean"))
vif(vars)

## 6. Stratified train/test split and folds (fixed rule, no randomness) -----
df$set <- "train"; df$fold <- 0
for (k in 0:1) {
  i <- which(df$y == k)
  df$set[i[seq(5, length(i), by = 5)]] <- "test"   # every 5th row per class
  tr <- i[df$set[i] == "train"]
  df$fold[tr] <- (seq_along(tr) - 1) %% 10 + 1     # folds 1..10
}
train <- df[df$set == "train", ]; test <- df[df$set == "test", ]
table(df$set, df$diagnosis)

## 7. Logistic regression ---------------------------------------------------
f_full <- reformulate(vars, "y")
f_red  <- y ~ radius_mean + texture_mean + smoothness_mean + concave_points_mean
full    <- glm(f_full, family = binomial, data = train)
reduced <- glm(f_red,  family = binomial, data = train)
summary(full); summary(reduced)
AIC(full, reduced)
anova(reduced, full, test = "Chisq")                 # likelihood-ratio test
1 - reduced$deviance / reduced$null.deviance         # McFadden pseudo R2
exp(coef(reduced) * c(1, sapply(train[, names(coef(reduced))[-1]], sd)))  # OR per SD

## 8. Metrics and 10-fold cross-validation ----------------------------------
auc <- function(y, p) {
  r <- rank(p); n1 <- sum(y == 1); n0 <- sum(y == 0)
  (sum(r[y == 1]) - n1 * (n1 + 1) / 2) / (n1 * n0)
}
metrics <- function(y, p, th = 0.5) {
  q <- as.integer(p >= th)
  TP <- sum(q == 1 & y == 1); TN <- sum(q == 0 & y == 0)
  FP <- sum(q == 1 & y == 0); FN <- sum(q == 0 & y == 1)
  c(TP = TP, TN = TN, FP = FP, FN = FN,
    accuracy = (TP + TN) / length(y), sensitivity = TP / (TP + FN),
    specificity = TN / (TN + FP), precision = TP / (TP + FP),
    F1 = 2 * TP / (2 * TP + FP + FN), AUC = auc(y, p))
}
cross_validate <- function(formula) {
  oof <- numeric(nrow(train))
  per_fold <- t(sapply(1:10, function(k) {
    m <- glm(formula, family = binomial, data = train[train$fold != k, ])
    v <- train$fold == k
    oof[v] <<- predict(m, train[v, ], type = "response")
    metrics(train$y[v], oof[v])
  }))
  list(per_fold = per_fold, mean = colMeans(per_fold),
       sd = apply(per_fold, 2, sd), oof = oof)
}
cv_full <- cross_validate(f_full); cv_red <- cross_validate(f_red)
round(cv_red$per_fold, 4)
round(rbind(full = cv_full$mean, reduced = cv_red$mean), 4)
round(rbind(full = cv_full$sd, reduced = cv_red$sd), 4)
# Threshold comparison uses out-of-fold training predictions, not the test set
t(sapply(c(0.2, 0.3, 0.4, 0.5, 0.6), function(th)
  c(threshold = th, metrics(train$y, cv_red$oof, th))))

## 9. Final test-set evaluation ---------------------------------------------
p_test <- predict(reduced, test, type = "response")
table(Actual = test$y, Predicted = as.integer(p_test >= 0.5))
round(metrics(test$y, p_test, 0.5), 4)
round(metrics(test$y, p_test, 0.3), 4)
round(metrics(test$y, predict(full, test, type = "response")), 4)
mean((p_test - test$y)^2)                            # Brier score

png("figures_r/roc.png", 900, 800, res = 150)
th <- c(Inf, sort(unique(p_test), decreasing = TRUE))
tpr <- sapply(th, function(t) mean(p_test[test$y == 1] >= t))
fpr <- sapply(th, function(t) mean(p_test[test$y == 0] >= t))
plot(fpr, tpr, type = "l", lwd = 2, xlab = "1 - Specificity",
     ylab = "Sensitivity", main = "Test ROC curve"); abline(0, 1, lty = 2)
dev.off()

## 10. Diagnostics ------------------------------------------------------------
vif(c("radius_mean", "texture_mean", "smoothness_mean", "concave_points_mean"))
png("figures_r/diagnostics.png", 1400, 1200, res = 150); par(mfrow = c(2, 2))
plot(reduced); dev.off()
cook <- cooks.distance(reduced)
max(cook); sum(cook > 4 / nrow(train))
sum(abs(residuals(reduced, "deviance")) > 2)

# Box-Tidwell check: add x*log(x) one predictor at a time
for (v in c("radius_mean", "texture_mean", "smoothness_mean", "concave_points_mean")) {
  x <- train[[v]]; train$bt <- ifelse(x > 0, x * log(x), 0)
  m <- glm(update(f_red, . ~ . + bt), family = binomial, data = train)
  cat(v, "Box-Tidwell p =", coef(summary(m))["bt", 4], "\n")
}

# Hosmer-Lemeshow goodness of fit (10 groups)
p <- fitted(reduced)
g <- cut(p, quantile(p, seq(0, 1, 0.1)), include.lowest = TRUE)
O <- tapply(train$y, g, sum); E <- tapply(p, g, sum); n <- table(g)
HL <- sum((O - E)^2 / (E * (1 - E / n)))
c(HL = HL, p_value = pchisq(HL, 8, lower.tail = FALSE))
sessionInfo()
