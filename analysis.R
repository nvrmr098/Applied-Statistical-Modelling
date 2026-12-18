# ==== CHUNK 1: Setup and data loading
# B105 Applied Statistical Modelling - Reassessment
# Google Play Store Apps: statistical analysis in base R
# Dataset: https://www.kaggle.com/datasets/lava18/google-play-store-apps

set.seed(105)                                   # reproducible sampling
dir.create("figures", showWarnings = FALSE)

apps_raw <- read.csv("data/googleplaystore.csv", stringsAsFactors = FALSE,
                     check.names = FALSE)
dim(apps_raw)                                   # 10841 rows, 13 columns
str(apps_raw)
colSums(is.na(apps_raw))                        # missing values per column

# ==== CHUNK 2: Data cleaning
apps <- apps_raw

# 1) Remove the one corrupted row (columns shifted, Rating = 19)
apps <- apps[apps$Category != "1.9", ]

# 2) Remove duplicated apps: keep the row with the most reviews
apps$Reviews <- as.numeric(apps$Reviews)
apps <- apps[order(apps$App, -apps$Reviews), ]
apps <- apps[!duplicated(apps$App), ]

# 3) Convert text columns into numbers
apps$Installs <- as.numeric(gsub("[+,]", "", apps$Installs))
apps$Price    <- as.numeric(gsub("\\$", "", apps$Price))
size_txt      <- apps$Size
size_num      <- suppressWarnings(as.numeric(gsub("[Mk]", "", size_txt)))
apps$SizeMB   <- ifelse(grepl("k$", size_txt), size_num / 1024, size_num)
# "Varies with device" becomes NA (no numeric size available)
apps$Updated  <- as.Date(apps$`Last Updated`, format = "%B %d, %Y")
apps$DaysSinceUpdate <- as.numeric(max(apps$Updated) - apps$Updated)

# 4) Factors
apps$Type          <- factor(apps$Type, levels = c("Free", "Paid"))
apps$ContentRating <- factor(apps$`Content Rating`)
apps <- apps[!is.na(apps$Type), ]

nrow(apps)                                      # apps left after cleaning
summary(apps[, c("Rating", "Reviews", "Installs", "Price", "SizeMB")])

# ==== CHUNK 3: Descriptive statistics
rated <- apps[!is.na(apps$Rating), ]            # apps that have a rating

describe <- function(x) c(n = length(x), mean = mean(x), median = median(x),
                          sd = sd(x), min = min(x), max = max(x))
round(describe(rated$Rating), 3)
round(t(sapply(split(rated$Rating, rated$Type), describe)), 3)

table(apps$Type)
round(prop.table(table(apps$Type)) * 100, 1)    # % free vs paid
sort(table(apps$Category), decreasing = TRUE)[1:10]

# correlation between numeric variables (log scale for skewed counts)
num <- data.frame(Rating = rated$Rating, logReviews = log10(rated$Reviews + 1),
                  logInstalls = log10(rated$Installs + 1), SizeMB = rated$SizeMB)
round(cor(num, use = "complete.obs", method = "spearman"), 2)

# ==== CHUNK 4: Exploratory plots
png("figures/fig1_eda.png", width = 1600, height = 1100, res = 160)
par(mfrow = c(2, 2))
hist(rated$Rating, breaks = 40, col = "steelblue", main = "Distribution of ratings",
     xlab = "Rating (1-5)")
hist(log10(apps$Installs + 1), breaks = 20, col = "darkorange",
     main = "Installs (log10 scale)", xlab = "log10(Installs + 1)")
boxplot(Rating ~ Type, data = rated, col = c("lightgreen", "salmon"),
        main = "Rating by app type", ylab = "Rating")
plot(log10(rated$Reviews + 1), rated$Rating, pch = 16, cex = 0.4,
     col = rgb(0, 0, 1, 0.2), main = "Rating vs reviews",
     xlab = "log10(Reviews + 1)", ylab = "Rating")
dev.off()

# ==== CHUNK 5: H1 - Free vs Paid ratings (assumptions)
free_r <- rated$Rating[rated$Type == "Free"]
paid_r <- rated$Rating[rated$Type == "Paid"]

# Normality: Shapiro-Wilk allows max 5000 values, so test a random sample
shapiro.test(sample(free_r, 500))
shapiro.test(sample(paid_r, 500))
# Equal variances
var.test(free_r, paid_r)

png("figures/fig2_qq.png", width = 1600, height = 700, res = 160)
par(mfrow = c(1, 2))
qqnorm(free_r, main = "Q-Q plot: Free apps", pch = 16, cex = 0.4); qqline(free_r, col = "red")
qqnorm(paid_r, main = "Q-Q plot: Paid apps", pch = 16, cex = 0.4); qqline(paid_r, col = "red")
dev.off()

# ==== CHUNK 6: H1 - Tests
# Welch t-test (does not assume equal variances; large n -> CLT)
t_res <- t.test(paid_r, free_r, alternative = "two.sided", var.equal = FALSE)
t_res
# Non-parametric check because ratings are not normal
w_res <- wilcox.test(paid_r, free_r, alternative = "two.sided")
w_res
# Effect size: Cohen's d
pooled_sd <- sqrt(((length(paid_r) - 1) * var(paid_r) +
                   (length(free_r) - 1) * var(free_r)) /
                  (length(paid_r) + length(free_r) - 2))
cohens_d <- (mean(paid_r) - mean(free_r)) / pooled_sd
round(cohens_d, 3)

# ==== CHUNK 7: H2 - Rating across categories (ANOVA)
top6 <- names(sort(table(rated$Category), decreasing = TRUE))[1:6]
cat_df <- rated[rated$Category %in% top6, c("Rating", "Category")]
cat_df$Category <- factor(cat_df$Category)
aggregate(Rating ~ Category, data = cat_df,
          FUN = function(x) round(c(n = length(x), mean = mean(x), sd = sd(x)), 3))

aov_model <- aov(Rating ~ Category, data = cat_df)
summary(aov_model)

# Assumptions
shapiro.test(sample(residuals(aov_model), 500))  # normality of residuals
bartlett.test(Rating ~ Category, data = cat_df)  # equal variances

# ==== CHUNK 8: H2 - Robust alternatives and post-hoc
oneway.test(Rating ~ Category, data = cat_df, var.equal = FALSE)  # Welch ANOVA
kruskal.test(Rating ~ Category, data = cat_df)                    # Kruskal-Wallis
tk <- TukeyHSD(aov_model)
tk_tab <- as.data.frame(tk$Category)
tk_tab[tk_tab$`p adj` < 0.05, ]                                   # significant pairs
# Effect size: eta squared
ss <- summary(aov_model)[[1]]$`Sum Sq`
round(ss[1] / sum(ss), 4)

png("figures/fig3_category.png", width = 1600, height = 800, res = 160)
par(mar = c(5, 10, 3, 1))
boxplot(Rating ~ Category, data = cat_df, horizontal = TRUE, las = 1,
        col = "lightblue", main = "Rating by category (top 6 categories)", ylab = "")
dev.off()

# ==== CHUNK 9: H3 - Logistic regression: data preparation
model_df <- apps[!is.na(apps$Rating) & !is.na(apps$SizeMB), ]
model_df$Popular <- ifelse(model_df$Installs >= 1e6, 1, 0)   # 1M+ installs
model_df$Paid    <- ifelse(model_df$Type == "Paid", 1, 0)
model_df$Teen    <- ifelse(model_df$ContentRating == "Everyone", 0, 1)
model_df$logSize <- log10(model_df$SizeMB)
model_df$logDays <- log10(model_df$DaysSinceUpdate + 1)
table(model_df$Popular)

# Stratified 70/30 train-test split (keeps the same share of popular apps)
idx_pop  <- which(model_df$Popular == 1)
idx_not  <- which(model_df$Popular == 0)
train_id <- c(sample(idx_pop, round(0.7 * length(idx_pop))),
              sample(idx_not, round(0.7 * length(idx_not))))
train <- model_df[train_id, ]
test  <- model_df[-train_id, ]
round(c(train = mean(train$Popular), test = mean(test$Popular)), 3)

# ==== CHUNK 10: H3 - Fit model and check assumptions
logit <- glm(Popular ~ Rating + logSize + logDays + Paid + Teen,
             data = train, family = "binomial")
summary(logit)
round(exp(cbind(OddsRatio = coef(logit), confint.default(logit))), 3)

# Multicollinearity: VIF computed by hand (VIF = 1 / (1 - R^2))
preds <- c("Rating", "logSize", "logDays", "Paid", "Teen")
vif <- sapply(preds, function(v) {
  r2 <- summary(lm(reformulate(setdiff(preds, v), v), data = train))$r.squared
  1 / (1 - r2)
})
round(vif, 2)

# Comparison with a null model (AIC and likelihood-ratio test)
null_model <- glm(Popular ~ 1, data = train, family = "binomial")
AIC(null_model, logit)
anova(null_model, logit, test = "Chisq")

# ==== CHUNK 11: H3 - Evaluation on the test set
prob <- predict(logit, newdata = test, type = "response")
pred <- ifelse(prob > 0.5, 1, 0)
cm <- table(Predicted = pred, Actual = test$Popular)
cm
TP <- cm["1", "1"]; TN <- cm["0", "0"]; FP <- cm["1", "0"]; FN <- cm["0", "1"]
accuracy  <- (TP + TN) / sum(cm)
precision <- TP / (TP + FP)
recall    <- TP / (TP + FN)
f1        <- 2 * precision * recall / (precision + recall)
round(c(accuracy = accuracy, precision = precision, recall = recall, F1 = f1), 3)
round(max(mean(test$Popular), 1 - mean(test$Popular)), 3)   # baseline accuracy

# ROC curve and AUC without extra packages
thr <- seq(0, 1, by = 0.01)
tpr <- sapply(thr, function(t) mean(prob[test$Popular == 1] > t))
fpr <- sapply(thr, function(t) mean(prob[test$Popular == 0] > t))
auc <- sum(diff(rev(fpr)) * (head(rev(tpr), -1) + tail(rev(tpr), -1)) / 2)
round(auc, 3)

png("figures/fig4_roc.png", width = 900, height = 900, res = 160)
plot(fpr, tpr, type = "l", lwd = 2, col = "darkblue", xlab = "False positive rate",
     ylab = "True positive rate", main = paste("ROC curve, AUC =", round(auc, 3)))
abline(0, 1, lty = 2, col = "grey")
dev.off()

sessionInfo()
