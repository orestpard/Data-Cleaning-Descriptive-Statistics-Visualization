# -------------------------------
# Task 1: Data Cleaning
# -------------------------------

# a) Εισαγωγή δεδομένων και αντικατάσταση "*" με NA
df <- read.table("C:/Users/Pardalis Orestis/OneDrive/Έγγραφα/CollageLink Academy/Mini Project/data.txt", header = TRUE, sep = "", na.strings = "*", quote = "\"")
View(data)

# Έλεγχος για missing values
colSums(is.na(df))

# Έλεγχος τύπων μεταβλητών
str(df)

# b) Μετατροπή NE και COR σε factors
df$NE <- factor(df$NE, levels = c(0, 1), labels = c("NO", "YES"))
df$COR <- factor(df$COR, levels = c(0, 1), labels = c("NO", "YES"))

# c) Αφαίρεση γραμμών με τουλάχιστον 2 NAs
df <- df[rowSums(is.na(df)) < 2, ]

# d) Μετατροπή SQFT σε τετραγωνικά μέτρα και μετονομασία σε SQM
df$SQM <- round(df$SQFT / 10.764, 2)
df$SQFT <- NULL
View(data)

# e) Αντικατάσταση NAs με fitted values από γραμμική παλινδρόμηση
impute_with_lm <- function(varname, df) {
  formula <- as.formula(paste(varname, "~ ."))
  df_complete <- df[complete.cases(df), ]
  model <- lm(formula, data = df_complete)
  na_rows <- which(is.na(df[[varname]]))
  df[[varname]][na_rows] <- round(predict(model, newdata = df[na_rows, ]))
  return(df)
}

na_vars <- names(df)[colSums(is.na(df)) > 0]
for (v in na_vars) {
  df <- impute_with_lm(v, df)
}

# -------------------------------
# Task 2: Descriptive Statistics & Visualization
# -------------------------------

# a) Περιγραφικά μέτρα
library(dplyr)
library(ggplot2)

# Αριθμητικές μεταβλητές
numeric_vars <- sapply(df, is.numeric)
summary_stats <- df[, numeric_vars] %>%
  summarise_all(list(mean = mean, median = median, sd = sd, min = min, max = max))

# Κατηγορικές μεταβλητές
categorical_vars <- sapply(df, is.factor)
lapply(df[, categorical_vars], table)

# Πίνακας σχετικών συχνοτήτων για FEATS
prop.table(table(df$FEATS))

# b) Scatterplot για αριθμητικές μεταβλητές
pairs(df[, numeric_vars], main = "Scatterplot of Numeric Variables")

# c) Barplots για κατηγορικές και διακριτές μεταβλητές
par(mfrow = c(2, 2))
for (v in names(df)[categorical_vars | names(df) == "FEATS"]) {
  barplot(prop.table(table(df[[v]])), main = paste("Barplot of", v), col = rainbow(5))
}

# d) Boxplots της PRICE ανά κατηγορική μεταβλητή
par(mfrow = c(1, 2))
boxplot(PRICE ~ NE, data = df, col = "lightblue", main = "Boxplot of PRICE by NE")
boxplot(PRICE ~ COR, data = df, col = "lightgreen", main = "Boxplot of PRICE by COR")
title("Boxplots of PRICE for the categorical variables", outer = TRUE)

# e) Έλεγχος διαφοράς μέσων τιμών
t.test(PRICE ~ NE, data = df)
t.test(PRICE ~ COR, data = df)

# f) Κανονικότητα και λογαριθμικός μετασχηματισμός
library(e1071)
skew_vals <- sapply(df[, numeric_vars], skewness)
skewed_vars <- names(skew_vals[skew_vals > 1])

for (v in skewed_vars) {
  print(paste("Testing normality for", v))
  print(shapiro.test(df[[v]]))
  df[[paste0("log", v)]] <- log(df[[v]])
  print(shapiro.test(df[[paste0("log", v)]]))
}

# g) Επαναλαμβανόμενα scatterplots και boxplots για το τελικό dataset
final_numeric <- grep("^log|SQM|FEATS|AGE", names(df), value = TRUE)
pairs(df[, final_numeric], main = "Scatterplot of Transformed Numeric Variables")

par(mfrow = c(1, 2))
boxplot(logPRICE ~ NE, data = df, col = "orange", main = "logPRICE by NE")
boxplot(logPRICE ~ COR, data = df, col = "purple", main = "logPRICE by COR")
title("Boxplots of logPRICE for the categorical variables", outer = TRUE)

# -------------------------------
# Task 3: Data Mining
# -------------------------------

# a) Γραμμική παλινδρόμηση
lm_model <- lm(logPRICE ~ . - PRICE, data = df)
summary(lm_model)

# b) Stepwise επιλογή μοντέλου
step_model <- step(lm_model, direction = "both")
summary(step_model)
par(mfrow = c(2, 2))
plot(step_model)

# c) Δημιουργία catFEATS και ANOVA
df$catFEATS <- cut(df$FEATS, breaks = c(-1, 3, 7, Inf), labels = c("Low", "Moderate", "High"))
anova_model <- aov(logPRICE ~ catFEATS, data = df)
summary(anova_model)

# d) Logistic regression για NE
logit_model <- glm(NE ~ logPRICE + SQM + AGE + FEATS + COR + TAX, data = df, family = binomial)
newdata <- data.frame(logPRICE = log(1200), SQM = 180, AGE = 15, FEATS = 5, COR = factor("NO", levels = c("NO", "YES")), TAX = 1000)
predict(logit_model, newdata, type = "response")

# e) Decision tree για COR
library(rpart)
library(rpart.plot)
tree_model <- rpart(COR ~ logPRICE + SQM + AGE + FEATS + NE + TAX, data = df, method = "class")
rpart.plot(tree_model)

# Ακρίβεια πρόβλεψης
pred <- predict(tree_model, df, type = "class")
mean(pred == df$COR)

# Πρόβλεψη για νέο σπίτι
newhouse <- data.frame(logPRICE = log(1000), SQM = 150, AGE = 17, FEATS = 4, NE = factor("YES", levels = c("NO", "YES")), TAX = 800)
predict(tree_model, newhouse, type = "class")
