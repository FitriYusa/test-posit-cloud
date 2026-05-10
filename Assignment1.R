#Load the data, create a summary of the dataset
df<-read.csv("Buy_Now_Pay_Later_BNPL_CreditRisk_Dataset.csv")
head(df)
str(df)
summary(df)

#Select two variables to use for analysis (store in dti and risk)
dti   <- df$debt_to_income_ratio
risk  <- df$risk_score

#Create a function called describe_var to give summary for selected variable
describe_var <- function(x, var_name) {
  
  # calculate quantile Q1, Q2, Q3
  q <- quantile(x, probs = c(0.25, 0.5, 0.75))
  
  cat("==============================\n")
  cat("Variable:", var_name, "\n")
  cat("==============================\n")
  cat("Mean           :", mean(x), "\n")
  cat("Median         :", median(x), "\n")
  cat("Mode           :", as.numeric(names(sort(table(x), decreasing=TRUE)[1])), "\n")
  cat("Std Deviation  :", sd(x), "\n")
  cat("Variance       :", var(x), "\n")
  cat("Range          :", range(x)[1], "to", range(x)[2], "\n")
  cat("Q1             :", q[1], "\n")
  cat("Q2 (Median)    :", q[2], "\n")
  cat("Q3             :", q[3], "\n")
  cat("IQR            :", IQR(x), "\n")
  cat("CV (%)         :", round((sd(x)/mean(x))*100, 2), "\n\n")
}
describe_var(dti,  "Debt-to-Income Ratio")
describe_var(risk, "Risk Score")

#Create 2x2 plot layout
par(mfrow = c(2, 2))

#Histograms
hist(dti,
     main  = "Histogram: Debt-to-Income Ratio",
     xlab  = "DTI Ratio",
     col   = "steelblue",
     breaks = 30)

hist(risk,
     main  = "Histogram: Risk Score",
     xlab  = "Risk Score",
     col   = "tomato",
     breaks = 30)

#Boxplots
boxplot(dti,
        main     = "Boxplot: Debt-to-Income Ratio",
        ylab     = "DTI Ratio",
        col      = "steelblue",
        horizontal = FALSE)

boxplot(risk,
        main     = "Boxplot: Risk Score",
        ylab     = "Risk Score",
        col      = "tomato",
        horizontal = FALSE)

# Reset plot layout
par(mfrow = c(1, 1))


#Part B
#Store mean in sd in m and s respectively
m  <- mean(risk)
s  <- sd(risk)

cat("Mean:", m, "\n")
cat("SD:  ", s, "\n\n")

#Define the three intervals
within_1sd <- risk[risk >= (m - s)   & risk <= (m + s)]
within_2sd <- risk[risk >= (m - 2*s) & risk <= (m + 2*s)]
within_3sd <- risk[risk >= (m - 3*s) & risk <= (m + 3*s)]

#Calculate actual proportions
n <- length(risk)
cat("Within 1 SD:", round(length(within_1sd)/n * 100, 2), "%  (expected ~68%)\n")
cat("Within 2 SD:", round(length(within_2sd)/n * 100, 2), "%  (expected ~95%)\n")
cat("Within 3 SD:", round(length(within_3sd)/n * 100, 2), "%  (expected ~99.7%)\n")

# QQ-plot for Risk Score
qqnorm(risk,
       main = "QQ-Plot: Risk Score",
       col  = "tomato",
       pch  = 16)
qqline(risk,
       col = "blue",
       lwd = 2)

# Shapiro-Wilk test
shapiro.test(risk)


#Part C
#Scatter plot with regression line
plot(dti, risk,
     main = "Scatter Plot: DTI Ratio vs Risk Score",
     xlab = "Debt-to-Income Ratio",
     ylab = "Risk Score",
     col  = "steelblue",
     pch  = 16,
     cex  = 0.6)
abline(lm(risk ~ dti),
       col = "red",
       lwd = 2)

#Store means for both variables
x_bar <- mean(dti)
y_bar <- mean(risk)

#Calculate Sxx, Syy, Sxy
Sxx <- sum((dti  - x_bar)^2)
Syy <- sum((risk - y_bar)^2)
Sxy <- sum((dti  - x_bar) * (risk - y_bar))

cat("Sxx:", Sxx, "\n")
cat("Syy:", Syy, "\n")
cat("Sxy:", Sxy, "\n\n")

#Apply Pearson formula
r <- Sxy / sqrt(Sxx * Syy)
cat("Pearson r (manual):", round(r, 4), "\n")
#Using the build in Pearson formula
cat("Pearson r (built-in):", round(cor(dti, risk), 4), "\n")