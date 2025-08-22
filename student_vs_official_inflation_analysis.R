# Step 1: Load data
X <- scan("./projekt_2/dane/Wlasna_Inflacja_table.txt", sep = '\n')  # Student self-measured inflation (2020–2023)
Y <- scan("./projekt_2/dane/Oficjalna_Inflacja_table.txt", sep = '\n')  # Official inflation data (2020–2023)

# Step 2: Line plot of both inflation series on the same chart
months <- seq.Date(from = as.Date("2020-01-01"), by = "month", length.out = length(X))

plot(months, X, type = "l", col = "blue", lwd = 2, ylim = range(c(X, Y)),
     xlab = "Time", ylab = "Inflation (%)", 
     main = "Comparison: Student Self-Measured Inflation vs Official Inflation")
lines(months, Y, col = "red", lwd = 2)

legend("topright", legend = c("Student self-measured inflation", "Official inflation"),
       col = c("blue", "red"), lty = 1, lwd = 2)

# Step 3: Boxplots of both inflation series
boxplot(X, Y, names = c("Student inflation", "Official inflation"), 
        main = "Comparison of Student vs Official Inflation", ylab = "Percent")

# Step 4: Boxplot of differences Xi - Yi
differences <- X - Y
boxplot(differences, 
        main = "Differences: Student Inflation - Official Inflation", 
        ylab = "Percent")

# Step 5: Hypothesis testing
# Null hypothesis (H0): Mean of student inflation <= mean of official inflation
# Alternative hypothesis (HA): Mean of student inflation > mean of official inflation

# Normality check (Shapiro-Wilk test)
shapiro_x <- shapiro.test(X)
shapiro_y <- shapiro.test(Y)
print(shapiro_x)
print(shapiro_y)

# Since normality is not guaranteed, perform Wilcoxon signed-rank test (paired data)
wilcox_test <- wilcox.test(X, Y, paired = TRUE, alternative = "greater")

# Display test result
print(wilcox_test)
