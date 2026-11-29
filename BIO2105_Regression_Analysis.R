# ==============================================================================
# Formative Assessment 12: Regression Analysis 
# BIO2105 - Group 2 - Biostatistics
# ==============================================================================

#Authors: Ayap, Princess Amberlin Mae | Domingo, Margaret | Ferrer, Phoebe Anne | Pepito, Yvonna Roselle 
#Section 4

#November 29, 2026


# ==============================================================================
# Part I: Black Cherry Trees Dataset (`trees`) — 18 Points
# ==============================================================================
#The built-in `trees` dataset contains measurements of diameter (`Girth`, in inches at 4 ft 6 in above ground), `Height` (in feet), and timber `Volume` (in cubic feet) for n = 31 felled black cherry trees. Here, we investigate whether tree girth (x) can predict timber volume (y).

# ==============================================================================
# Task 1: Variable Roles & Data Exploration (2 Points)
# ==============================================================================
# Load built-in dataset
data(trees)

# Inspect first few rows, structure, and summary statistics
head(trees)
str(trees)
summary(trees[, c("Girth", "Volume")])

#Your Interpretation (Task 1):
#
# - Predictor (x) = Tree Girth (Girth), inches (in).
# - Response (y) = Timber Volume (Volume), cubic feet (ft^3 / cu ft)
# - Correlation is symmetric (r(x,y) = r(y,x)) because it just measures how strongly two variables move together after standardizing them into z-scores. Since multiplying two numbers gives the same answer no matter the order, flipping x and y doesn't change r. Regression is not symmetric because it actually tries to find y using x by minimizing vertical distances from the line. If you swap x and y, it minimizes horizontal distances instead, which gives you a completely different Slope and intercept.

# ==============================================================================
# Task 2: Scatter Plot with Fitted Regression Line (3 Points)
# ==============================================================================
# Fit simple linear regression model
tree_model <- lm(Volume ~ Girth, data = trees)

# Create scatter plot with OLS regression line
plot(trees$Girth, trees$Volume,
     xlab = "Tree Girth (inches)",
     ylab = "Timber Volume (cubic feet)",
     main = "Black Cherry Trees: Girth vs. Timber Volume (n = 31)",
     pch = 19, col = "steelblue", cex = 1.2)

grid(col = "gray80")
abline(tree_model, col = "darkorange", lwd = 2)

legend("topleft",
       legend = c("Observed Trees", "OLS Regression Line"),
       pch = c(19, NA),
       lty = c(NA, 1),
       col = c("steelblue", "darkorange"),
       lwd = c(NA, 2))

#Your Interpretation (Task 2):
#
# - Direction: Using the scatter plot, it seems that the relationship between tree girth and timber volume is positive. When the tree's girth gets larger, its timber volume also increases.
# - Form: It is mostly linear, though the points curve upward just a little bit at the very top for the thickest trees.
# - Strength: It is very strong. Almost all the points sit pretty close to the orange regression line with no major outliers.

# ==============================================================================
# Task 3: Pearson's Correlation Coefficient (r) — Built-in vs. Manual Formula (3 Points)
# ==============================================================================
# Built-in Pearson correlation
r_builtin <- cor(trees$Girth, trees$Volume)

print(paste("Built-in correlation r =", round(r_builtin, 6)))

# Manual calculation using standardized units
n <- nrow(trees)
x_bar <- mean(trees$Girth)
y_bar <- mean(trees$Volume)
s_x <- sd(trees$Girth)
s_y <- sd(trees$Volume)

r_manual <- (1 / (n - 1)) * sum(
  ((trees$Girth - x_bar) / s_x) *
    ((trees$Volume - y_bar) / s_y)
)

print(paste("Manual correlation r =", round(r_manual, 6)))

# Significance test for correlation
cor.test(trees$Girth, trees$Volume)

# Interpretation (Task 3):
# The Pearson correlation coefficient is 0.967119, indicating a very
# strong positive linear relationship between Girth and Volume.
# The manual calculation produced the same result as the built-in
# correlation function. The p-value is less than 0.05, showing that
# the relationship is statistically significant. Therefore, as
# Girth increases, Volume also tends to increase.

# ==============================================================================
# Task 4: Invariance Under Linear Transformation (2 Points)
# ==============================================================================
# Convert units
girth_cm <- 2.54 * trees$Girth
volume_L <- 28.3168 * trees$Volume

# Calculate correlation after unit conversion
r_metric <- cor(girth_cm, volume_L)

# Compare correlations
print(paste("Original r (in, ft^3):", round(r_builtin, 6)))
print(paste("Metric r (cm, L):", round(r_metric, 6)))
print(paste("Absolute difference:", abs(r_builtin - r_metric)))

# Interpretation (Task 4):
# The original and metric correlations are both 0.967119.
# The absolute difference is approximately zero, showing that
# converting Girth and Volume into metric units does not change
# the Pearson correlation coefficient. This confirms that
# correlation remains unchanged under positive linear scaling.

# ==============================================================================
# Task 5: Simple Linear Regression Estimation & Centroid Property (3 Points)
# ==============================================================================

# Extract OLS estimates (intercept b0 and slope b1)
coeffs <- coef(tree_model)
b0 <- coeffs[1]
b1 <- coeffs[2]
print(coeffs)

# Verify slope formula: b1 = r * (s_y / s_x)
b1_from_r <- r_builtin * (s_y / s_x)
print(paste("Slope from lm()          :", round(b1, 6)))
print(paste("Slope from r*(s_y/s_x)   :", round(b1_from_r, 6)))

#V Verify regression line passes through centroid (x_bar, y_bar)
y_hat_at_xbar <- b0 + b1  * x_bar
print(paste("Sample mean y_bar     :", round(y_bar, 6)))
print(paste("Predicted y at x_bar  :", round(y_hat_at_xbar, 6)))

# Interpretation (Task 5):
# Fitted regression equation: y_hat = -36.943459 + 5.065856x
  - (where $x$ is tree girth in inches and $\hat{y}$ is predicted timber volume in cubic feet
# - Slope (b1 = 5.065856): For every 1-inch increase in black cherry tree girth, the predicted timber volume increases by 5.07 cubic feet on average, within the observed range of girths
# - Intercept (b0 = -36.943459): This represents the predicted timber volume when tree girth is 0 inches. However, it does not have a physically meaningful interpretation here because a tree cannot have a girth of 0 inches or a negative timber volume (-36.94 cubic feet), and x = 0 lies far outside the observed data range (extrapolation).

# ==============================================================================
# Task 6: Coefficient of Determination (R^2) (2 Points)
# ==============================================================================

# Extract R^2 from model summary and verify R^2 = r^2
r_squared <- summary(tree_model)$r.squared
print(paste("R-squared from summary ():", round(r_squared, 5)))
print(paste("r^2 from correlation     :", round(r_bultin^2, 5)))

# Interpretation (Task 6):
# - Value of R^2 = 0.93532 or 93.53%
# - Approximately 93.53% of the total variation in black cherry tree timber volume is explained by its linear relationship with tree girth, while the remaining 6.47% of the variation is due to other factors (such as tree height, trunk taper, or natural biological variation).


# ==============================================================================
# Task 7: Inference for Slope & Confidence vs. Prediction Intervals (3 Points)
# ==============================================================================

# Full regression summary and 95% CI for parameters
summary(tree_model)
confint(tree_model, level = 0.95)

# New girth values for prediction
new_trees <- data.frame(Girth = c(10, 14, 18))

# 95% Confidence Interval for MEAN volume
ci_mean <- predict(tree_model, newdata = new_trees, interval = "confidence", level = 0.95)
print("95% Confidence Intervals (Mean Response):")
print(round(ci_mean, 3))

# 95% Prediction Interval for INDIVIDUAL tree volume
pi_indiv <- predict(tree_model, newdata = new_trees, interval = "prediction", level = 0.95)
print("95% Prediction Intervals (Individual Response):")
print(round(pi_indiv, 3))

# Interpretation (Task 7):
#
# - Hypothesis Test & CI for Slope (beta_1):
#   From the model summary, the slope b1 = 5.066 has a t-statistic of 20.48
#   (with df = 29 degrees of freedom) and a super small p-value of 8.64e-19
#   (p < 2e-16). The 95% confidence interval for the true slope is [4.560, 5.572]
#   cubic feet per inch. Since the p-value is way smaller than alpha = 0.05 (and
#   0 is not inside the confidence interval), we reject H0: beta_1 = 0. This
#   means tree girth is a statistically significant linear predictor of timber
#   volume.
# - Confidence vs. Prediction Interval at Girth = 14 inches:
#   At Girth = 14 inches, the predicted volume is 33.979 cu ft. The 95%
#   confidence interval for the mean volume is [32.371, 35.586] (a width of
#   3.215 cu ft), whereas the 95% prediction interval for a single individual
#   tree is [25.135, 42.822] (a width of 17.687 cu ft). Mathematically, the
#   prediction interval is much wider because its standard error formula
#   includes an extra "+ 1" under the square root (SE_pred = s * sqrt(1 + 1/n + ...)),
#   which accounts for both the uncertainty in estimating the average line and
#   the natural random scatter of an individual tree around that line.

# ==============================================================================
#Part II: American Women Height & Weight Dataset (`women`) — 12 Points
# ==============================================================================
#The built-in `women` dataset provides average weights (`weight`, in lbs) for American women aged 30–39 across n = 15 discrete heights (`height`, in inches, from 58 to 72 inches). We fit a simple linear regression predicting `weight` (y) from `height` (x) and evaluate model assumptions.

# ==============================================================================
# Task 8: Model Fitting & Scatter Plot (3 Points)
# ==============================================================================

data(women)
head(women)

women_model <- lm(weight ~ height, data = women)
summary(women_model)

plot(women$height, women$weight,
     xlab = "Height (inches)",
     ylab = "Weight (lbs)",
     main = "American Women (Ages 30-39): Height vs. Weight (n = 15)",
     pch = 19, col = "steelblue", cex = 1.2)
grid(col = "gray80")
abline(women_model, col = "darkorange", lwd = 2)
legend("topleft",
       legend = c("Observed Data", "OLS Regression Line"),
       pch = c(19, NA), lty = c(NA, 1),
       col = c("steelblue", "darkorange"), lwd = c(NA, 2))

# Interpretation (Task 8):
# - Fitted regression equation: y_hat = -87.51667 + 3.45000x
#   (where x is height in inches and y_hat is predicted average weight in lbs).
# - Coefficient of Determination: R^2 = 0.991 (99.1%).
# - Slope p-value: p = 1.09e-14 (t = 37.85, df = 13).
# - Assessment of Linear Fit: Based solely on R^2 = 0.991 and the scatter plot,
#   the linear fit appears extremely strong, with the data points clustering tightly
#   along the OLS regression line across the observed height range.

# ==============================================================================
# Task 9: ANOVA Table & Sum of Squares Decomposition (4 Points)
# ==============================================================================
# Load the women dataset
data(women)

# Fit the linear regression model
women_model <- lm(weight ~ height, data = women)

# Display the ANOVA table
anova(women_model)

# Calculate the sum of squares manually
y_obs <- women$weight
y_hat <- fitted(women_model)
res <- residuals(women_model)
y_mean <- mean(y_obs)

ss_total <- sum((y_obs - y_mean)^2)
ss_reg <- sum((y_hat - y_mean)^2)
ss_error <- sum(res^2)

# Display the results
print(paste("SS_Total:", round(ss_total, 4)))
print(paste("SS_Reg:", round(ss_reg, 4)))
print(paste("SS_Error:", round(ss_error, 4)))
print(paste("SS_Reg + SS_Error:", round(ss_reg + ss_error, 4)))
print(paste("R-squared:", round(ss_reg / ss_total, 6)))

# Check whether F = t^2
slope_t <- summary(women_model)$coefficients["height", "t value"]
print(paste("Slope t-statistic:", round(slope_t, 4)))
print(paste("Squared t-statistic:", round(slope_t^2, 4)))

# Interpretation:
# The ANOVA results show that height is a statistically significant
# predictor of weight, with an F-value of 1433 and a p-value of
# 1.091e-14. The total sum of squares (3362.9333) is equal to the
# sum of the regression sum of squares (3332.7000) and error sum
# of squares (30.2333). The R-squared value of 0.991010 indicates
# that approximately 99.10% of the variation in weight is explained
# by height. The squared t-statistic (1433.0243) is approximately
# equal to the F-statistic, confirming the relationship between
# the two tests in simple linear regression.

# ==============================================================================
# Task 10: Residual Diagnostics & Assumption Checking (5 Points)
# ==============================================================================
# 2x2 standard R diagnostic panel
par(mfrow = c(2, 2))
plot(women_model)
par(mfrow = c(1, 1))

# Dedicated Residuals vs. Fitted plot with zero reference line
plot(fitted(women_model), residuals(women_model),
     xlab = "Fitted Values (lbs)",
     ylab = "Residuals (lbs)",
     main = "Residuals vs. Fitted Values (women_model)",
     pch = 19, col = "steelblue", cex = 1.2)
grid(col = "gray80")
abline(h = 0, col = "red", lty = 2, lwd = 2)

# Your Interpretation (Task 10):
#
# - Linearity & Constant Variance: 
# Even though R^2 is super high (0.991), the Residuals vs. Fitted plot clearly shows a U-shaped (curved) pattern instead of randomly scattering around the zero line. The residuals are positive for shorter heights, dip negative in the middle, and go back up to positive for taller heights. This happens because the relationship between height and weight is slightly curved, so a straight line over-predicts in the middle and under-predicts at both ends.
# - Normality: 
# On the Normal Q-Q plot, the points in the middle stay fairly close to the diagonal reference line, but the points at both ends (the tails) pull away from the line. This suggests the residuals aren't completely normally distributed, which can be seen on the curved pattern seen in the first plot.
# - Conclusion: 
# Based on these plots, a high R^2 alone does not guarantee that a simple linear regression model satisfies all assumptions, checking residual plots is necessary to spot missing trends. It is because the residuals form a distinct U-shape, fitting a polynomial/quadratic model (adding a height^2 term) would likely describe weight as a function of height much better.
