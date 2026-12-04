###############################################################################
# PRACTICAL 5: Simple and Multiple Linear Regression on mtcars
# Problem Statement: Using the built-in mtcars dataset in R,
# (a) study the relationship between mileage (mpg) and car weight (wt): fit a
#     simple linear regression model, interpret coefficients, R-squared and
#     significance tests, plot the fitted line, perform residual analysis and
#     check model assumptions.
# (b) study the effect of weight (wt), horsepower (hp) and displacement (disp)
#     on mpg: fit a multiple linear regression model, interpret coefficients,
#     R-squared, adjusted R-squared and F-test, examine residual diagnostics,
#     obtain predicted values of mpg, and compare the multiple regression
#     model with the simple regression model.
###############################################################################
data(mtcars)
library(lmtest)
model1 <- lm(mpg ~ wt, data = mtcars)
summary(model1)
coef(model1)
confint(model1)
plot(mtcars$wt, mtcars$mpg, pch = 19, col = "blue",
     main = "mpg vs Weight with Fitted Regression Line",
     xlab = "Weight (1000 lbs)", ylab = "mpg")
abline(model1, col = "red", lwd = 2)
par(mfrow = c(2, 2))
plot(model1)
par(mfrow = c(1, 1))
shapiro.test(residuals(model1))
bptest(model1)
dwtest(model1)
model2 <- lm(mpg ~ wt + hp + disp, data = mtcars)
summary(model2)
confint(model2)
anova(model2)
par(mfrow = c(2, 2))
plot(model2)
par(mfrow = c(1, 1))
shapiro.test(residuals(model2))
bptest(model2)
dwtest(model2)
library(car)
vif(model2)
pred <- data.frame(Car = rownames(mtcars), Actual = mtcars$mpg,
                   Predicted = round(fitted(model2), 2),
                   Residual = round(residuals(model2), 2))
head(pred, 10)
predict(model2, newdata = data.frame(wt = 3, hp = 150, disp = 200), interval = "prediction")
comp <- data.frame(
  Model = c("Simple (wt)", "Multiple (wt + hp + disp)"),
  R2 = c(summary(model1)$r.squared, summary(model2)$r.squared),
  Adj_R2 = c(summary(model1)$adj.r.squared, summary(model2)$adj.r.squared),
  Resid_SE = c(summary(model1)$sigma, summary(model2)$sigma),
  AIC = c(AIC(model1), AIC(model2))
)
comp[, -1] <- round(comp[, -1], 4)
comp
anova(model1, model2)

###############################################################################
# PRACTICAL 6: Regression Analysis of Monthly Retail Sales (Excel Dataset)
# Problem Statement: Create an Excel dataset (retail_sales_data.xlsx, sheet
# "Sales", 36 monthly observations) for studying the factors affecting monthly
# sales of a retail store (Monthly Sales = dependent; Advertising Expenditure,
# Number of Customers, Discount Offered, Number of Salespersons and Store Size
# = independent). Import it into R and perform simple and multiple regression,
# check assumptions, and examine multicollinearity (correlation matrix, VIF).
###############################################################################
library(readxl)
sales <- read_excel("retail_sales_data.xlsx")
sales <- as.data.frame(sales)
str(sales)
dim(sales)
head(sales)
summary(sales[, -1])
colSums(is.na(sales))
m_adv <- lm(Monthly_Sales ~ Advertising_Expenditure, data = sales)
m_cust <- lm(Monthly_Sales ~ Customers,    data = sales)
m_disc <- lm(Monthly_Sales ~ Discount,     data = sales)
m_sp <- lm(Monthly_Sales ~ Salespersons, data = sales)
m_size <- lm(Monthly_Sales ~ Store_Size,   data = sales)
summary(m_adv)
summary(m_cust)
summary(m_disc)
summary(m_sp)
summary(m_size)
models <- list(Advertising = m_adv, Customers = m_cust, Discount = m_disc,
               Salespersons = m_sp, StoreSize = m_size)
tab <- data.frame(
  Variable = names(models),
  Intercept = sapply(models, function(m) coef(m)[1]),
  Slope = sapply(models, function(m) coef(m)[2]),
  R2 = sapply(models, function(m) summary(m)$r.squared),
  p_value = sapply(models, function(m) summary(m)$coefficients[2, 4])
)
rownames(tab) <- NULL
tab$Intercept <- round(tab$Intercept, 2)
tab$Slope <- round(tab$Slope, 4)
tab$R2 <- round(tab$R2, 4)
tab$p_value <- signif(tab$p_value, 3)
tab
par(mfrow = c(2, 3))
plot(sales$Advertising_Expenditure, sales$Monthly_Sales, pch = 19, col = "blue",
     main = "Sales vs Advertising", xlab = "Advertising (Rs)", ylab = "Sales (Rs)")
abline(m_adv, col = "red", lwd = 2)
plot(sales$Customers, sales$Monthly_Sales, pch = 19, col = "darkgreen",
     main = "Sales vs Customers", xlab = "Customers", ylab = "Sales (Rs)")
abline(m_cust, col = "red", lwd = 2)
plot(sales$Discount, sales$Monthly_Sales, pch = 19, col = "purple",
     main = "Sales vs Discount", xlab = "Discount (%)", ylab = "Sales (Rs)")
abline(m_disc, col = "red", lwd = 2)
plot(sales$Salespersons, sales$Monthly_Sales, pch = 19, col = "orange",
     main = "Sales vs Salespersons", xlab = "Salespersons", ylab = "Sales (Rs)")
abline(m_sp, col = "red", lwd = 2)
plot(sales$Store_Size, sales$Monthly_Sales, pch = 19, col = "brown",
     main = "Sales vs Store Size", xlab = "Store Size (sq. ft.)", ylab = "Sales (Rs)")
abline(m_size, col = "red", lwd = 2)
par(mfrow = c(1, 1))
full_model <- lm(Monthly_Sales ~ Advertising_Expenditure + Customers + Discount +
                   Salespersons + Store_Size, data = sales)
summary(full_model)
confint(full_model)
anova(full_model)
library(lmtest)
par(mfrow = c(2, 2))
plot(full_model)
par(mfrow = c(1, 1))
shapiro.test(residuals(full_model))
bptest(full_model)
dwtest(full_model)
library(car)
ivs <- sales[, c("Advertising_Expenditure", "Customers", "Discount", "Salespersons",
                 "Store_Size")]
round(cor(ivs), 3)
pairs(ivs, pch = 19, col = "steelblue", main = "Scatterplot Matrix of Independent Variables")
vif(full_model)
