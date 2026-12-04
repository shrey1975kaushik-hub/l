###############################################################################
# PRACTICAL 1: Exploratory Data Analysis of the mtcars Dataset
# Problem Statement: Using the built-in mtcars dataset in R, perform a
# comprehensive exploratory data analysis of automobile characteristics and
# investigate the relationships among mileage, horsepower, weight, and number
# of cylinders.
###############################################################################
data(mtcars)
str(mtcars)
dim(mtcars)
sapply(mtcars, class)
head(mtcars)
summary(mtcars)
sum(is.na(mtcars))
vars <- mtcars[, c("mpg", "hp", "wt")]
desc <- data.frame(
  Mean = sapply(vars, mean),
  Median = sapply(vars, median),
  SD = sapply(vars, sd),
  Variance = sapply(vars, var),
  Min = sapply(vars, min),
  Max = sapply(vars, max)
)
round(desc, 3)
sapply(vars, quantile)
par(mfrow = c(1, 2))
hist(mtcars$mpg, breaks = 10, col = "skyblue", border = "white",
     main = "Histogram of mpg", xlab = "Miles per gallon")
boxplot(mpg ~ cyl, data = mtcars, col = c("lightgreen", "orange", "pink"),
        main = "mpg by Number of Cylinders", xlab = "Cylinders", ylab = "mpg")
par(mfrow = c(1, 1))
aggregate(mpg ~ cyl, data = mtcars,
          FUN = function(x) c(Mean = mean(x), SD = sd(x), Min = min(x), Max = max(x)))
par(mfrow = c(1, 2))
plot(mtcars$wt, mtcars$mpg, pch = 19, col = "blue",
     main = "mpg vs Weight", xlab = "Weight (1000 lbs)", ylab = "mpg")
abline(lm(mpg ~ wt, data = mtcars), col = "red", lwd = 2)
plot(mtcars$hp, mtcars$mpg, pch = 19, col = "darkgreen",
     main = "mpg vs Horsepower", xlab = "Horsepower", ylab = "mpg")
abline(lm(mpg ~ hp, data = mtcars), col = "red", lwd = 2)
par(mfrow = c(1, 1))
cor(mtcars$mpg, mtcars$wt)
cor(mtcars$mpg, mtcars$hp)
sel <- mtcars[, c("mpg", "disp", "hp", "drat", "wt", "qsec")]
round(cor(sel), 3)
pairs(sel, pch = 19, col = "steelblue", main = "Scatterplot Matrix (mtcars)")
par(mfrow = c(1, 3))
boxplot(mtcars$mpg, col = "skyblue", main = "mpg")
boxplot(mtcars$hp,  col = "orange",  main = "hp")
boxplot(mtcars$wt,  col = "pink",    main = "wt")
par(mfrow = c(1, 1))
for (v in c("mpg", "hp", "wt")) {
  out <- boxplot.stats(mtcars[[v]])$out
  cat("Outliers in", v, ":", out, "\n")
  if (length(out) > 0) print(mtcars[mtcars[[v]] %in% out, c("mpg", "hp", "wt")])
}

###############################################################################
# PRACTICAL 2: Exploratory Data Analysis of the iris Dataset
# Problem Statement: Using the built-in iris dataset in R, perform an
# exploratory data analysis of the four flower measurements and compare the
# three iris species using numerical and graphical methods.
###############################################################################
data(iris)
str(iris)
dim(iris)
head(iris)
tail(iris)
sapply(iris, class)
table(iris$Species)
num <- iris[, 1:4]
overall <- data.frame(
  Mean = sapply(num, mean),
  Median = sapply(num, median),
  SD = sapply(num, sd),
  Min = sapply(num, min),
  Max = sapply(num, max)
)
round(overall, 3)
sapply(num, quantile)
for (s in levels(iris$Species)) {
  cat("\n---", s, "---\n")
  print(round(sapply(iris[iris$Species == s, 1:4], function(x)
    c(Mean = mean(x), Median = median(x), SD = sd(x), Min = min(x),
      Q1 = unname(quantile(x, 0.25)), Q3 = unname(quantile(x, 0.75)), Max = max(x))), 3))
}
par(mfrow = c(2, 2))
hist(iris$Sepal.Length, col = "skyblue", border = "white", main = "Sepal Length", xlab = "cm")
hist(iris$Sepal.Width, col = "orange", border = "white", main = "Sepal Width", xlab = "cm")
hist(iris$Petal.Length, col = "pink", border = "white", main = "Petal Length", xlab = "cm")
hist(iris$Petal.Width, col = "lightgreen", border = "white", main = "Petal Width", xlab = "cm")
par(mfrow = c(1, 1))
par(mfrow = c(2, 2))
boxplot(Sepal.Length ~ Species, data = iris, col = c("lightgreen", "orange", "pink"),
        main = "Sepal Length by Species")
boxplot(Sepal.Width ~ Species, data = iris, col = c("lightgreen", "orange", "pink"),
        main = "Sepal Width by Species")
boxplot(Petal.Length ~ Species, data = iris, col = c("lightgreen", "orange", "pink"),
        main = "Petal Length by Species")
boxplot(Petal.Width ~ Species, data = iris, col = c("lightgreen", "orange", "pink"),
        main = "Petal Width by Species")
par(mfrow = c(1, 1))
for (v in names(iris)[1:4]) {
  for (s in levels(iris$Species)) {
    o <- boxplot.stats(iris[iris$Species == s, v])$out
    if (length(o) > 0) cat(v, "-", s, ": ", o, "\n")
  }
}
cols <- c("red", "darkgreen", "blue")[iris$Species]
par(mfrow = c(1, 2))
plot(iris$Sepal.Length, iris$Sepal.Width, col = cols, pch = 19,
     main = "Sepal Length vs Sepal Width", xlab = "Sepal Length", ylab = "Sepal Width")
legend("topright", legend = levels(iris$Species), col = c("red", "darkgreen", "blue"),
       pch = 19)
plot(iris$Petal.Length, iris$Petal.Width, col = cols, pch = 19,
     main = "Petal Length vs Petal Width", xlab = "Petal Length", ylab = "Petal Width")
legend("topleft", legend = levels(iris$Species), col = c("red", "darkgreen", "blue"), pch = 19)
par(mfrow = c(1, 1))
round(cor(iris[, 1:4]), 3)
pairs(iris[, 1:4], col = c("red", "darkgreen", "blue")[iris$Species], pch = 19,
      main = "Scatterplot Matrix of iris")
sapply(iris[, 1:4], function(x) summary(aov(x ~ iris$Species))[[1]][["F value"]][1])
aggregate(. ~ Species, data = iris, FUN = mean)

###############################################################################
# PRACTICAL 3: Exploratory Data Analysis of the airquality Dataset
# Problem Statement: Using the built-in airquality dataset in R, investigate
# the variation in air-quality measurements over different months and explore
# the relationships among ozone, solar radiation, wind speed, and temperature.
###############################################################################
data(airquality)
str(airquality)
dim(airquality)
sapply(airquality, class)
head(airquality)
summary(airquality)
miss_count <- colSums(is.na(airquality))
miss_pct <- round(colMeans(is.na(airquality)) * 100, 2)
data.frame(Missing = miss_count, Percent = miss_pct)
sum(complete.cases(airquality))
nrow(airquality) - sum(complete.cases(airquality))
summary(airquality[, c("Ozone", "Temp")])
sapply(airquality[, c("Ozone", "Temp")], sd, na.rm = TRUE)
aggregate(Ozone ~ Month, data = airquality,
          FUN = function(x) round(c(Mean = mean(x), Median = median(x), SD = sd(x),
                                    Max = max(x)), 2))
aggregate(Temp ~ Month, data = airquality,
          FUN = function(x) round(c(Mean = mean(x), Median = median(x), SD = sd(x),
                                    Max = max(x)), 2))
par(mfrow = c(2, 2))
hist(airquality$Ozone, col = "skyblue", border = "white", main = "Histogram of Ozone",
     xlab = "Ozone (ppb)")
hist(airquality$Temp, col = "orange", border = "white", main = "Histogram of Temp",
     xlab = "Temperature (F)")
boxplot(airquality$Ozone, col = "skyblue", main = "Boxplot of Ozone", ylab = "Ozone (ppb)")
boxplot(airquality$Temp, col = "orange", main = "Boxplot of Temp", ylab = "Temperature (F)")
par(mfrow = c(1, 1))
boxplot.stats(airquality$Ozone)$out
boxplot.stats(airquality$Temp)$out
par(mfrow = c(1, 2))
boxplot(Ozone ~ Month, data = airquality, col = "skyblue",
        main = "Ozone by Month", xlab = "Month (5 = May ... 9 = September)",
        ylab = "Ozone (ppb)")
boxplot(Temp ~ Month, data = airquality, col = "orange",
        main = "Temp by Month", xlab = "Month (5 = May ... 9 = September)",
        ylab = "Temperature (F)")
par(mfrow = c(1, 1))
par(mfrow = c(2, 2))
plot(airquality$Temp, airquality$Ozone, pch = 19, col = "red",
     main = "Ozone vs Temp", xlab = "Temp", ylab = "Ozone")
plot(airquality$Wind, airquality$Ozone, pch = 19, col = "blue",
     main = "Ozone vs Wind", xlab = "Wind", ylab = "Ozone")
plot(airquality$Solar.R, airquality$Ozone, pch = 19, col = "darkgreen",
     main = "Ozone vs Solar.R", xlab = "Solar.R", ylab = "Ozone")
plot(airquality$Wind, airquality$Temp, pch = 19, col = "purple",
     main = "Temp vs Wind", xlab = "Wind", ylab = "Temp")
par(mfrow = c(1, 1))
vars <- airquality[, c("Ozone", "Temp", "Wind", "Solar.R")]
round(cor(vars, use = "complete.obs"), 3)
pairs(vars, pch = 19, col = "steelblue", main = "Scatterplot Matrix (airquality)")
airquality[which(airquality$Ozone %in% boxplot.stats(airquality$Ozone)$out), ]
mean(airquality$Ozone, na.rm = TRUE)
mean(airquality$Ozone[complete.cases(airquality)])
table(Month = airquality$Month, OzoneMissing = is.na(airquality$Ozone))
round(cor(airquality[, 1:4], use = "pairwise.complete.obs"), 3)
round(tapply(airquality$Ozone, airquality$Month, mean, na.rm = TRUE), 2)
round(tapply(airquality$Temp, airquality$Month, mean), 2)

###############################################################################
# PRACTICAL 4: Hierarchical Cluster Analysis of USArrests
# Problem Statement: Using the built-in USArrests dataset in R, perform
# hierarchical cluster analysis of the 50 U.S. states based on crime-related
# variables.
###############################################################################
data(USArrests)
str(USArrests)
dim(USArrests)
head(USArrests)
tail(USArrests)
summary(USArrests)
colSums(is.na(USArrests))
sum(is.na(USArrests))
df_scaled <- scale(USArrests)
round(head(df_scaled), 3)
round(colMeans(df_scaled), 3)
apply(df_scaled, 2, sd)
d <- dist(df_scaled, method = "euclidean")
round(as.matrix(d)[1:5, 1:5], 3)
hc_complete <- hclust(d, method = "complete")
hc_average <- hclust(d, method = "average")
hc_single <- hclust(d, method = "single")
plot(hc_complete, cex = 0.6, hang = -1, main = "Cluster Dendrogram - Complete Linkage",
     xlab = "", sub = "")
plot(hc_average, cex = 0.6, hang = -1, main = "Cluster Dendrogram - Average Linkage",
     xlab = "", sub = "")
plot(hc_single, cex = 0.6, hang = -1, main = "Cluster Dendrogram - Single Linkage",
     xlab = "", sub = "")
cor(d, cophenetic(hc_complete))
cor(d, cophenetic(hc_average))
cor(d, cophenetic(hc_single))
table(cutree(hc_complete, k = 3))
table(cutree(hc_average,  k = 3))
table(cutree(hc_single,   k = 3))
clusters <- cutree(hc_complete, k = 3)
table(clusters)
plot(hc_complete, cex = 0.6, hang = -1, main = "Complete Linkage Dendrogram with 3 Clusters",
     xlab = "", sub = "")
rect.hclust(hc_complete, k = 3, border = c("red", "darkgreen", "blue"))
for (k in 1:3) {
  cat("Cluster", k, ":\n")
  print(names(clusters[clusters == k]))
  cat("\n")
}
USArrests$Cluster <- clusters
cluster_means <- aggregate(cbind(Murder, Assault, UrbanPop, Rape) ~ Cluster,
                           data = USArrests, FUN = mean)
round(cluster_means, 2)
par(mfrow = c(1, 3))
boxplot(Murder ~ Cluster, data = USArrests, col = c("red", "darkgreen", "blue"),
        main = "Murder")
boxplot(Assault ~ Cluster, data = USArrests, col = c("red", "darkgreen", "blue"),
        main = "Assault")
boxplot(Rape ~ Cluster, data = USArrests, col = c("red", "darkgreen", "blue"),
        main = "Rape")
par(mfrow = c(1, 1))
table(USArrests$Cluster)
round(colMeans(USArrests[, c("Murder", "Assault", "UrbanPop", "Rape")]), 2)
round(aggregate(cbind(Murder, Assault, UrbanPop, Rape) ~ Cluster,
                data = USArrests, FUN = sd), 2)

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
