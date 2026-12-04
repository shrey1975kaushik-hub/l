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
