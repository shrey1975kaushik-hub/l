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
