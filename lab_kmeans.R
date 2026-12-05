###################################################
# Lab: K-means Clustering on iris data
# (based on the doctor's file k-means.R)
###################################################

# --- Install packages (run ONE time only, then keep these lines commented) ---
# install.packages("dplyr")      # data manipulation
# install.packages("ggplot2")    # plotting
# install.packages("ggfortify")  # autoplot() for cluster plots

# --- Load libraries ---
library(dplyr)
library(ggplot2)
library(ggfortify)

# --- Look at the data ---
View(iris)
head(iris)

# Unsupervised learning: remove the label column (Species)
# and keep only the 4 numeric columns
mydata <- select(iris, c(1, 2, 3, 4))
View(mydata)

# --- WSS (elbow) plot function ---
wssplot <- function(data, nc = 15, seed = 1234) {
  wss <- (nrow(data) - 1) * sum(apply(data, 2, var))
  for (i in 2:nc) {
    set.seed(seed)
    wss[i] <- sum(kmeans(data, centers = i)$withinss)
  }
  plot(1:nc, wss, type = "b",
       xlab = "Number of Clusters",
       ylab = "Within groups sum of squares")
}

# Look for the "kink" (elbow) in the curve to choose k
wssplot(mydata)

# --- Run k-means ---
set.seed(1234)              # so the result is the same every run
km <- kmeans(mydata, 2)     # the doctor used 2 clusters
km

# --- Evaluate the clusters ---
autoplot(km, mydata, frame = TRUE)

# Cluster centers
km$centers

# Cluster sizes
km$size

# (Optional) Compare clusters with the real species
table(km$cluster, iris$Species)
