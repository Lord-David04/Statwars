setwd("C:/Users/csiko/Egyetem/5. félév/Többvált")

library(cluster)
library(flexclust)
library(dtw)
library(lpSolve)
library(clusterSim)
library(aricode)
library(DescTools)
set.seed(2024)

Balaton <- read.csv2("Balaton.csv")