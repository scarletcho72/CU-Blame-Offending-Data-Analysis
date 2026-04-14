##CU Blame Offending - Clean

#load packages
library(Matrix)
library(lme4)
library(ggplot2)
library(jtools)
library(carData)
library(car)
library(MASS)
library(lattice)
library(dplyr)
library(emmeans)
library(table1)
library(interactions)
library(foreign)
library (lm.beta)
library (aod)
library(psych)
library(lavaan)
library(readxl)
library(semPlot)
library(tidyverse)
library(knitr)
library(MBESS)

(setwd("~/Desktop/Data"))
blame<- read.csv(file ="blame7.csv", head=TRUE, sep = ",")

head(blame)
View(blame)

blame[blame == -999] <- NA

#descriptives

summary(blame$s7ICUTOT)
summary(blame$s7blame)
summary(blame$s8blame)
summary(blame_recentoffense$s8blame)
summary(blame$s9SROprop)
mean(blame$s9SROprop, na.rm = TRUE)
sd(blame$s9SROprop, na.rm = TRUE)
sd(blame$s8blame, na.rm = TRUE)
sd(blame$s7ICUTOT, na.rm = TRUE)

summary(blame$s7blame_6items)
summary(blame$s8blame_6items)
sd(blame$s7blame_6items, na.rm = TRUE)
sd(blame$s8blame_6items, na.rm = TRUE)

#correlations
corr <- cor.test(blame_recentoffense$s7ICUTOT, blame_recentoffense$s9SROprop, method = "pearson")
corr
corr.cu.blame <- cor.test(blame_recentoffense$s7ICUTOT, blame_recentoffense$s8blame_6items, method = "pearson")
corr.cu.blame
corr.off <- cor.test(blame_recentoffense$s8blame_6items, blame_recentoffense$s9SROprop, method = "pearson")
corr.off

corr.blames <- cor.test(blame$s8blame_6items, blame$s7ICUTOT, method = "pearson")
corr.blames

#main model using all 10 BA itema
modl <-
  "s8blame ~ a * s7ICUTOT + c1*s0age  + c2*s0race + c3*s0momed + c4*s7blame + c6*timesinceoffense
s9SRO ~ b * s8blame + c1*s0age  + c2*s0race + c3*s0momed + c5*s0sroprv + c6*timesinceoffense
s9SRO ~ c * s7ICUTOT 
ab := a * b
total := c + ab"
set.seed(1234)
results <- sem(modl, data = blame)
summary(results, standardized = TRUE, ci = TRUE)
fitmeasures(results, fit.measures = c("rmsea", "cfi", "rmr", "srmr"))


# main model excluding 4 items of BA which overlapped with cu items 
newmodl <-
  "s8blame_6items ~ a * s7ICUTOT + c1*s0age  + c2*s0race + c3*s0momed + c4*s7blame_6items + c6*timesinceoffense
s9SRO ~ b * s8blame_6items + c1*s0age  + c2*s0race + c3*s0momed + c5*s7sr12mv + c6*timesinceoffense
s9SRO ~ c * s7ICUTOT 
ab := a * b
total := c + ab"
set.seed(1234)
results <- sem(newmodl, data = blame, missing = "fiml")
summary(results, standardized = TRUE, ci = TRUE)
fitmeasures(results, fit.measures = c("rmsea", "cfi", "rmr", "srmr"))

standardizedSolution(results, ci = TRUE)