# Saves the gender pay gap data set to GenderPayGapData
# Change "UK Gender Pay Gap Data - 2025 to 2026.csv" to whatever you've got it called on your device - make sure it's accessible by the program
GenderPayGapData <- read.csv("UK Gender Pay Gap Data - 2025 to 2026.csv")

# Changes the type of the column EmployerSize from "character" to "factor"
GenderPayGapData$EmployerSize <- factor(GenderPayGapData$EmployerSize,
                                        levels = c("Less than 250", "250 to 499", "500 to 999", "1000 to 4999", "5000 to 19,999", "20,000 or more"),
                                        labels = c("Less than 250", "250 to 499", "500 to 999", "1000 to 4999", "5000 to 19,999", "20,000 or more"))

# "character" (before running the code above)
# "factor" (after running the code above)
class(GenderPayGapData$EmployerSize)
# Length - 11203, N.unique - 6, N.blank - 0, Min.nchar - 10, Max.nchar - 14
# Less than 250 - 445, 250 to 499 - 4827, 500 to 999 - 2872, 1000 to 4999 - 2446, 5000 to 19,999 - 546, 20,000 or more - 67
summary(GenderPayGapData$EmployerSize)

# ES stands for EmployerSize, to keep variable names short
# Stores all of the data for each company with 250 - 499 employess
ES250to499 <- GenderPayGapData[GenderPayGapData$EmployerSize == "250 to 499", ]

# Run this if you just want to have the hourly and median percent data stored instead
#ES250to499 <- GenderPayGapData[GenderPayGapData$EmployerSize == "250 to 499", c("DiffMeanHourlyPercent", "DiffMedianHourlyPercent") ]

#####

# First, I'll check the observed summary statistics
x_mean <- ES250to499$DiffMeanHourlyPercent
x_median <- ES250to499$DiffMedianHourlyPercent
n <- length(x_mean)
summary(x_mean)
summary(x_median)

S_mean <- mean(x_mean)
S_median <- mean(x_median)
sd_mean <- sd(x_mean)
sd_median <-sd(x_median)

#These histograms show how our observed data can be compared with the normal curve.
par(mfrow = c(1,2))
xgrid_mean <- seq(min(x_mean),max(x_mean),length=200)
hist(x_mean,freq=FALSE,breaks=100,main="Mean Pay Gap %",xlab="DiffMeanHourlyPercent")
lines(xgrid_mean,dnorm(xgrid_mean,mean=0,sd =sd_mean),col="blue",lwd=2)

xgrid_median <- seq(min(x_median),max(x_median),length=200)
hist(x_median,freq=FALSE,breaks=100,main="Median Pay Gap %",xlab="DiffMedianHourlyPercent")
lines(xgrid_median,dnorm(xgrid_median,mean=0,sd =sd_median),col="blue",lwd=2)


#This is a MC simulation under our null hypothesis that the data can be modelled using a normal.

N <- 10000
Ss_mean <- rep(NA,N)
Ss_median <- rep(NA,N)
for (i in 1:N) {
  x1 <- rnorm(n,mean = 0,sd = sd_mean)
  Ss_mean[i] <- mean(x1)
  x2 <- rnorm(n,mean=0,sd=sd_median)
  Ss_median[i] <- mean(x2)
}
# these are the corresponding MC p values for a two-tailed test
pval_mean <- mean(abs(Ss_mean) >=abs(S_mean))
pval_median <- mean(abs(Ss_median) >=abs(S_median))
pval_mean
pval_median
#these graphs show how our MC simulated normal data compares to the observed statistics
par(mfrow = c(1,2))
hist(Ss_mean,freq = FALSE,xlim=range(c(Ss_mean,S_mean)),main = "MC Null vs. S_mean",xlab="simulated mean")
abline(v = S_mean,col="red",lwd=2)
hist(Ss_median,freq = FALSE,xlim=range(c(Ss_median,S_median)),main = "MC Null vs. S_median",xlab="simulated mean")
abline(v = S_median,col="red",lwd=2)
par(mfrow = c(1,1))

