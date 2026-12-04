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

#These histograms show how our observed data can be compared with the standard normal curve.
par(mfrow = c(1,2))
xgrid <- seq(-4,4,length=200)
hist(x_mean,freq=FALSE,breaks=100,main="Mean Pay Gap %",xlab="DiffMeanHourlyPercent",ylim=c(0,0.5))
lines(xgrid,dnorm(xgrid,mean=0,sd =1),col="blue",lwd=2)

hist(x_median,freq=FALSE,breaks=100,main="Median Pay Gap %",xlab="DiffMedianHourlyPercent",ylim=c(0,0.5))
lines(xgrid,dnorm(xgrid,mean=0,sd =1),col="blue",lwd=2)


#This is a MC simulation under our null hypothesis that the data can be modelled using a standard normal.

N <- 10000
Ss <- rep(NA,N)
for (i in 1:N) {
  x <- rnorm(n,mean = 0,sd = 1)
  Ss[i] <- mean(x)
}
# these are the corresponding MC p values for a two-tailed test
pval_mean <- mean(abs(Ss) >=abs(S_mean))
pval_median <- mean(abs(Ss) >=abs(S_median))
pval_mean
pval_median
#these graphs show how our MC simulated standard normal data compares to the observed statistics
par(mfrow = c(1,2))
hist(Ss,freq = FALSE,xlim=range(c(Ss,S_mean)),main = "MC Null vs. S_mean",xlab="simulated mean")
abline(v = S_mean,col="red",lwd=2)
hist(Ss,freq = FALSE,xlim=range(c(Ss,S_median)),main = "MC Null vs. S_median",xlab="simulated mean")
abline(v = S_median,col="red",lwd=2)
par(mfrow = c(1,1))

