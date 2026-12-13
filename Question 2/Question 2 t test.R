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
n <- length(x_mean)
summary(x_mean)


S_mean <- mean(x_mean)
sd_mean <- sd(x_mean)

#We use the student t distribution to get more acurate results as sigma is unknown
#SInce mu =0 under our null hypothesis, the t statistics are:
t_mean <- (S_mean -0)/(sd_mean /sqrt(n))
t_mean



#This is a MC simulation under our null hypothesis and the test statistic can be modelled using a student t distribution.

N <- 10000
Ts_mean <- rep(NA,N)
for (i in 1:N) {
  x1 <- rnorm(n,mean = 0,sd = 1)
  Ts_mean[i] <- (mean(x1)-0)/(sd(x1)/sqrt(n))
}
# these are the corresponding MC p values for a two-tailed test
pval_mean <- mean(abs(Ts_mean) >=abs(t_mean))
pval_mean
t.test(x_mean,mu=0)
#these graphs show how our MC simulated normal data compares to the observed statistics
xgrid_mean <- seq((-100),(100),length=200)
hist(x_mean,freq=FALSE,breaks=200,xlim=c(-100,100),main="Mean Hourly Pay Gap % (250-499 Employees)",xlab="DiffMeanHourlyPercent")
lines(xgrid_mean,dnorm(xgrid_mean,mean=0,sd=sd_mean),col="#4B0092",lwd=2)
abline(v=0,col="black",lty=2,lwd=2)
abline(v=S_mean,col="#E66100",lwd=2)
legend("topleft",legend=c("N(0,s^2) null model","H0 mean (0%)","Observed mean (S_mean)"),col=c("#4B0092","black","#E66100"),lty=c(1,2,1),lwd=2,bty="n",y.intersp = 1.5)
