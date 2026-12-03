#I saved the dataset as "paydata.csv", so either do the same or change all instances of it 
paydata<-read.csv("paydata.csv")
summary("paydata")
#extracting mean and median differences in pay from dataset
paydiffmed<-paydata$DiffMedianHourlyPercent
paydiffmean<-paydata$DiffMeanHourlyPercent
companysize<-paydata$EmployerSize
#extracting mean and median pay data for small companies (<=250 employees)
smallmed<-paydata$DiffMedianHourlyPercent[paydata$EmployerSize == "Less than 250"]
smallmean<-paydata$DiffMeanHourlyPercent[paydata$EmployerSize == "Less than 250"]
#extracting mean and median pay data for large companies (20000+ employees)
largemed<-paydata$DiffMedianHourlyPercent[paydata$EmployerSize == "20,000 or more"]
largemean<-paydata$DiffMeanHourlyPercent[paydata$EmployerSize == "20,000 or more"]


#cleaning data to get rid of companies without pay data
x<-smallmean[!is.na(smallmean)]
y<-largemean[!is.na(largemean)]
#finding number of small and large companies 
nX<-length(x)
nY<-length(y)
#This is the z* value from the standard normal corresponding to our difference
obs<-(mean(x)-mean(y))/sqrt(var(x)/length(x)+var(y)/length(y))
obs
#find the overall significance level
significance<-2*(1-pnorm(abs(obs)))
significance
#arbitrary number of simulations to run
trials<-c(1e2, 3e2, 1e3, 3e3, 1e4, 3e4, 1e5, 3e5, 1e6, 3e6, 1e7)
#creating empty vectors
residuals<-numeric(length(trials))
pValue<-numeric(length(trials))
#creates a vector of lists, since we need to store many obersvations in each element
simulateddiff<-vector("list",length(trials))

#This is the monte carlo simulation
for (i in 1:length(trials)){
  #this is simulating z values from standard normal for how many trials are specified in each i of trials vector
  simulateddiff[[i]]<-rnorm(trials[[i]])
  #create vector with all simulations as or more extreme than our xbar-ybar
  extremediff<-simulateddiff[[i]][abs(simulateddiff[[i]])>=abs(obs)]
  #finds the proportion of all simulations as or more extreme than our xbar-ybar
  pValue[[i]]<-length(extremediff)/trials[[i]]
  #stores the absolute difference between each simulated p value and actual significance 
  residuals[[i]]<-abs(pValue[[i]]-significance)}



#exact same as above but using median data rather than mean
xmed<-smallmed[!is.na(smallmed)]
ymed<-largemed[!is.na(largemed)]
nXmed<-length(xmed)
nYmed<-length(ymed)
obsmed<-(mean(xmed)-mean(ymed))/sqrt(var(xmed)/length(xmed)+var(ymed)/length(ymed))
obsmed
significancemed<-2*(1-pnorm(abs(obsmed)))
significancemed
trials<-c(1e2, 3e2, 1e3, 3e3, 1e4, 3e4, 1e5, 3e5, 1e6, 3e6, 1e7)
residualsmed<-numeric(length(trials))
pValuemed<-numeric(length(trials))
simulateddiffmed<-vector("list",length(trials))
for (i in 1:length(trials)){
  simulateddiffmed[[i]]<-rnorm(trials[[i]])
  extremediffmed<-simulateddiffmed[[i]][abs(simulateddiffmed[[i]])>=abs(obsmed)]
  pValuemed[[i]]<-length(extremediffmed)/trials[[i]]
  residualsmed[[i]]<-abs(pValuemed[[i]]-significancemed)}

#Plot histograms/boxplots to visualise data
rng<-c(-100, 100)
par(mfrow = c(2, 2))
boxplot(smallmean, main = "Small companies: mean gap",   ylab = "Pay gap (%)", ylim = rng,cex.lab = 1.6, cex.axis = 1.5, cex.main = 1.7)
boxplot(smallmed,  main = "Small companies: median gap", ylab = "Pay gap (%)", ylim = rng, cex.lab = 1.6, cex.axis = 1.5, cex.main = 1.7)
boxplot(largemean, main = "Large companies: mean gap",   ylab = "Pay gap (%)", ylim = rng,cex.lab = 1.6, cex.axis = 1.5, cex.main = 1.7)
boxplot(largemed,  main = "Large companies: median gap", ylab = "Pay gap (%)", ylim = rng,cex.lab = 1.6, cex.axis = 1.5, cex.main = 1.7)
summary(smallmed)
summary(smallmean)
summary(largemed)
summary(largemean)
IQR(smallmed)
IQR(smallmean)
IQR(largemed)
IQR(largemean)
par(mfrow = c(2, 2))
hist(smallmed,breaks=40)
hist(smallmean,breaks=40)
hist(largemed,breaks=30)
hist(largemean, breaks=30)
boxplotsdata <- cbind(smallmed, smallmean, largemed, largemean)
par(mfrow = c(1, 1))
boxplot(boxplotsdata,
        names = c(" \nMedian for\nsmall companies",
                  " \nMean for\nsmall companies",
                  " \nMedian for\nlarge companies",
                  " \nMean for\nlarge companies"),
        ylab = "Pay difference between men and women (%)",
        cex.lab = 0.8, cex.axis = 0.9)
par(mfrow = c(2, 2))

hist(smallmed,  breaks = 50, xlim = c(-100, 100),
     main = "Median for small companies",
     xlab = "Pay difference between men and women (%)",
     cex.lab = 1.6, cex.axis = 1.5, cex.main = 1.7)

hist(smallmean, breaks = 50, xlim = c(-100, 100),
     main = "Mean for small companies",
     xlab = "Pay difference between men and women (%)",
     cex.lab = 1.6, cex.axis = 1.5, cex.main = 1.7)

hist(largemed,  breaks = 15, xlim = c(-100, 100),
     main = "Median for large companies",
     xlab = "Pay difference between men and women (%)",
     cex.lab = 1.6, cex.axis = 1.5, cex.main = 1.7)

hist(largemean, breaks = 15, xlim = c(-100, 100),
     main = "Mean for large companies",
     xlab = "Pay difference between men and women (%)",
     cex.lab = 1.6, cex.axis = 1.5, cex.main = 1.7)
