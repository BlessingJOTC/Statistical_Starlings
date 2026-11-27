n=22
p=0.31
obs=10
X<- 1-pbinom(obs-1,n,p)
#So the statistics department having 10 out of its 22 members owning a cat is 
#statistically significant at the 11.0% level using the UK cat ownership estimate
# of 31% on https://www.ukpetfood.org/industry-hub/data-statistics-/uk-pet-population-.html

significance<-1-pbinom(obs-1,n,p)
#This is significant at the 4.85% level.
#Simulating gives
trials <- c(1e2, 3e2, 1e3, 3e3, 1e4, 3e4, 1e5, 3e5, 1e6, 3e6, 1e7, 3e7, 1e8)
simulatedcats <- vector("list", length(trials))   # one slot per run (each holds a vector)
pValue  <- numeric(length(trials))
#creates an empty vector of the length required to store rediduals
residuals  <- numeric(length(trials))
#Run through different numbers of simulation
for (i in 1:length(trials)){
#rbinom generates random numbers of successes from pupulation distribution
simulatedcats[[i]]<-rbinom(trials[[i]],22,p)
#create vector with all cats as or more extreme than 10 cats
extremecats<-simulatedcats[[i]][simulatedcats[[i]]>=obs]
#finds the proportion of cats that are >=10
pValue[[i]]<-length(extremecats)/trials[[i]]
#stores the absolute difference between each simulated p value and actual significance 
residuals[[i]]<-abs(pValue[[i]]-significance)
}
pValue
residuals
