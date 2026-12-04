# Adult American women are about 64.5 inches tall with a standard deviation of 2.5 inches

# Heights (in inches) of 24 women [DATA]
y <- c(65, 65, 69, 67, 66, 66, 67, 64, 68, 68, 68, 69, 70, 65, 70, 
       67, 65, 62, 69, 68, 65, 68, 64, 64)
n <- length(y)

# Answer the question of "are the women in the sample similar to adult women in the USA at large? Do they have the same average height?"
# Using tools from question 1 along with some new ideas

# --- 2.1 Modelling ---

# We assume that the sample size used for US women was very large, so we can take mu = 64.5 (mean) and sigma = 2.5 (standard deviation = sd)

mu <- 64.5
sigma2 <- 2.5^2

# Means and averages aren't the same thing
# Mean refers to a population quantity
# Average is an estimate obtained from a (possibly small) n-sized sample from that population

# The mean and sd here are most probably not the actual mean and sd
# Comparing two samples is covered in chapter 5

# We assume that they are normally distributed [MODEL]
# Can be an issue since this assumes that we can't have duplicates

ygrid <- seq(50, 80, length=1000) # Height values (for plotting the normal curve)
# Plots the normal curve for the population (dnorm = density)
# type = what type of plot (eg l = lines, p = points), xlab = x label, ylab = y label
plot(ygrid, dnorm(ygrid, mu, sqrt(sigma2)), type = "l", 
     xlab = "y", ylab = "density N(64.5, 2.5^2)", lwd = 2)
# Plots the sample heights (the y values are so we can see the repeated values)
# Not sure what the point of rep is in this context
points(y, rep(abs(rnorm(n, 0, 0.005))))
# Adds lines 2 standard deviations away from the mean (95% of values fall between these two lines)
abline(v = mu + c(-2, 2)*sqrt(sigma2), col=2, lty=2, lwd=2)
# Adds legends for the points and lines
# pch = plotting character (ie symbol to use)
legend("topright", "observed", pch = 21, bty = "n")
legend("topleft", "95%", col = 2, lty = 2, lwd = 2, bty = "n")

# Could it be that those n = 24 heights were drawn from the same distribution as women in the USA (as characterized by the density drawn on the plot)?
# Visually, it doesn’t seem implausible
# How can we make a call in a more principled, and precise manner?

# We will assume that the standard deviation/variance is known, and fixed to sigma2 = 2.5^2 for all heights of women regardless of population
# This is not correct, and is addressed in chapter 3

# -----

# --- 2.2 Testing apparatus ---

# We have the data and model, now we need a hypothesis and test statistic
# Once we have these we can follow the algorithm for Monte Carlo

# We choose
# H_0 : mu = 64.5
# H_1 : mu =! 64.5 (two-tailed test)

# Choosing a test statistic can be difficult
# We choose the sampling mean s = ybar = (1/n)sum(y_i)

s <- mean(y)
s

# Why is the sample mean a good choice of test statistics?
# # The sample mean is an unbiased estimator for the mean (parameter of interest)
# # The uncertainty of the sample mean decreases as n increases
# # With enough data, S_n reveals mu precisely

# It's a good choice for a normal distribution in particular because it has a low MSE (mean-squared error)

# -----

# --- 2.3 Sampling distribution ---

N <- 10000 # Number of MC "trials"
Ss <- rep(NA, N) # Storage for sampled test stats
for(i in 1:N) { # Each MC trial
  Ys <- rnorm(n, mu, sqrt(sigma2)) # Generate n (= 24) Gaussian samples (Remember to take the sqrt of the variance)
  Ss[i] <- mean(Ys) # Calculates the test statistic (sample mean) of that sample
}

# Empirical distribution

hist(Ss, main = "", xlim = range(s, 2*mu - s, Ss))
# Plots lines at x = s and x = mu - (s - mu)
abline(v = c(s, 2*mu - s), lty = 1:2, col = 2, lwd = 2)
legend(65, 1650, c("s", "reflect"), col = 2, lty = 1:2, lwd = 2, bty = "n")

# A mean based reflection is fine, since the normal distribution is symmetric
# You could use the mean of our sample means, but mu is more accurate for finite Monte Carlo trials

pval <- mean(Ss < 2*mu - s) + mean(Ss > s)
pval

# None of our Monte Carlo simulations produced a sample mean more extreme than our sample's sample mean
# With a larger N, it might have, so this needs to be acknowledged

# Either way, there's a pretty clear reject of H_0

# Based on this, we conclude that the women from our sample are not like the population at large, at least not based on their height

# You can increase N to get a more accurate Monte Carlo p-value

# Repeats the code for the 1000 Monte Carlo "trials", but with N = 1,000,000
N2 <- N*100
# Includes our original Monte Carlo "trials" (for N = 10,000)
Ss <- c(Ss, rep(NA, N2-N))
for(i in (N+1):N2) {
  Ys <- rnorm(n, mu, sqrt(sigma2))
  Ss[i] <- mean(Ys)
}
p100 <- mean(Ss < 2*mu - s) + mean(Ss > s) # Equal to 2*mean(Ss > s) since the Normal distribution (and thus our sampling distribution) are symmetric
p100

# There's a method in the book to calculate this if you don't know if the sampling distribution is symmetric

# -----

# --- 2.5 Return on investment

# This is a nice short example of real-world data

# -----

