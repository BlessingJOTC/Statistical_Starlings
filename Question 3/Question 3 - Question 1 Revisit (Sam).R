#Direct copy of Blessing's code:
simulations <- rbinom(10000000,22,0.31)
pvalue <- mean(simulations >=10)
pvalue

#Code adapted for lower bound of CI:
simulations <- rbinom(10000000,22,0.3069)
pvalue <- mean(simulations >=10)
pvalue

#Using fewer simulations:
simulations <- rbinom(10000,22,0.3069)
pvalue <- mean(simulations >=10)
pvalue