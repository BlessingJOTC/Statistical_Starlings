simulations <- rbinom(10000000,22,0.31)
pvalue <- mean(simulations >=10)
pvalue
