# Simulation-based ("true") power for a parallel cluster randomized trial with a binary outcome.
# Data are generated from a logistic GLMM with a normal random cluster effect and analysed with lme4::glmer;
# power is the proportion of replicates with p < 0.05 for the intervention effect.
# Run from the repository root: Rscript simulation/simulation.R
library(lme4)
source("R/Main_waldPower.R")   # PowerCal() gives alpha, beta and tau^2 for the chosen P0, P1 and ICC

# cluster: number of clusters per arm (I); ppl: people per cluster (K)
bin_glmm_fun = function(cluster , ppl ,alpha , beta , tauS ) {
  
  ## generate  b
  b <- rnorm((2*cluster), mean=0, sd=sqrt(tauS))
  ## generate pX
  pX <- numeric()
  for (i in 1:(2*cluster)){ 
    if(i <= cluster){pX[i] <- exp(alpha+beta+b[i])/(1+exp(alpha+beta+b[i]))}
    else{
      pX[i] <- exp(alpha+b[i])/(1+exp(alpha+b[i]))
    }
  }
  # generate Y
  Y <- NULL
  clus <- NULL
  for(i in 1:(2*cluster)){
    Y_clus<- rbinom(n=ppl, size=1, prob=pX[i])
	Y <- c(Y, Y_clus)
	clus <- c(clus, rep(i,ppl))
  }
  stimulate_data =data.frame("cluster"=clus,
                             "Y"=Y,
                             "X"=c(rep(1,(cluster*ppl)),rep(0,(cluster*ppl))))
  
  m <- glmer(Y ~ X + (1 | cluster), data = stimulate_data , family=binomial(link = "logit")
             , control = glmerControl(optimizer = "bobyqa"),
             nAGQ = 10)
  #m <- bglmer(Y ~ X + (1|cluster), data=stimulate_data, family=binomial,fixef.prior = normal(cov = diag(9,2)))
  pvalue <- summary(m)$coefficients[,4][2]
}


# Example: Adolescent Tobacco-Use Prevention Trial design (P0 = 0.10, P1 = 0.06, ICC = 0.07, K = 100, I = 62).
# The thesis used 100,000 replicates; use fewer for a quick check.
pars <- PowerCal(P0 = 0.10, P1 = 0.06, rho = 0.07, K = 100, I = 62)
print(pars)

n_rep <- 1000
set.seed(2023)
sims <- replicate(n_rep, bin_glmm_fun(cluster = 62, ppl = 100,
                                      alpha = pars$alpha, beta = pars$beta, tauS = pars$tau.Square))
cat("Simulated power:", mean(sims < 0.05), "\n")
