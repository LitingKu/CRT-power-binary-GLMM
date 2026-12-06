
library(gaussquad)
library(pwr)
n.quad = 20
rule <- hermite.h.quadrature.rules(n.quad)[[n.quad]]

source(file="R/Variance_Cal_new.R")
source(file="R/Newton.R")
source(file="R/NormApprox_power.R")
## Input parameter
# P1: proportion of group treatment
# P0: proprotion of group control
# rho: ICC
# K: number of people in each cluster
# I: number of cluster in each arm

PowerCal <- function(P0, P1, rho, K, I){
  # K: number of people in each cluster
  # I: number of cluster
 # if (P0==0){P0 <- 0.0001}
  #if (P1==0){P1 <- 0.0001}
  ## get alpha, beta, tauSquare
  out <- NewtonMethod(P0,P1,rho)
  alpha <- out[[1]]
  beta <- out[[2]]
  tauS <- out[[3]]
  
  ## get variance of beta
  var <- VarCalculation(alpha, beta, tauS, K, I)
  
  ## Wald Test
  s <- abs(beta)/sqrt(var)
  r <- s - qnorm(p=0.975,mean=0,sd=1)
  r1 <- -s - qnorm(p=0.975,mean=0,sd=1)
  power <-  pnorm(r,mean=0,sd=1) + pnorm(r1,mean=0,sd=1) 

  n <- K*I
  var1 <- (1/n)*(P1*(1-P1)+P0*(1-P0))*(1+(K-1)*rho)
  
  ## Normal approximation Power
  norm_power <- normalapprox(P0, P1, rho, beta, K, I, h0=0, 0.05)
  df <- data.frame('alpha'=alpha,'beta'=beta,'tau Square'=tauS,'variance' = var,'var_nor'=var1,'power.ML'=power,'power.Normal'=norm_power)
  return(df)
}


