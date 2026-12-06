###
##Normal Approxiamtion
library(pwr)
normalapprox <- function(P0, P1, rho, beta, K,I, h0=0, alpha=0.05){
  n <- K*I #(number  people in each cluster * number of cluster)
  D <- P1-P0 #(difference)
  sigma<- sqrt((1/n)*(P1*(1-P1)+P0*(1-P0))*(1+(K-1)*rho))   
  d<-(D-h0)/sigma
  power <- pwr.norm.test(d=d,sig.level=alpha,alternative="two.sided", n=1)$power
  return(power)
}


