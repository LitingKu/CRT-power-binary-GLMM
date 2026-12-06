#library(Brobdingnag)
library(gaussquad)
n.quad = 20 
rule <- hermite.h.quadrature.rules(n.quad)[[n.quad]]

#P_Z_large(-3.185686, 0.6559825 , 0.5513576,300)
#P_Z(-3.185686, 0 , 0.5513576,300)

P_Z_large <- function(alpha, beta, tau, K){
  vector_P1 <- NULL
  test <- function(h, alpha, beta, tau, K, Z){
    px0 <- function(h, alpha, beta, tau){1/(1+exp((alpha + beta + sqrt(2*tau)*h)))}
    px1 <- function(h, alpha, beta, tau){exp((alpha + beta + sqrt(2*tau)*h))/(1+exp((alpha + beta + sqrt(2*tau)*h)))}
    sigma2 <- K*px1(h, alpha, beta, tau)*px0(h, alpha, beta, tau)
    mu <- K*px1(h, alpha, beta, tau)
    Prob <- (1/(pi*sqrt(2*sigma2)))*exp(-((Z-mu)^2)/(2*sigma2))
    return(Prob)
  }
  vector_P1 <- sapply(c(seq(0,K)) ,
                      function(zz){if(zz <= (K))
                      {s <- sum(sapply(c(seq(1,20)),function(ii){p <- (1/sqrt(pi))*test(rule$x[ii], alpha, beta, tau, K, zz)*rule$w[ii]}))}else{
                        s <- sum(sapply(c(seq(1,20)),function(ii){p <- (1/sqrt(pi))*test(rule$x[ii], alpha, beta, tau, K, zz)*rule$w[ii]}))
                      }
                      })
  
  return(vector_P1)
}


