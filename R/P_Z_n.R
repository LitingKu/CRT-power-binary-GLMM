#library(Brobdingnag)
library(gaussquad)
n.quad = 20 
rule <- hermite.h.quadrature.rules(n.quad)[[n.quad]]

#P_Z(-3.185686, 0.6559825 , 0.5513576,300)
#P_Z(-3.185686, 0 , 0.5513576,300)

P_Z <- function(alpha, beta, tau, K){
  vector_P1 <- NULL
  ##  for Z < K/2, 
  test1 <- function(h, alpha, beta, tau, K, Z){
    #px11 <- function(h, alpha, beta, tau, K){exp((alpha + beta + sqrt(2*tau)*h))/(1+exp((alpha + beta + sqrt(2*tau)*h)))}
    px10 <- function(h, alpha, beta, tau, K){1/(1+exp((alpha + beta + sqrt(2*tau)*h)))}
    px1px0 <- function(h, alpha, beta, tau, K){exp((alpha + beta + sqrt(2*tau)*h))/ ((1+exp((alpha + beta + sqrt(2*tau)*h)))^2)}
    Prob <- px10(h, alpha, beta, tau, K)^(K-2*Z)
    if(Z==0){
      Prob <- Prob
    }else{
      for (tt in (0:(Z-1))){
        Prob <- Prob*px1px0(h, alpha, beta, tau, K) * ((K-tt)/(Z-(tt)))
        #print(paste(tt,Prob))
      }
    }
    
    return(Prob)
  }
  
  ##  for Z > K/2, 
  test2 <- function(h, alpha, beta, tau, K, Z){
    px11 <- function(h, alpha, beta, tau, K){exp((alpha + beta + sqrt(2*tau)*h))/(1+exp((alpha + beta + sqrt(2*tau)*h)))}
    #px10 <- function(h, alpha, beta, tau, K){1/(1+exp((alpha + beta + sqrt(2*tau)*h)))}
    px1px0 <- function(h, alpha, beta, tau, K){exp((alpha + beta + sqrt(2*tau)*h))/ ((1+exp((alpha + beta + sqrt(2*tau)*h)))^2)}
    Prob <- px11(h, alpha, beta, tau, K)^(2*Z-K)
    if(Z==K){
      Prob <- Prob
    }else{
      for (tt in (0:(K-Z-1))){
        Prob <- Prob*px1px0(h, alpha, beta, tau, K) * ((K-tt)/((K-Z)-tt))
      }
    }
    return(Prob)
  }
  vector_P1 <- sapply(c(seq(0,K)) ,
                      function(zz){if(zz < (K/2))
                      {s <- sum(sapply(c(seq(1,20)),function(ii){p <- (1/sqrt(pi))*test1(rule$x[ii], alpha, beta, tau, K, zz)*rule$w[ii]}))}else{
                        s <- sum(sapply(c(seq(1,20)),function(ii){p <- (1/sqrt(pi))*test2(rule$x[ii], alpha, beta, tau, K, zz)*rule$w[ii]}))
                      }
                      }
  )
  

  return(vector_P1)
}




















