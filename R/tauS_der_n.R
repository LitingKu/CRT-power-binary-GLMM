#library(Brobdingnag)
library(gaussquad)
n.quad = 20 
rule <- hermite.h.quadrature.rules(n.quad)[[n.quad]]

#tauS_der(-5.36, 1.75 , 1.59,200)

tauS_der <- function(alpha, beta, tau, K){
  tauS_Der <- NULL
  ##  for Z < K/2, 
  test1 <- function(h, alpha, beta, tau, K, Z){
    #px11 <- function(h, alpha, beta, tau, K){exp((alpha + beta + sqrt(2*tau)*h))/(1+exp((alpha + beta + sqrt(2*tau)*h)))}
    px10 <- function(h, alpha, beta, tau, K){1/(1+exp((alpha + beta + sqrt(2*tau)*h)))}
    px1px0 <- function(h, alpha, beta, tau, K){exp((alpha + beta + sqrt(2*tau)*h))/ ((1+exp((alpha + beta + sqrt(2*tau)*h)))^2)}
    func <- function(h, alpha, beta, tau, K, Z){(h/sqrt(2*tau))*(Z - ( K*exp((alpha + beta + sqrt(2*tau)*h)) / (1+exp((alpha + beta + sqrt(2*tau)*h)))) )}
    Prob <- func(h, alpha, beta, tau, K, Z)*(px10(h, alpha, beta, tau, K)^(K-2*Z))
    if(Z==0){
      Prob <- Prob
    }else{
      for (tt in (0:(Z-1))){
        Prob <- Prob*px1px0(h, alpha, beta, tau, K) 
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
    func <- function(h, alpha, beta, tau, K, Z){ (h/sqrt(2*tau))*(Z - ( K*exp((alpha + beta + sqrt(2*tau)*h)) / (1+exp((alpha + beta + sqrt(2*tau)*h))) ) )}
    Prob <- func(h, alpha, beta, tau, K, Z)*(px11(h, alpha, beta, tau, K)^(2*Z-K))
    if(Z==K){
      Prob <- Prob
    }else{
      for (tt in (0:(K-Z-1))){
        Prob <- Prob*px1px0(h, alpha, beta, tau, K)
      }
    }
    
    return(Prob)
  }
  tauS_Der <- sapply(c(seq(0,K)) ,
                      function(zz){if(zz < (K/2))
                      {s <- sum(sapply(c(seq(1,20)),function(ii){p <- (1/sqrt(pi))*test1(rule$x[ii], alpha, beta, tau, K, zz)*rule$w[ii]}))}else{
                        s <- sum(sapply(c(seq(1,20)),function(ii){p <- (1/sqrt(pi))*test2(rule$x[ii], alpha, beta, tau, K, zz)*rule$w[ii]}))
                      }
                      }
  )
  
  
  return(tauS_Der)
}








  