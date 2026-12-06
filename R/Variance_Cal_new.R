library(gaussquad)
n.quad = 20 
rule <- hermite.h.quadrature.rules(n.quad)[[n.quad]]

source("R/P_Z_n.R")
source("R/P_Z_large.R")
source("R/denominator_n.R")
source("R/beta_der_n.R")
source("R/alpha_der_n.R")
source("R/tauS_der_n.R")
###############################################################

VarCalculation <- function(alpha, beta, tau, K, I){
  ##########################################################################
  ## P(Z_i)
  ##for X=1
  if(K < 500){
    vector_P1 <- P_Z(alpha, beta, tau, K)
    vector_P0 <- P_Z(alpha, 0, tau, K)
  }else{
    vector_P1 <- P_Z_large(alpha, beta, tau, K)
    vector_P0 <- P_Z_large(alpha, 0, tau, K)
  }
  
  
  ##########################################################################
  ## denominator of all derivatives
  ##for X=1
  vector_de1 <- denominator(alpha, beta, tau, K)
  ##for X=0
  vector_de0 <- denominator(alpha, 0, tau, K)
  
  ##########################################################################
  ## Numerator of (deravative of alpha) 
  ##for X=1
  vector_a1 <- alpha_der(alpha, beta, tau, K)
  ##for X=0
  vector_a0 <- alpha_der(alpha, 0, tau, K)
  
  ##########################################################################
  ## Numerator of (deravative of beta) 
  ##for X=1
  vector_b1 <- beta_der(alpha, beta, tau, K)
  ##for X=0
  ## zero?
  ##########################################################################
  ## Numerator of (deravative of tau squared) 
  ## for X=1
  vector_tS1 <- tauS_der(alpha, beta, tau, K)
  ## for X=0
  vector_tS0 <- tauS_der(alpha, 0, tau, K)
  
  ##########################################################################
  ## For Z=0,1,....,K
  
  
  ##########################################################################
  ## Calculate the expectation 
  # for X_i = 1
  E_aa1 <- sum(((vector_a1/vector_de1)^2)* vector_P1 ,na.rm = TRUE)
  E_bb1 <- sum(((vector_b1/vector_de1)^2)* vector_P1,na.rm = TRUE)
  E_tt1 <- sum(((vector_tS1/vector_de1)^2)* vector_P1,na.rm = TRUE)
  E_ab1 <- sum(((vector_a1/vector_de1)*(vector_b1/vector_de1))* vector_P1,na.rm = TRUE)
  E_at1 <- sum(((vector_a1/vector_de1)*(vector_tS1/vector_de1))* vector_P1,na.rm = TRUE)
  E_bt1 <- sum(((vector_b1/vector_de1)*(vector_tS1/vector_de1))* vector_P1,na.rm = TRUE)
  
  # for X_i = 0
  E_aa0 <- sum(((vector_a0/vector_de0)^2)* vector_P0,na.rm = TRUE)
  E_bb0 <- 0 #E_bb0 <- sum(((vector_b0/vector_de0)^2)* vector_P0)
  E_tt0 <- sum(((vector_tS0/vector_de0)^2)* vector_P0,na.rm = TRUE)
  E_ab0 <- 0 #E_ab0 <- sum(((vector_a0/vector_de0)*(vector_b0/vector_de0))* vector_P0)
  E_at0 <- sum(((vector_a0/vector_de0)*(vector_tS0/vector_de0))* vector_P0,na.rm = TRUE)
  E_bt0 <- 0 #E_bt0 <- sum(((vector_b0/vector_de0)*(vector_tS0/vector_de0))* vector_P0)
  
  # E = [E_X=0() + E_X=1()]/2
  E_aa <- (E_aa1+E_aa0)/2
  E_bb <- (E_bb1+E_bb0)/2
  E_tt <- (E_tt1+E_tt0)/2
  E_ab <- (E_ab1+E_ab0)/2
  E_at <- (E_at1+E_at0)/2
  E_bt <- (E_bt1+E_bt0)/2
  
  ##########################################################################
  ## Calculate the component in matrix
  h11 <- E_aa*2*I
  h12 <- E_ab*2*I
  h13 <- E_at*2*I
  h21 <- E_ab*2*I
  h22 <- E_bb*2*I
  h23 <- E_bt*2*I
  h31 <- E_at*2*I
  h32 <- E_bt*2*I
  h33 <- E_tt*2*I
  
  variance <- ( (h33*h11) - (h13^2) )/( (h11*h22*h33) + (2*h12*h23*h13) - (h13^2)*h22 - (h12^2)*h33 - (h23^2)*h11 )
  return(variance)
}




