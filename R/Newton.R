
library(gaussquad)

n.quad = 20
rule <- hermite.h.quadrature.rules(n.quad)[[n.quad]]


NewtonMethod <- function(P0, P1, rho){
  alpha <- 0
  beta <- 0
  tau <- 1e-08
  delta <- 1e-08
  x0 <- rbind(alpha, beta, tau)
  n <- 100000
  alpha_list <- NULL
  beta_list <- NULL
  tau_list <- NULL

  
  for (i in 1:n) {
    alpha <- x0[1]
    beta <- x0[2]
    tau <- x0[3]
    ########################################### Hat
    Px0_hat <- function(h){ (1/sqrt(pi))*exp(alpha + sqrt(2*tau)*h) /(1+exp(alpha + sqrt(2*tau)*h)) }
    Px1_hat <- function(h){(1/sqrt(pi))*exp(alpha + beta + sqrt(2*tau)*h) / (1+exp(alpha + beta + sqrt(2*tau)*h))}
    Rho_comp1 <- function(h){ (1/sqrt(pi))*((exp(alpha + sqrt(2*tau)*h) /(1+exp(alpha + sqrt(2*tau)*h)))^2) }
    Rho_comp2 <- function(h){ (1/sqrt(pi))*(exp(alpha + sqrt(2*tau)*h) / ((1+exp(alpha + sqrt(2*tau)*h))^2)) }
    rho_comp1 <- hermite.h.quadrature(Rho_comp1,rule)
    rho_comp2 <- hermite.h.quadrature(Rho_comp2,rule)
    ## P0_hat, P1_hat and rho_hat
    P0_hat <- hermite.h.quadrature(Px0_hat,rule)
    P1_hat <- hermite.h.quadrature(Px1_hat,rule)
    rho_hat <- (rho_comp1 - (P0_hat)^2) / (rho_comp1 - (P0_hat)^2 + rho_comp2)
    
    ########################################### New
    alpha_new <- alpha + delta
  
    Px0_alpha_new <- function(h){(1/sqrt(pi))*exp(alpha_new + sqrt(2*tau)*h) /(1+exp(alpha_new + sqrt(2*tau)*h))}
    Px1_alpha_new <- function(h){(1/sqrt(pi))*exp(alpha_new + beta + sqrt(2*tau)*h) / (1+exp(alpha_new + beta + sqrt(2*tau)*h))}
    Rho_comp1a <- function(h){ (1/sqrt(pi))*((exp(alpha_new + sqrt(2*tau)*h) /(1+exp(alpha_new + sqrt(2*tau)*h)))^2) }
    Rho_comp2a <- function(h){ (1/sqrt(pi))*(exp(alpha_new + sqrt(2*tau)*h) / ((1+exp(alpha_new + sqrt(2*tau)*h))^2)) }
    rho_comp1_a <- hermite.h.quadrature(Rho_comp1a,rule)
    rho_comp2_a <- hermite.h.quadrature(Rho_comp2a,rule)
    
    beta_new <- beta + delta   
    Px1_beta_new <- function(h){(1/sqrt(pi))*exp(alpha + beta_new + sqrt(2*tau)*h) / (1+exp(alpha + beta_new + sqrt(2*tau)*h))}
    
    tau_new <- tau + delta   
    Px0_tau_new <- function(h){(1/sqrt(pi))*exp(alpha + sqrt(2*tau_new)*h) /(1+exp(alpha + sqrt(2*tau_new)*h))}
    Px1_tau_new <- function(h){(1/sqrt(pi))*exp(alpha + beta + sqrt(2*tau_new)*h) / (1+exp(alpha + beta + sqrt(2*tau_new)*h))}
    Rho_comp1t <- function(h){ (1/sqrt(pi))*((exp(alpha + sqrt(2*tau_new)*h) /(1+exp(alpha + sqrt(2*tau_new)*h)))^2) }
    Rho_comp2t <- function(h){ (1/sqrt(pi))*(exp(alpha + sqrt(2*tau_new)*h) / ((1+exp(alpha + sqrt(2*tau_new)*h))^2)) }
    rho_comp1_t <- hermite.h.quadrature(Rho_comp1t,rule)
    rho_comp2_t <- hermite.h.quadrature(Rho_comp2t,rule)
    
    
    
    P0_hat_a_new <- hermite.h.quadrature(Px0_alpha_new,rule)
    P0_hat_b_new <- P0_hat
    P0_hat_t_new <- hermite.h.quadrature(Px0_tau_new,rule)
    
    P1_hat_a_new <- hermite.h.quadrature(Px1_alpha_new,rule)
    P1_hat_b_new <- hermite.h.quadrature(Px1_beta_new,rule)
    P1_hat_t_new <- hermite.h.quadrature(Px1_tau_new,rule)
    
    rho_hat_a_new <- (rho_comp1_a - (P0_hat_a_new)^2) / (rho_comp1_a - (P0_hat_a_new)^2 + rho_comp2_a)
    rho_hat_b_new <- rho_hat
    rho_hat_t_new <- (rho_comp1_t - (P0_hat_t_new)^2) / (rho_comp1_t - (P0_hat_t_new)^2 + rho_comp2_t)
    
      
    ## 
    f <- c(P0_hat - P0, P1_hat - P1, rho_hat - rho)
    f_P0_new <- c(P0_hat_a_new - P0, P0_hat_b_new - P0, P0_hat_t_new - P0)
    f_P1_new <- c(P1_hat_a_new - P1, P1_hat_b_new - P1, P1_hat_t_new - P1)
    f_rho_new <- c(rho_hat_a_new - rho, rho_hat_b_new - rho, rho_hat_t_new - rho)

    ## jacobian derivative matrix
    dx <- rbind(c( (f_P0_new[1]-f[1])/delta, (f_P0_new[2]-f[1])/delta, (f_P0_new[3]-f[1])/delta ), 
                c( (f_P1_new[1]-f[2])/delta, (f_P1_new[2]-f[2])/delta, (f_P1_new[3]-f[2])/delta ),
                c( (f_rho_new[1]-f[3])/delta, (f_rho_new[2]-f[3])/delta, (f_rho_new[3]-f[3])/delta ) ) 
    
    # next value
    x1 <- x0 - solve(dx) %*% rbind(f[1],f[2],f[3]) 
    
    alpha_list[i] <- x1[1]
    beta_list[i] <- x1[2]
    tau_list[i] <- x1[3]
    
    # Once the difference between x0 and x1 becomes small <- 0.00001, output the results.
    if (abs(x1[1] - x0[1]) < 1e-8  & abs(x1[2] - x0[2]) < 1e-8 & abs(x1[3] - x0[3]) < 1e-8) {
      alpha.approx <- tail(alpha_list, n=1)
      beta.approx <- tail(beta_list, n=1)
      tau.approx <- tail(tau_list, n=1)
      #Px0 <- function(h){ (1/sqrt(pi))*exp(alpha.approx + sqrt(2*tau.approx)*h) /(1+exp(alpha.approx + sqrt(2*tau.approx)*h)) }
      #Px1 <- function(h){(1/sqrt(pi))*exp(alpha.approx + beta.approx + sqrt(2*tau.approx)*h) / (1+exp(alpha.approx + beta.approx + sqrt(2*tau.approx)*h))}
      #P0.approx <- sum(hermite.h.quadrature(Px0,rule))
      #P1.approx <- sum(hermite.h.quadrature(Px1,rule))
      res <- list('alpha approximation' = alpha.approx,
                  'beta approximation' = beta.approx,
                  'tau Square approximation' = tau.approx,
                  'iterations' = i)
      return(res)
    }
    # If Newton-method has not yet reached convergence set x1 as x0 and continue
    x0 <- x1
  }
  
}







