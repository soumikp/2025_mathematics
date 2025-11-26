weight <- function(x, rate){
  return ((1+rate)*(x^rate))
}

xi <- function(tune, par){
  
  integrand <- function(t){
    (t*t - 1)*weight(dnorm(t)/par[2], rate = tune)*dnorm(t)/par[2]
  }
  return(c(0, integrate(integrand, -Inf, Inf)$value))
}#okay

#(xi(0.5, c(1, 0.5))%*%t(xi(0.5, c(1, 0.5))))[2,2]


k <- function(tune, par){
  
  k.11.fn <- function(t){
    t*t*(weight(dnorm(t)/par[2], rate = tune)^2)*dnorm(t)
  }
  
  k.22.fn <- function(t){
    ((t*t - 1)^2)*(weight(dnorm(t)/par[2], rate = tune)^2)*dnorm(t)/(par[2]^2)
  }
  
  k.11 <- integrate(k.11.fn, -Inf, Inf)$value
  k.22 <- integrate(k.22.fn, -Inf, Inf)$value - (xi(tune, par)%*%t(xi(tune, par)))[2,2]
  
  return(rbind(c(k.11, 0), c(0, k.22)))
}#okay

j <- function(tune, par){
  tune=tune
  par=par
  
  j.11.fn <- function(t){
    t*t*(weight(dnorm(t)/par[2], rate = tune))*dnorm(t)
  }
  
  j.22.fn <- function(t){
    ((t*t - 1)^2)*(weight(dnorm(t)/par[2], rate = tune))*dnorm(t)/(par[2]^2)
  }
  
  j.11 <- integrate(j.11.fn, -Inf, Inf)$value
  j.22 <- integrate(j.22.fn, -Inf, Inf)$value 
  
  return(rbind(c(j.11, 0), c(0, j.22)))
}#okay

b <- function(tune, par){
  g <- c(1, 0)
  
  return(solve(j(tune, par))%*%
           g%*%
           j(tune, par)[1,1]%*%
           t(g)%*%
           solve(j(tune, par)))
}#okay

a <- function(tune, par){
  return(j(tune, par))
}  #okay

matrixfn <- function(tune, par){
  return(a(tune, par)%*%
           b(tune, par)%*%
           k(tune, par)%*%
           b(tune, par))
}

m <- matrixfn(beta, par)

beta <- 0.5 
par <- c(0.5, 10)
theta.tilde <- par

1/eigen(m, only.values=TRUE)$values[1]


(theta.tilde[2]*sqrt(beta + 1)*((2*beta + 1)^(1.5))*((2*pi)^(beta/2)))/((beta + 1)^3)


