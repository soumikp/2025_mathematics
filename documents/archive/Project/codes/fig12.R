#### setup ####
data<-c(0.553, 0.570, 0.576, 0.601, 0.606, 0.606, 0.609, 0.611, 0.615, 0.628,
        0.654, 0.662, 0.668, 0.670, 0.672, 0.690, 0.693, 0.749, 0.844, 0.933)
data<-cbind(data, rep(1, length(data)))
##### b.ewd function #####
b.ewd.base<-function(x, tune){
  g<--digamma(1)
  if(x==0){
    return (0)
  }else{
    return (g*x - x + tune - tune*exp(-x/tune) + x*log(x/tune) + x*expint::expint_E1(x/tune))
  }
}

b.ewd<-function(x, tune){
  return(sapply(x, b.ewd.base, tune=tune))
}

b.dash.ewd.base<-function(x, tune){
  g<--digamma(1)
  if(x==0){
    return (0)
  }else{
    return (g + log(x/tune) + expint::expint_E1(x/tune))
  }
}

b.dash.ewd<-function(x, tune){
  return(sapply(x, b.dash.ewd.base, tune=tune))
}

##### optim approach: unrestricted #####
ewd.div.helper.unrest<-function(data, 
                                par, 
                                tune){
  
  beta<-par[-length(par)]
  sd<-par[length(par)]
  
  mean<-as.numeric(crossprod(data[-1], beta))
  
  sample<-b.dash.ewd(dnorm(data[1], 
                           mean, 
                           sd), 
                     tune=tune)
  
  pop.helper<-function(x){
    (b.dash.ewd(dnorm(x, 
                      mean, 
                      sd), 
                tune=tune)*dnorm(x, 
                                 mean, 
                                 sd) - b.ewd(dnorm(x,
                                                   mean, 
                                                   sd), 
                                             tune=tune))
  }
  pop<-integrate(pop.helper, -Inf, Inf)$value
  return(pop-sample)
}

ewd.div.unrest<-function(par, data, tune){
  mean(apply(data, 1, ewd.div.helper.unrest, par=par, tune=tune))
}

ewd.finder.unrest<-function(data, tune){
  constrOptim(c(mean(as.vector(data[,1])), sd(as.vector(data[,1]))), 
              grad=NULL,
              ewd.div.unrest, 
              data=data, 
              ui=rbind(c(0, 1)), 
              ci=c(0.01),
              tune=tune)$par
}

##### optim approach: restricted #####
ewd.div.helper.rest <- function(data, 
                                par, 
                                tune, 
                                rest){
  sd<-par
  
  mean<-rest
  
  sample<-b.dash.ewd(dnorm(data[1], 
                           mean, 
                           sd), 
                     tune=tune)
  
  pop.helper<-function(x){
    (b.dash.ewd(dnorm(x, 
                      mean, 
                      sd), 
                tune=tune)*dnorm(x, 
                                 mean, 
                                 sd) - b.ewd(dnorm(x,
                                                   mean, 
                                                   sd), 
                                             tune=tune))
  }
  pop<-integrate(pop.helper, -Inf, Inf)$value
  return(pop-sample)
}

ewd.div.rest<-function(par, data, tune, rest){
  mean(apply(data, 1, ewd.div.helper.rest, par=par, tune=tune, rest=rest))
}

ewd.finder.rest<-function(data, tune, rest){
  constrOptim(sd(as.vector(data[,1])), 
              grad=NULL,
              ewd.div.rest, 
              data=data, 
              ui=rbind(c(1)), 
              ci=c(0.01),
              tune=tune, 
              rest=rest)$par
}


#### test statistic helpers ####
xi <- function(tune, par){
  
  integrand <- function(t){
    (t*t - 1)*pexp(dnorm(t)/par[2], rate = 1/tune)*dnorm(t)/par[2]
  }
  return(c(0, integrate(integrand, -Inf, Inf)$value))
}#okay

#(xi(0.5, c(1, 0.5))%*%t(xi(0.5, c(1, 0.5))))[2,2]


k <- function(tune, par){
  
  k.11.fn <- function(t){
    t*t*(pexp(dnorm(t)/par[2], rate = 1/tune)^2)*dnorm(t)
  }
  
  k.22.fn <- function(t){
    ((t*t - 1)^2)*(pexp(dnorm(t)/par[2], rate = 1/tune)^2)*dnorm(t)/(par[2]^2)
  }
  
  k.11 <- integrate(k.11.fn, -Inf, Inf)$value
  k.22 <- integrate(k.22.fn, -Inf, Inf)$value - (xi(tune, par)%*%t(xi(tune, par)))[2,2]
  
  return(rbind(c(k.11, 0), c(0, k.22)))
}#okay

j <- function(tune, par){
  tune=tune
  par=par
  
  j.11.fn <- function(t){
    t*t*(pexp(dnorm(t)/par[2], rate = 1/tune))*dnorm(t)
  }
  
  j.22.fn <- function(t){
    ((t*t - 1)^2)*(pexp(dnorm(t)/par[2], rate = 1/tune))*dnorm(t)/(par[2]^2)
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

m <- matrixfn(tune, par)


#### test statistic ####
ewdts <- function(data, beta, rest){
  theta.hat <- ewd.finder.unrest(data, beta)
  theta.tilde <- suppressWarnings(c(rest, ewd.finder.rest(data, beta, rest = rest)))
  
  g<-function(x){
    dnorm(x, theta.hat[1], theta.hat[2])
  }
  
  f<-function(x){
    dnorm(x, theta.tilde[1], theta.tilde[2])
  }
  
  integrand<- function(x, beta){
    (b.ewd(g(x), tune=beta) - b.ewd(f(x), tune=beta)) - (g(x) - f(x))*b.dash.ewd(f(x), tune=beta)}
  
  ewdts <- (2*nrow(data)*integrate(integrand, -Inf, Inf, beta=beta)$value)
  
  scaler <- 1/eigen(matrixfn(beta, theta.tilde), only.values=TRUE)$values[1]
  
  return (pchisq(scaler*ewdts, 1, lower.tail=FALSE))
}

rest <- data[,1]
rest <- rest[rest<0.72]

t.test(rest, 
       mu = 0.618)






#### p values ####
tune.val <- 2^(-15:15)/100
tune
ewdts(data, tune, 0.618)


p.val<-sapply((1:15)/10, ewdts, data= data, rest=0.618)
