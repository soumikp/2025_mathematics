###simulations for poisson data.

u.base<-function(x, lambda){
  return((x-lambda)/lambda)
}
u<-function(x, lambda){
  return(sapply(x, u.base, lambda=lambda))
}

ewd.weight.base<-function(x, tune){
  return(1-exp(-x/tune))
}
ewd.weight<-function(x, tune){
  return(sapply(x, ewd.weight.base, tune=tune))
}

dpd.weight.base<-function(x, tune){
  return(x^tune)
}
dpd.weight<-function(x, tune){
  return(sapply(x, dpd.weight.base, tune=tune))
}




tune.avar.ewd.pois<-function(tune, lambda){
  k1.func<-function(x, tune, lambda){
      ((u(x, lambda)*
      ewd.weight(dpois(x, lambda), tune))^2)*
      dpois(x, lambda)
  }
  
  k2.func<-function(x, tune, lambda){
    ((u(x, lambda)*
        ewd.weight(dpois(x, lambda), tune))^1)*
      dpois(x, lambda)
  }
  
  j.func<-function(x, tune, lambda){
    ((u(x, lambda)^2)*
        ewd.weight(dpois(x, lambda), tune))*
      dpois(x, lambda)
  }
  
  j<-sum(j.func(0:2^15, tune, lambda))
  k<-sum(k1.func(0:2^15, tune, lambda)) - (sum(k2.func(0:2^15, tune, lambda)))^2
  return(k/(j*j))
}

tune.avar.dpd.pois<-function(tune, lambda){
  k1.func<-function(x, tune, lambda){
    ((u(x, lambda)*
        dpd.weight(dpois(x, lambda), tune))^2)*
      dpois(x, lambda)
  }
  
  k2.func<-function(x, tune, lambda){
    ((u(x, lambda)*
        dpd.weight(dpois(x, lambda), tune))^1)*
      dpois(x, lambda)
  }
  
  j.func<-function(x, tune, lambda){
    ((u(x, lambda)^2)*
       dpd.weight(dpois(x, lambda), tune))*
      dpois(x, lambda)
  }
  
  j<-sum(j.func(0:2^15, tune, lambda))
  k<-sum(k1.func(0:2^15, tune, lambda)) - (sum(k2.func(0:2^15, tune, lambda)))^2
  return(k/(j*j))
}

dpd.ewd.link.base<-function(alpha, beta, lambda){
  (tune.avar.ewd.pois(beta, lambda)/tune.avar.dpd.pois(alpha, lambda) - 1)
}

dpd.ewd.link<-function(beta){
  uniroot(dpd.ewd.link.base, 
          interval=c(0.0001, 0.9999), 
          beta=beta, 
          lambda=1)$root
}

# 
# 10/tune.avar.dpd.pois(1, 10)
# 
# 
# 100*round(10/tune.avar.dpd.pois(0.25, 10), 3)
# 100*round(3/tune.avar.dpd.pois(0.5, 3), 3)
# 


round(100*3/sapply(c(0.02, 0.05, 0.10, 0.25, 0.5, 1), tune.avar.dpd.pois, lambda=3), 1)
