u.base<-function(x, lambda){
  return((x-lambda)/(lambda^2))
}
u<-function(x, lambda){
  return(sapply(x, u.base, lambda=lambda))
}

f.base<-function(x, lambda){
  return(dexp(x, rate=1/lambda))
}
f<-function(x, lambda){
  return(sapply(x, f.base, lambda=lambda))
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

tune.avar.ewd.exp<-function(tune, lambda){
  k1.func<-function(x, tune, lambda){
    ((u(x, lambda)*
        ewd.weight(f(x, lambda), tune))^2)*
      f(x, lambda)
  }
  
  k2.func<-function(x, tune, lambda){
    ((u(x, lambda)*
        ewd.weight(f(x, lambda), tune))^1)*
      f(x, lambda)
  }
  
  j.func<-function(x, tune, lambda){
    ((u(x, lambda)^2)*
       ewd.weight(f(x, lambda), tune))*
      f(x, lambda)
  }
  
  j<-integrate(j.func, 0.001, Inf, tune=tune, lambda=lambda)$value
  k<-integrate(k1.func, 0.001, Inf, tune=tune, lambda=lambda)$value - (integrate(k2.func, 0.001, Inf, tune=tune, lambda=lambda)$value)^2
  return(k/(j*j))
}

tune.avar.dpd.exp<-function(tune, lambda){
  k1.func<-function(x, tune, lambda){
    ((u(x, lambda)*
        dpd.weight(f(x, lambda), tune))^2)*
      f(x, lambda)
  }
  
  k2.func<-function(x, tune, lambda){
    ((u(x, lambda)*
        dpd.weight(f(x, lambda), tune))^1)*
      f(x, lambda)
  }
  
  j.func<-function(x, tune, lambda){
    ((u(x, lambda)^2)*
       dpd.weight(f(x, lambda), tune))*
      f(x, lambda)
  }
  
  j<-integrate(j.func, 0.001, Inf, tune=tune, lambda=lambda)$value
  k<-integrate(k1.func, 0.001, Inf, tune=tune, lambda=lambda)$value - (integrate(k2.func, 0.001, Inf, tune=tune, lambda=lambda)$value)^2
  return(k/(j*j))
}

dpd.ewd.link<-function(ewd.tune){
  
  target<-5/tune.avar.ewd.exp(ewd.tune, lambda=5)
  
  seq<-seq(0.001, 1, 0.001)
  
  aim<-5/sapply(seq, tune.avar.dpd.exp, lambda=5)
  
  return(seq[which.min(abs(aim-target))])
}
# 
# tune<-c(0.02, 0.05, 0.10, 0.25, 0.50, 1)
# 100*round(25/sapply(tune, tune.avar.dpd.exp, lambda=5), 3)
# tune<-c(1/4096, 1/2048, 1/1024, 1/512, 1/256, 1/128, 1/64, 1/32, 1/16, 1/8, 1/4, 1/2, 1)
# 100*round(25/sapply(tune, tune.avar.ewd.exp, lambda=5), 3)
