#### weight functions####
mle.weight.base<-function(x){
  return(1) 
}
mle.weight<-function(x){
  return(sapply(x, mle.weight.base))
}

ewd.weight.base<-function(x, tune){
  pexp(x, rate=1/tune)
}
ewd.weight<-function(x, tune){
  return(sapply(x, ewd.weight.base, tune=tune))
}

dpd.weight.base<-function(x, tune){
  x^tune
}
dpd.weight<-function(x, tune){
  return(sapply(x, dpd.weight.base, tune=tune))
}
#### helper functions ####
u.base<-function(x, theta){return((x-theta))}
u<-function(x, theta){return(sapply(x, u.base, theta=theta))}

#### estimating functions ####
mle.finder<-function(data){
  return(mean(data))
}

ewd.finder.base<-function(theta, data, tune){
  samp<-mean(u(data, theta)*ewd.weight(dexp(data, rate=1/theta), tune=tune))
  pop.helper<-function(x, theta, tune){
    u(x, theta)*ewd.weight(dexp(x, rate=1/theta), tune=tune)*dexp(x, rate=1/theta)
  }
  pop<-integrate(pop.helper, 0, Inf, theta=theta, tune=tune)$value
  return(abs(samp-pop))
}

ewd.finder<-function(data, tune){
  optimize(ewd.finder.base,
           interval=c(0.1, 9), 
           data=data, 
           tune=tune)$minimum
}

dpd.finder.base<-function(theta, data, tune){
  samp<-mean(u(data, theta)*dpd.weight(dexp(data, rate=1/theta), tune=tune))
  pop.helper<-function(x, theta, tune){
    u(x, theta)*dpd.weight(dexp(x, rate=1/theta), tune=tune)*dexp(x, rate=1/theta)
  }
  pop<-integrate(pop.helper, 0, Inf, theta=theta, tune=tune)$value
  return((samp-pop))
}

dpd.finder<-function(data, tune){
  uniroot(dpd.finder.base, 
          interval=c(0.1, 9), 
          data=data, 
          tune=tune)$root
}
#### avar part ####
tune.avar.dpd<-function(tune, theta){
  k1.func<-function(x, tune, theta){
    ((u(x, theta)*dpd.weight(dexp(x, rate=1/theta), tune=tune))^2)*dexp(x, rate=1/theta)
  }
  k2.func<-function(x, tune, theta){
    ((u(x, theta)*dpd.weight(dexp(x, rate=1/theta), tune=tune))^1)*dexp(x, rate=1/theta)
  }
  
  j.func<-function(x, tune, theta){
    ((u(x, theta)^2)*dpd.weight(dexp(x, rate=1/theta), tune=tune))*dexp(x, rate=1/theta)
  }
  
  j<-integrate(j.func, tune=tune, theta=theta, 0, Inf)$value
  k1<-integrate(k1.func, tune=tune, theta=theta, 0, Inf)$value
  k2<-integrate(k2.func, tune=tune, theta=theta, 0, Inf)$value
  k<-k1-k2^2
  return(k/(j*j))
}

tune.avar.ewd<-function(tune, theta){
  k1.func<-function(x, tune, theta){
    ((u(x, theta)*ewd.weight(dexp(x, rate=1/theta), tune=tune))^2)*dexp(x, rate=1/theta)
  }
  k2.func<-function(x, tune, theta){
    ((u(x, theta)*ewd.weight(dexp(x, rate=1/theta), tune=tune))^1)*dexp(x, rate=1/theta)
  }
  
  j.func<-function(x, tune, theta){
    ((u(x, theta)^2)*ewd.weight(dexp(x, rate=1/theta), tune=tune))*dexp(x, rate=1/theta)
  }
  
  j<-integrate(j.func, tune=tune, theta=theta, 0, Inf)$value
  k1<-integrate(k1.func, tune=tune, theta=theta, 0, Inf)$value
  k2<-integrate(k2.func, tune=tune, theta=theta, 0, Inf)$value
  k<-k1-k2^2
  return(k/(j*j))
}

ewd.link.dpd<-function(ewd.tune, theta){
  est.fn<-function(x){
    abs(tune.avar.ewd(ewd.tune, theta)/tune.avar.dpd(x, theta) - 1)
  }
  return(optimise(est.fn, c(0.000001, 1))$minimum)
}

mse<-function(data, target){
  mean((data-target)^2)
}

data.gen<-function(n, cont.mean, cont.prop){
  true<-rexp(n, rate=1)
  cont<-rexp(n, rate=1/cont.mean)
  indicator<-rbinom(n, 1, cont.prop)
  
  return((1-indicator)*true + indicator*cont)
}