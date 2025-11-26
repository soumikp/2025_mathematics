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
u.base<-function(x, theta){return(theta^2-x^2)}
u<-function(x, theta){return(sapply(x, u.base, theta=theta))}

f.base<-function(x, theta){return(dnorm(x, 0, sd=theta))}
f<-function(x, theta){return(sapply(x, f.base, theta=theta))}

#### estimating functions ####
mle.finder<-function(data){
  return(sd(data))
}

ewd.finder.base<-function(theta, data, tune){
  samp<-mean(u(data, theta)*ewd.weight(dnorm(data, 0, sd=theta), tune=tune))
  pop.helper<-function(x, theta, tune){
    u(x, theta)*ewd.weight(dnorm(x, 0, sd=theta), tune=tune)*dnorm(x, 0, sd=theta)
  }
  pop<-integrate(pop.helper, -Inf, Inf, theta=theta, tune=tune)$value
  return(abs(samp-pop))
}

ewd.finder<-function(data, tune){
  suppressWarnings(constrOptim(sd(data),
                               grad=NULL,
                               ewd.finder.base,
                               data=data, 
                               tune=tune, 
                               ui=c(1),
                               ci=c(0.01))$par)
}

dpd.finder.base<-function(theta, data, tune){
  samp<-mean(u(data, theta)*dpd.weight(dnorm(data, 0, sd=theta), tune=tune))
  pop.helper<-function(x, theta, tune){
    u(x, theta)*dpd.weight(dnorm(x, 0, sd=theta), tune=tune)*dnorm(x, 0, sd=theta)
  }
  pop<-integrate(pop.helper, -Inf, Inf, theta=theta, tune=tune)$value
  return(abs(samp-pop))
}

dpd.finder<-function(data, tune){
  suppressWarnings(constrOptim(sd(data),
                               grad=NULL,
                               dpd.finder.base,
                               data=data, 
                               tune=tune, 
                               ui=c(1),
                               ci=c(0.01))$par)
}

#### avar part ####
tune.avar.dpd<-function(tune, theta){
  k1.func<-function(x, tune, theta){
    ((u(x, theta)*dpd.weight(dnorm(x, 0, theta), tune=tune))^2)*dnorm(x, 0, theta)
  }
  k2.func<-function(x, tune, theta){
    ((u(x, theta)*dpd.weight(dnorm(x, 0, theta), tune=tune))^1)*dnorm(x, 0, theta)
  }
  
  j.func<-function(x, tune, theta){
    ((u(x, theta)^2)*dpd.weight(dnorm(x, 0, theta), tune=tune))*dnorm(x, 0, theta)
  }
  
  j<-integrate(j.func, tune=tune, theta=theta, -Inf, Inf)$value
  k1<-integrate(k1.func, tune=tune, theta=theta, -Inf, Inf)$value
  k2<-integrate(k2.func, tune=tune, theta=theta, -Inf, Inf)$value
  k<-k1-k2^2
  return(k/(j*j))
}

tune.avar.ewd<-function(tune, theta){
  k1.func<-function(x, tune, theta){
    ((u(x, theta)*ewd.weight(dnorm(x, 0, theta), tune=tune))^2)*dnorm(x, 0, theta)
  }
  k2.func<-function(x, tune, theta){
    ((u(x, theta)*ewd.weight(dnorm(x, 0, theta), tune=tune))^1)*dnorm(x, 0, theta)
  }
  
  j.func<-function(x, tune, theta){
    ((u(x, theta)^2)*ewd.weight(dnorm(x, 0, theta), tune=tune))*dnorm(x, 0, theta)
  }
  
  j<-integrate(j.func, tune=tune, theta=theta, -Inf, Inf)$value
  k1<-integrate(k1.func, tune=tune, theta=theta, -Inf, Inf)$value
  k2<-integrate(k2.func, tune=tune, theta=theta, -Inf, Inf)$value
  k<-k1-k2^2
  return(k/(j*j))
}

ewd.link.dpd<-function(ewd.tune){
  est.fn<-function(x){
    0.5/tune.avar.ewd(ewd.tune, 1) - 0.5/tune.avar.dpd(x, 1)
  }
  return(rootSolve::multiroot(est.fn,
                              start=0.5)$root)
}


# results.ewd<-NULL
# results.dpd<-NULL

set.seed(1000)
data<-data.gen(200, 5000, 0.05, 1, 3)

n=200

estim.ewd<-cbind(apply(data, 1, mle.finder),
                 apply(data, 1, ewd.finder, tune=1/1024), 
                 #apply(data, 1, ewd.finder, tune=1/256), 
                 apply(data, 1, ewd.finder, tune=1/64),  
                 apply(data, 1, ewd.finder, tune=1/16),  
                 apply(data, 1, ewd.finder, tune=1/4),  
                 #apply(data, 1, ewd.finder, tune=1),  
                 apply(data, 1, ewd.finder, tune=4)  
                 #apply(data, 1, ewd.finder, tune=16)
)
results.ewd<-cbind(results.ewd, round(n*apply(estim.ewd, 2, mse, target = 1), 3))

estim.dpd<-cbind(#apply(data, 1, mle.finder),
  apply(data, 1, dpd.finder, tune=ewd.dpd.link(1/1024)),
  # apply(data, 1, dpd.finder, tune=ewd.dpd.link(1/256)),
  apply(data, 1, dpd.finder, tune=ewd.dpd.link(1/64)),
  apply(data, 1, dpd.finder, tune=ewd.dpd.link(1/16)),
  apply(data, 1, dpd.finder, tune=ewd.dpd.link(1/4)),
  #apply(data, 1, dpd.finder, tune=ewd.dpd.link(1)),
  apply(data, 1, dpd.finder, tune=ewd.dpd.link(4)),
  apply(data, 1, dpd.finder, tune=1))

results.dpd<-cbind(results.dpd, round(n*apply(estim.dpd, 2, mse, target = 1), 3))
