ewd.weight.base<-function(x, tune){return(1-exp(-x/tune))}
ewd.weight<-function(x, tune){return(sapply(x, ewd.weight.base, tune=tune))}

dpd.weight.base<-function(x, tune){return(x^tune)}
dpd.weight<-function(x, tune){return(sapply(x, dpd.weight.base, tune=tune))}

mle.weight.base<-function(x){return(1)}
mle.weight<-function(x){return(sapply(x, mle.weight.base))}

u.base<-function(x, theta){return((x^2 - theta^2)/(theta^3))}
u<-function(x, theta){return(sapply(x, u.base, theta=theta))}

f.base<-function(x, theta){return(dnorm(x, mean=0, sd=theta))}
f<-function(x, theta){return(sapply(x, f.base, theta=theta))}

ewd.finder.base<-function(theta, data, tune){return((mean(u(data, theta)*
                                                            ewd.weight(f(data, theta), tune=tune)) -
                                                       integrate(function(x) u(x, theta)*ewd.weight(f(x, theta), tune=tune)*f(x, theta), -Inf, Inf)$value 
))}
ewd.finder<-function(data, tune){
  return(uniroot(ewd.finder.base,
                 interval=c(0.75, 4),
                 data=data,
                 tune=tune
  )$root)}

dpd.finder.base<-function(theta, data, tune){return((mean(u(data, theta)*
                                                            dpd.weight(dnorm(data, 0, theta), tune=tune)) -
                                                       integrate(function(x) u(x, theta)*dpd.weight(dnorm(x, 0, theta), tune=tune)*dnorm(x, 0, theta), -Inf, Inf)$value)) }
dpd.finder.rest<-function(data, tune){
  return(uniroot(dpd.finder.base, 
                 interval=c(0.01, 1), 
                 data=data, 
                 tune=tune)$root)
    }

mle.finder<-function(data){return(sd(data))}

#avar part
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

ewd.dpd.link<-function(ewd.tune){
  est.fn<-function(x){
    0.5/tune.avar.ewd(ewd.tune, 1) - 0.5/tune.avar.dpd(x, 1)
  }
  return(rootSolve::multiroot(est.fn,
                              start=0.5)$root)
}

data.gen<-function(cont.sd, cont.prop, n){
  true<-rnorm(n, 0, 1)
  cont<-rnorm(n, 0, cont.sd)
  indicator<-rbinom(n, 1, cont.prop)
  return(indicator*cont + (1-indicator)*true)
}

mse<-function(data, target){
  mean((data-target)^2)
}




























