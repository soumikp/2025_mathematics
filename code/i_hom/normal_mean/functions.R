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
u.base<-function(x, theta){return(theta-x)}
u<-function(x, theta){return(sapply(x, u.base, theta=theta))}

f.base<-function(x, theta){return(dnorm(x, theta, 1))}
f<-function(x, theta){return(sapply(x, f.base, theta=theta))}


#### estimating functions ####
mle.finder<-function(data){
  return(mean(data))
}

ewd.finder.base<-function(theta, data, tune){
  samp<-mean(u(data, theta)*ewd.weight(dnorm(data, theta, 1), tune=tune))
  return((samp))
}

ewd.finder<-function(data, tune){
  rootSolve::multiroot(ewd.finder.base, 
                       start=mean(data), 
                       data=data, 
                       tune=tune)$root
}

dpd.finder.base<-function(theta, data, tune){
  samp<-mean(u(data, theta)*dpd.weight(dnorm(data, theta, 1), tune=tune))
  return((samp))
}

dpd.finder<-function(data, tune){
  uniroot(dpd.finder.base, 
          interval = c(-2, 2), 
          data=data, 
          tune=tune)$root
}

#### avar equators #### 
tune.avar.ewd<-function(tune){
  k.func<-function(x, k){
    (x^2)*(pexp(dnorm(x), rate=1/k)^2)*dnorm(x)
    #(x^2)*dnorm(x)
  }
  
  j.func<-function(x, k){
    (x^2)*(pexp(dnorm(x), rate=1/k))*dnorm(x)
    #(x^2)*dnorm(x)
  }
  
  j<-integrate(j.func, k=tune, -Inf, Inf)$value
  k<-integrate(k.func, k=tune, -Inf, Inf)$value
  return(k/(j*j))
}

tune.avar.dpd<-function(tune){
  k.func<-function(x, k){
    (x^2)*(dnorm(x)^k)^(2)*dnorm(x)
    #(x^2)*dnorm(x)
  }
  
  j.func<-function(x, k){
    (x^2)*(dnorm(x)^k)*dnorm(x)
    #(x^2)*dnorm(x)
  }
  
  j<-integrate(j.func, k=tune, -Inf, Inf)$value
  k<-integrate(k.func, k=tune, -Inf, Inf)$value
  return(k/(j*j))
}

ewd.link.dpd<-function(ewd.tune){
  helper<-function(tune, ewd.tune){
    tune.avar.dpd(tune) - tune.avar.ewd(ewd.tune)
  }
  return(rootSolve::multiroot(helper, 
                       start=runif(1), 
                       ewd.tune=ewd.tune)$root)
}

mse<-function(data, target){
  mean((data-target)^2)
}

data.gen<-function(cont.mean, cont.prop, n){
  true<-rnorm(n, 0, 1)
  cont<-rnorm(n, cont.mean, 1)
  indicator<-rbinom(n, 1, cont.prop)
  return(indicator*cont + (1-indicator)*true)
}
