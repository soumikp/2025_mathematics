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
u.base<-function(x, theta){
  mu<-theta[1]
  sig<-theta[2]
  
  c1<-(x-mu)/sig
  
  c2<-((x-mu)/sig)^3 - 1/sig
   
  return(c(c1, c2))
}
u<-function(x, theta){return(sapply(x, u.base, theta=theta))}


#### estimating functions ####
mle.finder<-function(data){
  return(c(mean(data), 
           sd(data)))
}

ewd.finder.base<-function(theta, data, tune){
  samp<-apply((u(data, theta)*ewd.weight(dnorm(data, theta[1], theta[2]), tune=tune)), 
              1, 
              mean)
  
  pop.helper.1<-function(x, theta, tune){
    u(x, theta)[1]*ewd.weight(dnorm(x, theta[1], theta[2]), 
                              tune=tune)*dnorm(x, theta[1], theta[2])}
  
  
  pop.helper.2<-function(x, theta, tune){
    u(x, theta)[2]*ewd.weight(dnorm(x, theta[1], theta[2]), 
                              tune=tune)*dnorm(x, theta[1], theta[2])
  }
  
  pop<-c(0, 
         integrate(pop.helper.2, -Inf, Inf, theta=theta, tune=tune)$value)
  
  return(abs(samp-pop))
}

ewd.finder<-function(data, tune){
  rootSolve::multiroot(ewd.finder.base, 
                       mle.finder(data), 
                       data=data, 
                       tune=tune)$root
}



dpd.finder.base<-function(theta, data, tune){
  samp<-apply((u(data, theta)*dpd.weight(dnorm(data, theta[1], theta[2]), tune=tune)), 
              1, 
              mean)
  
  pop.helper.1<-function(x, theta, tune){
    ((u(x, theta)[1])*
       (dpd.weight(dnorm(x, theta[1], theta[2]), tune=tune))*
       dnorm(x, theta[1], theta[2]))
  }
  
    pop.helper.2<-function(x, theta, tune){
    ((u(x, theta)[2])*
       (dpd.weight(dnorm(x, theta[1], theta[2]), tune=tune))*
       dnorm(x, theta[1], theta[2]))
  }
  
  pop<-c(0, 
         integrate(pop.helper.2, -Inf, Inf, theta=theta, tune=tune)$value)
  
  return(abs(samp-pop))
}

dpd.finder<-function(data, tune){
  rootSolve::multiroot(dpd.finder.base, 
                       mle.finder(data), 
                       data=data, 
                       tune=tune)$root
}