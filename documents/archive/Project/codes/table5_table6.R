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
  samp<-mean(u(data, theta)*ewd.weight(dpois(data, theta), tune=tune))
  pop.helper<-function(x, theta, tune){
    u(x, theta)*ewd.weight(dpois(x, theta), tune=tune)*dpois(x, theta)
  }
  pop<-sum(sapply(seq(0, 2^10, 1), pop.helper, theta=theta, tune=tune))
  return((samp-pop))
}

ewd.finder<-function(data, tune){
  uniroot(ewd.finder.base, 
          interval=c(0.01, mean(data)), 
          data=data, 
          tune=tune)$root
}

dpd.finder.base<-function(theta, data, tune){
  samp<-mean(u(data, theta)*dpd.weight(dpois(data, theta), tune=tune))
  pop.helper<-function(x, theta, tune){
    u(x, theta)*dpd.weight(dpois(x, theta), tune=tune)*dpois(x, theta)
  }
  pop<-sum(sapply(seq(0, 2^10, 1), pop.helper, theta=theta, tune=tune))
  return((samp-pop))
}

dpd.finder<-function(data, tune){
  uniroot(dpd.finder.base, 
          interval=c(0.01, mean(data)), 
          data=data, 
          tune=tune)$root
}



data <- rep(c(0:11, 19), times=c(65,14,10,6,4,2,2,2,1,1,1, 2,1))

dpd.finder(data, 0.01)
ewd.finder(data, 0.01)



