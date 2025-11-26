#### setup ####
data<-c(0.553, 0.570, 0.576, 0.601, 0.606, 0.606, 0.609, 0.611, 0.615, 0.628,
        0.654, 0.662, 0.668, 0.670, 0.672, 0.690, 0.693, 0.749, 0.844, 0.933)
data<-cbind(data, rep(1, length(data)))



#### dpd ####

##### b.dpd function #####
b.dpd<-function(x, tune){
  h0<-function(x, tune){((x^(1+tune) - x)/tune)}
  h1<-function(x, tune){sapply(x, h0, tune=tune)}
  h1(x, tune)
}

b.dash.dpd<-function(x, tune){
  h0<-function(x, tune){((1+tune)*(x^(tune)) - 1)/tune}
  h1<-function(x, tune){sapply(x, h0, tune=tune)}
  h1(x, tune)
}

##### optim approach #####
dpd.div.helper<-function(data, 
                         par, 
                         tune){
  
  beta<-par[-length(par)]
  sd<-par[length(par)]
  
  mean<-as.numeric(crossprod(data[-1], beta))
  
  sample<-b.dash.dpd(dnorm(data[1], 
                           mean, 
                           sd), 
                     tune=tune)
  
  pop.helper<-function(x){
    (b.dash.dpd(dnorm(x, 
                      mean, 
                      sd), 
                tune=tune)*dnorm(x, 
                                 mean, 
                                 sd) - b.dpd(dnorm(x,
                                                   mean, 
                                                   sd), 
                                             tune=tune))
  }
  pop<-integrate(pop.helper, -Inf, Inf)$value
  return(pop-sample)
}

dpd.div<-function(par, data, tune){
  mean(apply(data, 1, dpd.div.helper, par=par, tune=tune))
}


dpd.finder.unrest<-function(data, tune){
  constrOptim(c(mean(as.vector(data[,1])), sd(as.vector(data[,1]))), 
              grad=NULL,
              dpd.div, 
              data=data, 
              ui=rbind(c(0, 1)), 
              ci=c(0.01),
              tune=tune)$par
}




#### ewd ####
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


##### optim approach #####
ewd.div.helper<-function(data, 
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
  return((pop-sample))
}

ewd.div<-function(par, data, tune){
  mean(apply(data, 1, ewd.div.helper, par=par, tune=tune))
}

ewd.finder<-function(data, tune){
  constrOptim(c(mean(as.vector(data[,1])), sd(as.vector(data[,1]))), 
              grad=NULL,
              ewd.div, 
              data=data, 
              ui=rbind(c(0, 1)), 
              ci=c(0.01),
              tune=tune)$par
}

