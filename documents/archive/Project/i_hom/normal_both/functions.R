##### b.dpd function #####
b.dpd<-function(x, tune){
  h0<-function(x, tune){((x^(1+tune) - x)/tune)}
  h1<-function(x, tune){sapply(x, h0, tune=tune)}
  h1(x, tune)
}

b.dash.dpd<-function(x, tune){
  h0<-function(x, tune){(((1+tune)*(x^(tune)) - 1)/tune)}
  h1<-function(x, tune){sapply(x, h0, tune=tune)}
  h1(x, tune)
}
##### optim approach #####
dpd.div.base<-function(par,
                       data,
                       tune){
  
  mu<-par[1]
  sigma<-par[2]
  
  sample<-mean(b.dash.dpd(dnorm(data, 
                           mu, 
                           sigma), 
                     tune=tune))
  
  pop.helper<-function(x){
    (b.dash.dpd(dnorm(x, 
                      mu, 
                      sigma), 
                tune=tune)*dnorm(x, 
                                 mu, 
                                 sigma) - b.dpd(dnorm(x,
                                                   mu, 
                                                   sigma), 
                                             tune=tune))
  }
  pop<-integrate(pop.helper, -Inf, Inf)$value
  return(abs(pop-sample))
}

dpd.finder<-function(data, tune){
  return(optim(par=c(140, 140),
                     fn=dpd.div.base, 
                     data=data, 
                     tune=tune, 
               control=list(trace=TRUE))$minimum)
}

