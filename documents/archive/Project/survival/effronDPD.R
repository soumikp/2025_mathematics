

##### NLM approach #####
dpd.div.helper<-function(par, 
                         data,
                         tune){
  
  shape=par[2]
  scale=par[1]
  
  data<-cbind(data[1:(length(data)/2)], 
              data[(length(data)/2 + 1):(length(data))])
  
  
  comp1<-sum(b.dash.dpd(dweibull(data[,1], shape=shape, scale=scale), tune=tune)*
               data[,2])
  
  comp2.helper<-function(x, shape, scale, tune){
    b.dash.dpd(dweibull(x, 
                        shape=shape, 
                        scale=scale), 
               tune=tune)*
      dweibull(x, 
               shape=shape, 
               scale=scale) - b.dpd(dweibull(x, 
                                             shape=shape, 
                                             scale=scale), 
                                    tune=tune)
  }
  comp2<-integrate(comp2.helper, 0.01, Inf, shape=shape, scale=scale, tune=tune)$value
  return(abs(comp2 - comp1))
}

dpd.div<-function(data, tune){
  nlm(f=dpd.div.helper, 
      p=c(400, 0.95),
              data=data, 
              tune=tune)$estimate
}

ewd.div.helper<-function(par, 
                         data,
                         tune){
  
  shape=par[2]
  scale=par[1]
  
  data<-cbind(data[1:(length(data)/2)], 
              data[(length(data)/2 + 1):(length(data))])
  
  
  comp1<-sum(b.dash.ewd(dweibull(data[,1], shape=shape, scale=scale), tune=tune)*
               data[,2])
  
  comp2.helper<-function(x){
    b.dash.ewd(dweibull(x, 
                        shape=par[2], 
                        scale=par[1]), 
               tune=tune)*
      dweibull(x, 
               shape=par[2], 
               scale=par[1]) - b.ewd(dweibull(x, 
                                              shape=par[2], 
                                              scale=par[1]), 
                                    tune=tune)
  }
  comp2<-integrate(comp2.helper, 0, Inf)$value
  return(abs(comp2 - comp1))
}

ewd.div<-function(data, tune){
  constrOptim(theta=c(404.8046875, 2.590625),
              f=ewd.div.helper, 
              grad=NULL, 
              ui=rbind(c(1,0), c(0, 1)), 
              ci=c(100, 0.1), 
             data=data, 
             tune=tune)$par
}