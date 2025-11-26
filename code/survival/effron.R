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


#### helper function ####
risk.set<-function(val, data){
  return(sum(data>=val))
}
u.base<-function(x, theta){return(c((theta[2]/theta[1])*(1 + (x/theta[1])^theta[2]), 
                                    1/theta[2] + 
                                      log(x/theta[1]) - 
                                      theta[2]*((x/theta[1])^(theta[2]-1))))}
u<-function(x, theta){return(sapply(x, u.base, theta=theta))}

kaplan.meier.mass<-function(data){
  y<-data[1:(length(data)/2)]
  d<-data[((length(data)/2)+1):length(data)]
  x<-unique(sort(y[d==1])) #only look at observed distinct failures.
  del<-as.numeric(table(y[d==1])) #number of deaths at each bserved failure time. 
  n<-sapply(x, risk.set, data=y) #find risk set size at each observed failure time.
  s<-c(1, cumprod((1-del/n))) #KME as product limit estimator.
  op<-cbind(c(0, x), 1-s)
  op<-cbind(op[-1, 1], op[-1, 2] - op[-nrow(op) ,2])
  add.t<-sort(y[(!y %in% x) & y>max(x)])
  add.s<-rep((1-sum(op[,2]))/length(add.t), times=length(add.t))
  return(c(op[,1],add.t, op[,2], add.s))
}
censoring.fn<-function(times){
  obs.times<-times[1:(length(times)/2)]
  cens.times<-times[(length(times)/2 + 1):length(times)]
  
  d = (0.5 * (1 - sign(obs.times - cens.times)))
  y = cens.times * (1 - d) + obs.times * d
  return(c(y,d))
}



#### estimator function ####
ewd.finder.base<-function(theta, data, tune){
  
  data<-cbind(data[1:(length(data)/2)], 
              data[(length(data)/2 + 1):(length(data))])
  
  samp<-apply(u(data[,1], theta)*ewd.weight(dweibull(data[,1], 
                                                     scale=theta[1], 
                                                     shape=theta[2]), 
                                            tune=tune)*data[,2], 
              1, 
              sum)
  pop.helper.1<-function(x, theta, tune){
    u(x, theta)[1,]*ewd.weight(dweibull(x, 
                                        scale=theta[1], 
                                        shape=theta[2]), 
                               tune=tune)*dweibull(x, 
                                                   scale=theta[1], 
                                                   shape=theta[2])
  }
  pop.helper.2<-function(x, theta, tune){
    u(x, theta)[2,]*ewd.weight(dweibull(x, 
                                        scale=theta[1], 
                                        shape=theta[2]), 
                               tune=tune)*dweibull(x, 
                                                   scale=theta[1], 
                                                   shape=theta[2])
  }
  pop<-c(integrate(pop.helper.1, 0, Inf, theta=theta, tune=tune)$value,
         integrate(pop.helper.2, 0, Inf, theta=theta, tune=tune)$value)
  return((samp-pop))
}

ewd.finder<-function(data, tune){
  rootSolve::multiroot(ewd.finder.base, 
                       c(399.24, 0.91), 
                       data=data, 
                       tune=tune)$root
}
