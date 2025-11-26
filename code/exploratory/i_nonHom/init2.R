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

b0.ewd<-function(x, tune){
  h0<-function(x, tune){pexp(x, rate=1/tune)}
  h1<-function(x, tune){sapply(x, h0, tune=tune)}
  h2<-function(x, tune){integrate(h1, 0, x, tune=tune)$value}
  h3<-function(x, tune){sapply(x, h2, tune=tune)}
  h4<-function(x, tune){integrate(h3, 0, x, tune=tune)$value}
  h5<-function(x, tune){sapply(x, h4, tune=tune)}
  h5(x, tune)
}

b.dash.ewd<-function(x, tune){
  h0<-function(x, tune){pexp(x, rate=1/tune)}
  h1<-function(x, tune){sapply(x, h0, tune=tune)}
  h2<-function(x, tune){integrate(h1, 0, x, tune=tune)$value}
  h3<-function(x, tune){sapply(x, h2, tune=tune)}
  h3(x, tune)
}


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
  return(pop-sample)
}

ewd.div<-function(par, data, tune){
  mean(apply(data, 1, ewd.div.helper, par=par, tune=tune))
}


constrOptim(c(6, 0.5, 0.6), 
            grad=NULL,
            dpd.div, 
            data=data, 
            ui=rbind(c(0,0,1)), 
            ci=c(0),
            tune=0.05)$par

# x<-seq(0, 5, 0.01)
# 
# y1<-sapply(x, b.ewd, tune=1)
# y2<-sapply(x, b.ewd, tune=0.8)
# y3<-sapply(x, b.ewd, tune=0.6)
# y4<-sapply(x, b.ewd, tune=0.4)
# y5<-sapply(x, b.ewd, tune=0.2)
# y6<-sapply(x, b.ewd, tune=0.0001)
# 
# 
# 
# plot(x, y6, type="l",col=rainbow(5)[5])
# points(x, y2, type="l", col=rainbow(5)[1])
# points(x, y3, type="l", col=rainbow(5)[2])
# points(x, y4, type="l", col=rainbow(5)[3])
# points(x, y5, type="l", col=rainbow(5)[4])
# points(x, y1, type="l")

