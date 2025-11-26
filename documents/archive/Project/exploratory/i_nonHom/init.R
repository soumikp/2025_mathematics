setwd("C:/Users/purka/Desktop/Semester 4/Project/exploratory/regression")
data<-read.csv("data.csv", header=FALSE)[,c(3,2)]
data<-cbind(data[,1], rep(1, nrow(data)), data[,2])


##### multiroot approach #####

dpd.weight.base<-function(x, tune){
  return(x^tune)
}
dpd.weight<-function(x, tune){
  return(sapply(x, dpd.weight.base, tune=tune))
}

dpd.est.eqn<-function(par, data, tune){
  
  beta<-par[1:2]
  s2<-par[3]
  
  c0<-mean((data[,1] - data[,2]*beta[1] - data[,3]*beta[2])*
            exp(-tune*((data[,1] - data[,2]*beta[1] - data[,3]*beta[2])^2)/(2*(s2^2)))*
            data[,2])
  
  c1<-mean((data[,1] - data[,2]*beta[1] - data[,3]*beta[2])*
            exp(-tune*((data[,1] - data[,2]*beta[1] - data[,3]*beta[2])^2)/(2*(s2^2)))*
            data[,3])
  
  c2<- (-mean((1-(((data[,1] - data[,2]*beta[1] - data[,3]*beta[2])^2)/(s2^2)))*
               exp(-tune*((data[,1] - data[,2]*beta[1] - data[,3]*beta[2])^2)/(2*(s2^2)))) + tune/((1+tune)^1.5))
  
  return(c(c0, c1, c2))
}

##### optim approach #####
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





##### comparing outputs #####
##change value of tune here. 
tune=0.5
starter<-ifelse(constrOptim(start[1,], 
                  grad=NULL,
                  dpd.div, 
                  data=data, 
                  ui=rbind(c(0,0,1)), 
                  ci=c(0),
                  tune=tune)$value < constrOptim(start[2,], 
                                                 grad=NULL,
                                                 dpd.div, 
                                                 data=data, 
                                                 ui=rbind(c(0,0,1)), 
                                                 ci=c(0),
                                                 tune=tune)$value, 1, 2) 
round(constrOptim(start[starter,], 
                   grad=NULL,
                   dpd.div, 
                   data=data, 
                   ui=rbind(c(0,0,1)), 
                   ci=c(0),
                   tune=tune)$par, 3)