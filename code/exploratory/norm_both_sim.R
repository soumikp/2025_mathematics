model.ewd <- function(x, data, tune){
  #first score equation
  c1.samp<-mean(((data-x[1])/(x[2]^2))*ewd.weight(dnorm(data, x[1], x[2]), tune=tune))
  c1.pop.help<-function(t){
    ((t-x[1])/(x[2]^2))*
      ewd.weight(dnorm(t, x[1], x[2]), tune=tune)*
      dnorm(t, x[1], x[2])
  }
  c1.pop<-integrate(c1.pop.help, -Inf, Inf)$value
  c1<-c1.samp#-c1.pop
  
  #second score equation
  
 
  c2.samp<- mean((((data-x[1])^2 - x[2]^2)/(x[2]^3))*ewd.weight(dnorm(data, x[1], x[2]), tune=tune))
  c2.pop.help<-function(t){
    (((t-x[1])^2 - x[2]^2)/(x[2]^3))*
      ewd.weight(dnorm(t, x[1], x[2]), tune=tune)*
      dnorm(t, x[1], x[2])
  }
  c2.pop<-integrate(c2.pop.help, -Inf, Inf)$value
  c2<-c2.samp-c2.pop
  return(c(c1, c2))
}


model.dpd <- function(x, data, tune){
  #first score equation
  c1.samp<-mean(((data-x[1])/(x[2]^2))*dpd.weight(dnorm(data, x[1], x[2]), tune=tune))
  c1.pop.help<-function(t){
    ((t-x[1])/(x[2]^2))*
      dpd.weight(dnorm(t, x[1], x[2]), tune=tune)*
      dnorm(t, x[1], x[2])
  }
  c1.pop<-integrate(c1.pop.help, -Inf, Inf)$value
  c1<-c1.samp#-c1.pop
  
  #second score equation
  
  
  c2.samp<- mean((((data-x[1])^2 - x[2]^2)/(x[2]^3))*(dnorm(data, x[1], x[2])^tune))
  c2.pop.help<-function(t){
    (((t-x[1])^2 - x[2]^2)/(x[2]^3))*
      (dnorm(data, x[1], x[2])^tune)*
      dnorm(t, x[1], x[2])
  }
  c2.pop<-integrate(c2.pop.help, -Inf, Inf)$value
  c2<-c2.samp-c2.pop
  return(c(c1, c2))
}

#model(c(10, 3), data, 1)


estim.ewd<-function(data, tune){
  return(rootSolve::multiroot(f = model.ewd, 
                              start = c(mean(data), sd(data)),
                              data = data,
                              tune=tune, 
                              rtol=1e-6, 
                              atol=1e-6, 
                              ctol=1e-6)$root)
}

estim.dpd<-function(data, tune){
  return(rootSolve::multiroot(f = model.dpd, 
                              start = c(mean(data), sd(data)),
                              data = data,
                              tune=tune, 
                              rtol=1e-6, 
                              atol=1e-6, 
                              ctol=1e-6)$root)
}

data<-t(replicate(1000, sample(c(rnorm(80, 10, 3), rnorm(20, 5, 2)))))

tune=4

ewd.op<-apply(data, 1, estim.ewd, tune=tune)
apply(ewd.op, 1, summary)

dpd.op<-apply(data, 1, estim.dpd, tune=dpd.ewd.link(tune))
apply(dpd.op, 1, summary)

mean((ewd.op[1,]-10)^2)
mean((dpd.op[1,]-10)^2)

mean((ewd.op[2,]-3)^2)
mean((dpd.op[2,]-3)^2)
