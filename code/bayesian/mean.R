mean.estim<-function(data, tune){
  theta<-rnorm(20000, mean(data), sd(data))
  
  p<-function(theta, data, tune){
    sum(exp(((theta-data)^2)*(-tune/2)))/(tune*((sqrt(2*pi))^tune))
  }
  q<-function(theta, data, tune){
    dnorm(theta, mean(data), sd(data))
  }
  w<-function(theta, data, tune){
    p(theta, data, tune)/q(theta, data, tune)
  }
  
  weights<-sapply(theta, w, data=data, tune=tune)
  return(sum(weights*theta)/sum(weights))
}

data<-t(replicate(200, rnorm(20, 5, 1)))
op<-apply(data, 1, mean.estim, tune=0.1)
