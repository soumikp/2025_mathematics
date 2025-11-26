#estimate finder: for normal

##### mle::normal #####
u.base<-function(x, theta){return(theta-x)}

u<-function(x, theta){return(sapply(x, u.base, theta=theta))}

f.base<-function(x, theta){return(dnorm(x, theta, 1))}

f<-function(x, theta){return(sapply(x, f.base, theta=1))}

mle.finder<-function(data){
  theta<-seq(-100, 100, 0.001)
  return(theta[which.min(abs(apply((u(data, theta)), 1, mean)))])
}

##### new::normal ####
new.finder.base<-function(data, theta, tune){
  
  samp<-mean(u(data, theta)*my.weight(data, k=tune))
  
  integral.helper<-function(x, theta, tune){return(u(x, theta)*my.weight(x, tune)*dnorm(x, theta, 1))}
  
  pop<-integrate(integral.helper, -700, 700, theta=theta, tune=tune)$value
  
  return(abs(samp - pop))
}

new.finder<-function(data, tune){
  theta<-seq(-100, 100, 0.01)
  obj.fn<-sapply(theta, new.finder.base, data=data, tune=tune)
  return(theta[which.min(obj.fn)])
}


##### some simulations ##### 
##true theta=5
##n chosen=100
results<-numeric(0)

#with 0% contamination
set.seed(1234)
data<-sample(c(rnorm(100, 5), rep(0, 0)))
results<-rbind(c(mle.finder(data),
                 new.finder(data, tune=0.25),
                 new.finder(data, tune=0.5),
                 new.finder(data, tune=0.75),
                 new.finder(data, tune=1)),
               results)


#with 5% contamination
set.seed(1234)
data<-sample(c(rnorm(95, 5), rep(0, 5)))
results<-rbind(results, c(mle.finder(data),
                          new.finder(data, tune=0.25),
                          new.finder(data, tune=0.5),
                          new.finder(data, tune=0.75),
                          new.finder(data, tune=1)))

#with 10% contamination
set.seed(1234)
data<-sample(c(rnorm(90, 5), rep(0, 10)))
results<-rbind(results, c(mle.finder(data),
                          new.finder(data, tune=0.25),
                          new.finder(data, tune=0.5),
                          new.finder(data, tune=0.75),
                          new.finder(data, tune=1)))

#with 15% contamination
set.seed(1234)
data<-sample(c(rnorm(85, 5), rep(0, 15)))
results<-rbind(results, c(mle.finder(data),
                          new.finder(data, tune=0.25),
                          new.finder(data, tune=0.5),
                          new.finder(data, tune=0.75),
                          new.finder(data, tune=1)))

#with 20% contamination
set.seed(1234)
data<-sample(c(rnorm(80, 5), rep(0, 20)))
results<-rbind(results, c(mle.finder(data),
                          new.finder(data, tune=0.25),
                          new.finder(data, tune=0.5),
                          new.finder(data, tune=0.75),
                          new.finder(data, tune=1)))

results<-data.frame(results)

rownames(results)<-c("0%","5%", "10%", "15%", "20%")
colnames(results)<-c("k=0", "k=0.25", "k=0.5", "k=0.75", "k=1")


plot(as.numeric(results[1,]), 
     rep(0,5), 
     xlim=c(min(results), max(results)), 
     ylim=c(-2, 23), 
     pch=20,
     xlab="Estimates", 
     ylab="Contamination", 
     main="Plot of estimates with various contamination levels \n and tuning values.")
#text(as.numeric(results[1,]), rep(0,5), labels=seq(0, 1, 0.25), pos=3)

points(as.numeric(results[2,]), rep(5,5), pch=20, col=rainbow(5)[1])
text(as.numeric(results[2,]), rep(5,5), labels=seq(0, 1, 0.25), pos=3)

points(as.numeric(results[3,]), rep(10,5), pch=20, col=rainbow(5)[2])
text(as.numeric(results[3,]), rep(10,5), labels=seq(0, 1, 0.25), pos=3)

points(as.numeric(results[4,]), rep(15,5), pch=20, col=rainbow(5)[3])
text(as.numeric(results[4,]), rep(15,5), labels=seq(0, 1, 0.25), pos=3)

points(as.numeric(results[5,]), rep(20,5), pch=20, col=rainbow(5)[4])
text(as.numeric(results[5,]), rep(20,5), labels=seq(0, 1, 0.25), pos=3)



