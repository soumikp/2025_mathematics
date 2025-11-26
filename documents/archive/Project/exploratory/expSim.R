#estimate finder: for exponential

##### weight functions #####
mle.weight.base<-function(x){
  return(1) 
}
mle.weight<-function(x){
  return(sapply(x, mle.weight.base))
}

#tuning parameter
my.weight.base<-function(x, k){
  1-exp(-x/k)
}
my.weight<-function(x, k){
  return(sapply(x, my.weight.base, k=k))
}

x<-seq(0, 10, 0.001)
y<-sapply(x, my.weight, k=1)
plot(x, y, type="l", col=rainbow(5)[5], lty=2, lwd=2, xlim=c(0, 8))
x<-seq(0, 10, 0.001)
y<-sapply(x, my.weight, k=1/2)
points(x, y, type="l", col=rainbow(4)[1], lty=3, lwd=2)
x<-seq(0, 10, 0.001)
y<-sapply(x, my.weight, k=1/3)
points(x, y, type="l", col=rainbow(4)[2], lty=4, lwd=2)
x<-seq(0, 10, 0.001)
y<-sapply(x, my.weight, k=1/4)
points(x, y, type="l", col=rainbow(4)[4], lty=5, lwd=2)
x<-seq(0, 10, 0.001)
y<-sapply(x, mle.weight)
points(x, y, type="l", col="black", lty=6, lwd=2)

abline(h=0, v=0)

##### mle::exponential #####
u.base<-function(x, theta){return((x-theta)/(theta^2))}

u<-function(x, theta){return(sapply(x, u.base, theta=theta))}

f.base<-function(x, theta){return(dexp(x, rate=1/theta))}

f<-function(x, theta){return(sapply(x, f.base, theta=theta))}

mle.finder<-function(data){
  theta<-seq(0.01, 100, 0.001)
  return(theta[which.min(abs(apply((u(data, theta)), 1, mean)))])
}

mean(replicate(100, mean(sample(c(rexp(100, 1/5), rep(10,  0))))))
mean(replicate(100, mean(sample(c(rexp(95,  1/5), rep(10,  5))))))
mean(replicate(100, mean(sample(c(rexp(90,  1/5), rep(10, 10))))))
mean(replicate(100, mean(sample(c(rexp(85,  1/5), rep(10, 15))))))
mean(replicate(100, mean(sample(c(rexp(80,  1/5), rep(10, 20))))))


##### new::normal ####
new.finder.base<-function(data, theta, tune){
  
  samp<-mean(u(data, theta)*my.weight(data, k=tune))
  
  integral.helper<-function(x, theta, tune){return(u(x, theta)*my.weight(x, tune)*dexp(x, rate=1/theta))}
  
  pop<-integrate(integral.helper, 0.01, 1000, theta=theta, tune=tune)$value
  
  return(abs(samp - pop))
}

new.finder<-function(data, tune){
  theta<-seq(0.01, 50, 0.01)
  obj.fn<-sapply(theta, new.finder.base, data=data, tune=tune)
  return(theta[which.min(obj.fn)])
}


##### some simulations ##### 
##true theta=5
##contaminant at 10
##n chosen=100
results<-numeric(0)

#with 0% contamination

#data<-sample(c(rexp(100, 1/5), rep(50, 0)))
# results<-rbind(results, c(mle.finder(data),
#                           new.finder(data, tune=0.25),
#                           new.finder(data, tune=0.5),
#                           new.finder(data, tune=0.75),
#                           new.finder(data, tune=1)))

data<-sample(c(rexp(95, 1/5), rep(10, 5)))


get.estimates.base<-function(data){
  return(c(mle.finder(data),
           new.finder(data, tune=1/4),
           new.finder(data, tune=1/3),
           new.finder(data, tune=1/2),
           new.finder(data, tune=1)))
}


get.estimates<-function(cont){
  niter=10
  set.seed(1234)
  data<-t(replicate(niter, sample(c(rexp(90, 1/5), rep(50, 10)))))
  op<-t(apply(data, 1, get.estimates.base))
  return(apply(op, 2, mean))
}


obs<-
str(obs)

#with 5% contamination
set.seed(1234)
data<-sample(c(rexp(95, 1/5), rep(50, 5)))
results<-rbind(results, c(mle.finder(data),
                          new.finder(data, tune=0.25),
                          new.finder(data, tune=0.5),
                          new.finder(data, tune=0.75),
                          new.finder(data, tune=1)))

#with 10% contamination
set.seed(1234)
data<-sample(c(rexp(90, 1/5), rep(50, 10)))
results<-rbind(results, c(mle.finder(data),
                          new.finder(data, tune=0.25),
                          new.finder(data, tune=0.5),
                          new.finder(data, tune=0.75),
                          new.finder(data, tune=1)))

#with 15% contamination
set.seed(1234)
data<-sample(c(rexp(85, 1/5), rep(50, 15)))
results<-rbind(results, c(mle.finder(data),
                          new.finder(data, tune=0.25),
                          new.finder(data, tune=0.5),
                          new.finder(data, tune=0.75),
                          new.finder(data, tune=1)))

#with 20% contamination
set.seed(1234)
data<-sample(c(rexp(80, 1/5), rep(50, 20)))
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
text(as.numeric(results[1,]), rep(0,5), labels=seq(0, 1, 0.25), pos=3, cex=0.75)

points(as.numeric(results[2,]), rep(5,5), pch=20, col=rainbow(5)[1])
text(as.numeric(results[2,]), rep(5,5), labels=seq(0, 1, 0.25), pos=3, cex=0.75)

points(as.numeric(results[3,]), rep(10,5), pch=20, col=rainbow(5)[2])
text(as.numeric(results[3,]), rep(10,5), labels=seq(0, 1, 0.25), pos=3, cex=0.75)

points(as.numeric(results[4,]), rep(15,5), pch=20, col=rainbow(5)[3])
text(as.numeric(results[4,]), rep(15,5), labels=seq(0, 1, 0.25), pos=3, cex=0.75)

points(as.numeric(results[5,]), rep(20,5), pch=20, col=rainbow(5)[4])
text(as.numeric(results[5,]), rep(20,5), labels=seq(0, 1, 0.25), pos=3, cex=0.75)

abline(v=5, lty=3)


