#estimate finder: for normal

##### weight functions #####
mle.weight.base<-function(x){
  return(1) 
}
mle.weight<-function(x){
  return(sapply(x, mle.weight.base))
}

ewd.weight.base<-function(x, tune){
  1-exp(-x/tune)
}
ewd.weight<-function(x, tune){
  return(sapply(x, my.weight.base, tune=tune))
}


##### mle::normal #####
u.base<-function(x, theta){return(theta-x)}

u<-function(x, theta){return(sapply(x, u.base, theta=theta))}

f.base<-function(x, theta){return(dnorm(x, theta, 1))}

f<-function(x, theta){return(sapply(x, f.base, theta=theta))}

mle.finder<-function(data){
  return(mean(data))
}

##### new::normal ####
new.finder.base<-function(theta, data, tune){
  
  samp<-mean(u(data, theta)*my.weight(data, tune=tune))
  
  integral.helper<-function(x, theta, tune){return(u(x, theta)*my.weight(dnorm(x, theta, 1), tune)*dnorm(x, theta, 1))}
  
  pop<-integrate(integral.helper, -Inf, Inf, theta=theta, tune=tune)$value
  
  return(abs(samp - pop))
}

new.finder<-function(data, tune){
  return(optim( c(0) ,new.finder.base, method="Brent", lower=-1e+08, upper=1e+08, data=data, tune=tune)$par)
}

estimates<-function(data){
  return(c(new.finder(data, tune=10),
           new.finder(data, tune=5),
           new.finder(data, tune=2), 
           new.finder(data, tune=1),
           new.finder(data, tune=0.1), 
           mle.finder(data)))
}


####contamination level: alpha
####dataset size: n
####number of datasets: r

#contamination: 0%
alpha=0
n=100
r=100
data<-t(replicate(r, sample(c(rnorm(n*(1-alpha), 10, 1), rep(0, n*alpha)))))
est<-t(apply(data, 1, estimates))
est.means<-apply(est, 2, mean)
est.sd<-apply(est, 2, sd)

est.means
est.sd

#contamination: 10%
alpha=0.10
n=100
r=100
data<-t(replicate(r, sample(c(rnorm(n*(1-alpha), 10, 1), rep(0, n*alpha)))))
est<-t(apply(data, 1, estimates))
est.means<-apply(est, 2, mean)
est.sd<-apply(est, 2, sd)

est.means
est.sd

#contamination: 20%
alpha=0.20
n=100
r=100
data<-t(replicate(r, sample(c(rnorm(n*(1-alpha), 3, 1), rep(0, n*alpha)))))
est<-t(apply(data, 1, estimates))
est.means<-apply(est, 2, mean)
est.sd<-apply(est, 2, sd)

est.means
est.sd





# 
# 
# 
# 
# 
# ##### some simulations ##### 
# ##true theta=5
# ##n chosen=100
# results<-numeric(0)
# 
# #with 0% contamination
# set.seed(1234)
# data<-sample(c(rnorm(100, 5), rep(0, 0)))
# results<-rbind(c(mle.finder(data),
#                  new.finder(data, tune=2),
#                  new.finder(data, tune=1),
#                  new.finder(data, tune=0.5), 
#                  new.finder(data, tune=0.25),
#                  new.finder(data, tune=0.125)),
#                results)
# 
# 
# #with 5% contamination
# set.seed(1234)
# data<-sample(c(rnorm(95, 5), rep(0, 5)))
# results<-rbind(results, c(mle.finder(data),
#                           new.finder(data, tune=0.25),
#                           new.finder(data, tune=0.5),
#                           new.finder(data, tune=0.75),
#                           new.finder(data, tune=1)))
# 
# #with 10% contamination
# set.seed(1234)
# data<-sample(c(rnorm(90, 5), rep(15, 10)))
# results<-rbind(results, c(mle.finder(data),
#                           new.finder(data, tune=0.1),
#                           new.finder(data, tune=0.5),
#                           new.finder(data, tune=0.9),
#                           new.finder(data, tune=1)))
# beepr::beep()
# 
# #with 15% contamination
# set.seed(1234)
# data<-sample(c(rnorm(85, 5), rep(0, 15)))
# results<-rbind(results, c(mle.finder(data),
#                           new.finder(data, tune=0.25),
#                           new.finder(data, tune=0.5),
#                           new.finder(data, tune=0.75),
#                           new.finder(data, tune=1)))
# 
# #with 20% contamination
# set.seed(1234)
# data<-sample(c(rnorm(80, 5), rep(3, 20)))
# # results<-rbind(results, c(mle.finder(data),
# #                           new.finder(data, tune=1/2),
# #                           new.finder(data, tune=1/3),
# #                           new.finder(data, tune=1/4),
# #                           new.finder(data, tune=1)))
# c(mle.finder(data),
#   new.finder(data, tune=0.05),
#   new.finder(data, tune=0.2),
#   new.finder(data, tune=0.5),
#   new.finder(data, tune=1))
# beepr::beep()
# results<-data.frame(results)
# 
# rownames(results)<-c("0%","5%", "10%", "15%", "20%")
# colnames(results)<-c("k=0", "k=0.25", "k=0.5", "k=0.75", "k=1")
# 
# 
# plot(as.numeric(results[1,]), 
#      rep(0,5), 
#      xlim=c(min(results), max(results)), 
#      ylim=c(-2, 23), 
#      pch=20,
#      xlab="Estimates", 
#      ylab="Contamination", 
#      main="Plot of estimates with various contamination levels \n and tuning values.")
# #text(as.numeric(results[1,]), rep(0,5), labels=seq(0, 1, 0.25), pos=3)
# 
# points(as.numeric(results[2,]), rep(5,5), pch=20, col=rainbow(5)[1])
# text(as.numeric(results[2,]), rep(5,5), labels=seq(0, 1, 0.25), pos=3)
# 
# points(as.numeric(results[3,]), rep(10,5), pch=20, col=rainbow(5)[2])
# text(as.numeric(results[3,]), rep(10,5), labels=seq(0, 1, 0.25), pos=3)
# 
# points(as.numeric(results[4,]), rep(15,5), pch=20, col=rainbow(5)[3])
# text(as.numeric(results[4,]), rep(15,5), labels=seq(0, 1, 0.25), pos=3)
# 
# points(as.numeric(results[5,]), rep(20,5), pch=20, col=rainbow(5)[4])
# text(as.numeric(results[5,]), rep(20,5), labels=seq(0, 1, 0.25), pos=3)
# 
# 
# 
# 
# abline(v=5, lty=3)
