#no tuning parameter
mle.weight.base<-function(x){
 return(1) 
}
mle.weight<-function(x){
  return(sapply(x, mle.weight.base))
}

#tuning parameter
a=0.5
dpd.weight.base<-function(x){
  return(x^a)
}
dpd.weight<-function(x){
  return(sapply(x, dpd.weight.base))
}

#tuning parameter
k=1
my.weight.base<-function(x){
  1-exp(-x/k)
}
my.weight<-function(x){
  return(sapply(x, my.weight.base))
}

k=2
plot(my.weight, 0, 10,ylim=c(0, 1.2), col=rainbow(10)[1], lty=2, lwd=2, ylab="weight functions", main="Plot of various weight functions")
k=1
plot(my.weight, 0, 10, add=TRUE, col=rainbow(10)[2], lty=3, lwd=2)
k=0.5
plot(my.weight, 0, 10, add=TRUE, col=rainbow(10)[3], lty=4, lwd=2)
k=0.25
plot(my.weight, 0, 10, add=TRUE, col=rainbow(10)[4], lty=5, lwd=2)
k=0.125
plot(my.weight, 0, 10, add=TRUE, col=rainbow(10)[5], lty=6, lwd=2)
plot(mle.weight, 0, 10, add = TRUE, lwd=2)

a=1
plot(dpd.weight, 0, 10,ylim=c(0, 1.2), col=rainbow(10)[6], lty=2, lwd=2, ylab="weight functions", main="Plot of various weight functions")
a=0.5
plot(dpd.weight, 0, 10, add=TRUE, col=rainbow(10)[7], lty=3, lwd=2)
a=0.25
plot(dpd.weight, 0, 10, add=TRUE, col=rainbow(10)[8], lty=3, lwd=2)
a=0.125
plot(dpd.weight, 0, 10, add=TRUE, col=rainbow(10)[9], lty=3, lwd=2)

plot(mle.weight, 0, 10, add = TRUE, lwd=2)





