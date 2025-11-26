data<-c(-988,-135, -78, 3 ,59, 83, 93, 110, 189 ,197 ,204, 229, 289, 310)
data<-cbind(data, rep(1, length(data)))
plot(density(data[,1]), 
     lty=1, 
     lwd=3, 
     xlab="x", 
     ylim=c(0, dnorm(0, 0, 134.8212)+0.00005),
     main="Density plotted by using kernel as well as MEWDE method.")


f<-function(x){
  dnorm(x, 
        ewd.results[1,1], 
        ewd.results[1,2])
}
curve(f, 
      from=-1000, 
      to=500, 
      add=TRUE, 
      col=pp[1], 
      lwd=3, 
      lty=2)

f<-function(x){
  dnorm(x, 
        ewd.results[2,1], 
        ewd.results[2,2])
}
curve(f, 
      from=-1000, 
      to=500, 
      add=TRUE, 
      col=pp[2], 
      lwd=3, 
      lty=3)

f<-function(x){
  dnorm(x, 
        ewd.results[3,1], 
        ewd.results[3,2])
}
curve(f, 
      from=-1000, 
      to=500, 
      add=TRUE, 
      col=pp[3], 
      lwd=3, 
      lty=4)

f<-function(x){
  dnorm(x, 
        ewd.results[4,1], 
        ewd.results[4,2])
}
curve(f, 
      from=-1000, 
      to=500, 
      add=TRUE, 
      col=pp[5], 
      lwd=3, 
      lty=5)

f<-function(x){
  dnorm(x, 
        mean(data[,1]), 
        sd(data[,1]))
}
curve(f, 
      from=-1000, 
      to=500, 
      add=TRUE, 
      col=pp[4], 
      lwd=3, 
      lty=6)

points(data, y=rep(0, length(data)), pch=20, col="BLACK", cex=2)
legend(x="topleft", 
       legend=c("Kernel-based", 
                "MLE+D",
                "EWD 0.001",
                "EWD 0.005",
                "EWD 0.016",
                "MLE"), 
       col=c("BLACK", pp[1], pp[2], pp[3], pp[5], pp[4]), 
       lty=c(1:6), 
       lwd=3, 
       bty="n", 
       cex=1, 
       y.intersp = 0.5)



