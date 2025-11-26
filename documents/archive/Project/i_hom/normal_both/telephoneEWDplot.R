plot(density(data[,1]), 
     lty=1, 
     lwd=3, 
     xlab="x", 
     ylim
     main="Density plotted by using kernel as well as MEWDE method.")


f<-function(x){
  dnorm(x, 
        40.35714, 
        323.08456)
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
      col=pp[5], 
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
      col=pp[4], 
      lwd=3, 
      lty=5)

f<-function(x){
  dnorm(x, 
        119.4615, 
        134.8212)
}
curve(f, 
      from=-1000, 
      to=500, 
      add=TRUE, 
      col=pp[3], 
      lwd=2, 
      lty=6)

points(data, y=rep(0, length(data)), pch=20, col="BLACK", cex=2)
legend(x="topleft", 
       legend=c("Kernel-based", 
                "MLE",
                "EWD 0.05",
                "EWD 0.10",
                "EWD 0.25",
                "MLE+D"), 
       col=c("BLACK", pp[1], pp[2], pp[5], pp[4], pp[3]), 
       lty=c(1:6), 
       lwd=3, 
       bty="n", 
       cex=1, 
       y.intersp = 0.1)



