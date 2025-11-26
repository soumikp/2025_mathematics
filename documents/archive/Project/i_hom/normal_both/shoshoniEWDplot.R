data<-c(0.553, 0.570, 0.576, 0.601, 0.606, 0.606, 0.609, 0.611, 0.615, 0.628,
        0.654, 0.662, 0.668, 0.670, 0.672, 0.690, 0.693, 0.749, 0.844, 0.933)

pp<-sample(wesanderson::wes_palette("Darjeeling1", 5, "continuous"))

data<-cbind(data, rep(1, length(data)))

plot(density(data[,1]),
     lty=1, 
     lwd=3, 
     xlab="x", 
     ylim=c(0, dnorm(mean(data[,1]), mean(data[,1]), sd(data[,1]))+5),
     main="")



#MLE
f<-function(x){
  dnorm(x, 
        mean(data[,1]), 
        sd(data[,1]))
}
curve(f, 
      from=min(data[,1])-0.07, 
      to=1, 
      add=TRUE, 
      col=pp[1],
      lwd=3, 
      lty=2)

# #dpd 0.05
# op<-dpd.finder(data, 0.05)
# f<-function(x){
#   dnorm(x, 
#         op[1], 
#         op[2])
# }
# curve(f, 
#       from=min(data[,1])-0.07, 
#       to=1, 
#       add=TRUE, 
#       col=pp[2],
#       lwd=3, 
#       lty=3)

# #ewd 0.02
# op<-ewd.finder(data, 0.02)
# f<-function(x){
#   dnorm(x, 
#         op[1], 
#         op[2])
# }
# curve(f, 
#       from=min(data[,1])-0.07, 
#       to=1, 
#       add=TRUE, 
#       col=pp[2],
#       lwd=3, 
#       lty=3)

#ewd 0.07
op<-ewd.finder(data, 0.07)
f<-function(x){
  dnorm(x, 
        op[1], 
        op[2])
}
curve(f, 
      from=min(data[,1])-0.07, 
      to=1, 
      add=TRUE, 
      col=pp[2],
      lwd=4, 
      lty=4)

#ewd 8
op<-ewd.finder(data, 8)
f<-function(x){
  dnorm(x, 
        op[1], 
        op[2])
}
curve(f, 
      from=min(data[,1])-0.07, 
      to=1, 
      add=TRUE, 
      col=pp[3],
      lwd=3, 
      lty=4)

# #dpd 0.75
# op<-dpd.finder(data, 0.75)
# f<-function(x){
#   dnorm(x, 
#         op[1], 
#         op[2])
# }
# curve(f, 
#       from=min(data[,1])-0.07, 
#       to=1, 
#       add=TRUE, 
#       col=pp[4],
#       lwd=3, 
#       lty=6)

#l2
op<-dpd.finder(data, 1)
f<-function(x){
  dnorm(x, 
        op[1], 
        op[2])
}
curve(f, 
      from=min(data[,1])-0.07, 
      to=1, 
      add=TRUE, 
      col=pp[4],
      lwd=3, 
      lty=5)

#MLE+D
op<-c(mean(data[data[,1]<=0.75,1]), 
      sd(data[data[,1]<=0.75,1]))
f<-function(x){
  dnorm(x, 
        op[1], 
        op[2])
}
curve(f, 
      from=min(data[,1])-0.07, 
      to=1, 
      add=TRUE, 
      col=pp[5],
      lwd=3, 
      lty=5)

points(y=rep(0, length(data[,1])), x=data[,1], pch=20)


legend(x="topright", 
       legend=c("Kernel-based", 
                "MLE",
                "EWD 0.07",
                "EWD 8.00",
                "L2",
                "MLE+D"), 
       col=c("BLACK", pp[1], pp[2], pp[3], pp[4], pp[5]), 
       lty=c(1:6), 
       lwd=3, 
       bty="n", 
       cex=1, 
       y.intersp = 0.5)
