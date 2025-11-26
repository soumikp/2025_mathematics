Adays <- c(7, 34, 42, 63, 64, 74, 83, 84, 91, 
           108, 112, 129, 133, 133, 139, 140, 140, 146, 
           149, 154, 157, 160, 160, 165, 173, 176, 185, 
           218, 225, 241, 248, 273, 277, 279, 297, 319, 
           405, 417, 420, 440, 523, 523, 583, 594, 
           1101, 1116, 1146, 1226, 1349, 1412, 1417)
Astatus <- rep(1,51)
Astatus[c(6,27,34,36,42,46,48,49,50)] <-0
a<-cbind(Adays, Astatus)
a<-kaplan.meier.mass(a)

Bdays <- c(37, 84, 92, 94, 
           110, 112, 119, 127, 130, 133, 140, 146, 155, 159, 
           169, 173, 179, 194, 195, 209, 249, 281, 319, 339, 
           432, 469, 519, 528, 547, 613, 633, 725, 759, 817, 
           1092, 1245, 1331, 1557,1642, 1771, 
           1776, 1897, 2023, 2146, 2297)
Bstatus <- rep(1,45)
Bstatus[c(15,28,29,30,33,35,36,37,39,40,42,43,44,45)] <- 0
b<-cbind(Bdays, Bstatus)
b<-kaplan.meier.mass(b)


plot(density(b[1:31], weights= b[36:66]/sum(b[36:66])),
     xlab="Lifetime",
     ylab="Density", 
     main="MDPD-estimated density for Weibull distribution.\n (Arm B)", 
     col=pp[2], 
     lty=1, 
     lwd=3,
     xlim=c(0, 2000), 
     ylim=c(0, 4e-3))
abline(h=0, v=0)
plot(function(x) dweibull(x, scale=343  , shape=1.31), 0, 2000, 
     col=pp[3], 
     lty=2, 
     lwd=3, 
     add=TRUE)
plot(function(x) dweibull(x, scale=925.45 , shape=0.76), 0, 2000, 
     col=pp[4], 
     lty=3, 
     lwd=3, 
     add=TRUE)
plot(function(x) (0.35*dweibull(x, scale=156, shape=4.08) +
                    0.65*dweibull(x, scale=1800, shape=0.9)) , 
     0, 
     2000, 
     col=pp[1], 
     lty=4, 
     lwd=3, 
     add=TRUE)
legend(x="topright", 
       legend=c("Kernel based", 
                "DPD 1", 
                "MLE", 
                "Two comp. MLE"), 
       lty=c(1,2,3,4), 
       lwd=3, 
       col=pp[c(2,3,4,1)], 
       bty="n", 
       y.intersp = 0.5)

