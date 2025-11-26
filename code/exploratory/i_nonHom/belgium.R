#### Belgium telephone data
data<-cbind(MASS::phones$calls/10, rep(1, 24), MASS::phones$year)
data<-data.frame(data)

y<-data[,1]
x<-data[,3]

plot(x, y, pch=20, xlab="Year", ylab="Calls (in 10 million)", 
     main="Belgium Telephone Call data: data-points \n and fitted DPD regression lines.")
abline(a=-26.01, b=0.50, lty=1, lwd=3) #LS
#abline(a=-25.53, b=0.50, lty=2, col=pp[1], lwd=3) #DPD 0.05
abline(a=-24.94, b=0.48, lty=3, col=pp[2], lwd=3) #DPD 0.1
abline(a=-21.97, b=0.43, lty=4, col=pp[3], lwd=3) #DPD 0.25
abline(a=-5.26, b= 0.11, lty=5, col=pp[4], lwd=3) #DPD 0.5
abline(a=-5.61, b= 0.12, lty=6, col=pp[5], lwd=3) #LMS

legend(x="topleft", 
       legend=c("LS", 
               # "DPD 0.05",
                "DPD 0.1",
                "DPD 0.25",
                "DPD 0.5", 
                "LMS"), 
       lty=c(1,3,4,5,6), lwd=3, col=c("Black",pp[2:6]), 
       y.intersp=0.4,
       bty="n")

plot(x, y, pch=20, xlab="Year", ylab="Calls (in 10 million)", 
     main="Belgium Telephone Call data: data-points \n and fitted EWD regression lines.")
abline(a=-26.0059, b=0.5041, lty=1, lwd=3) #LS
abline(a=-24.5315864, b=0.4773537, lty=2, lwd=3, col=pp[5]) #EWD 0.004
abline(a=-5.17803843, b=0.10871169, lty=3, lwd=3, col=pp[4]) #EWD 0.030
#abline(a=-5.18347505, b=0.10878092, lty=4, lwd=3, col=pp[3]) #EWD 0.25
abline(a=-5.04024161, b=0.10612209, lty=5, lwd=2, col=pp[2]) #EWD 0.5
abline(a=-5.61, b= 0.12, lty=6, col=pp[1], lwd=3) #LMS



legend(x="topleft", 
       legend=c("LS", 
                "EWD 0.005",
                "EWD 0.03",
                #"EWD 0.25",
                "EWD 0.5", 
                "LMS"), 
       lty=c(1,2,3,5,6), lwd=3, col=c("Black",pp[5],pp[4],pp[2],pp[1]), 
       y.intersp=0.4,
       bty="n")