data<-read.csv("C:\\Users\\purka\\Desktop\\Semester 4\\Project\\exploratory\\regression\\data.csv", header=FALSE)[,c(3, 2)]
data<-cbind(data[,1], rep(1, 47), data[,2])



x<-data[,3]
y<-data[,1]

plot(x, y, pch=20, xlab="log(Temperature)", ylab="log(Light intensity)", 
     main="Hertzsprung Russell data: data-points \n and fitted DPD regression lines.")
abline(a=6.793, b=-0.413, lty=1, lwd=3) #LS
abline(a=6.816, b=-0.417, lty=2, lwd=3, col=pp[1]) #DPD 0.1
abline(a=-4.784, b= 2.211, lty=3, col=pp[2], lwd=3) #DPD 0.2
#abline(a=-5.797, b= 2.440, lty=3, col=pp[3], lwd=3) #DPD 0.25
abline(a=-8.027, b= 2.943, lty=4, col=pp[3], lwd=3) #DPD 0.5
abline(a=-8.405, b= 3.062, lty=5, col=pp[4], lwd=3) #DPD 1
abline(a=-12.30, b= 3.90, lty=6, lwd=3,  col=pp[5]) #LMS
legend(x="bottomleft", legend=c("LS",
                                "DPD 0.1", 
                                "DPD 0.2",
                                "DPD 0.5", 
                                "DPD 1",  
                                "LMS"), 
       lty=c(1:6), lwd=3, col=c("Black", pp), 
       bty="n")

plot(x, y, pch=20, xlab="log(Temperature)", ylab="log(Light intensity)", 
     main="Hertzsprung Russell data: data-points \n and fitted EWD regression lines.")
abline(a=6.793, b=-0.413, lty=1, lwd=3) #LS
abline(a=6.7936973, b= -0.4133301, lty=2, lwd=3, col=pp[1]) #EWD 0.002
abline(a=-8.236, b= 2.988, lty=2, lwd=3, col=pp[3]) #EWD 0.05
abline(a=-8.408, b= 3.014, lty=3, lwd=3, col=pp[2]) #EWD 0.5
abline(a=-8.373, b= 2.993, lty=3, lwd=3, col=pp[4]) #EWD 1
abline(a=-12.30, b= 3.90, lty=6, lwd=3,  col=pp[5]) #LMS

legend(x="bottomleft", legend=c("LS",
                                "EWD 0.002", 
                                "EWD 0.05",
                                "EWD 0.5", 
                                "EWD 1",  
                                "LMS"), 
       lty=c(1:6), lwd=3, col=c("Black", pp[1], pp[3], pp[2], pp[4], pp[5]), 
       bty="n")





