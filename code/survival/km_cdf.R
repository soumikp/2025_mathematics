km.mass<-function(data){
  km<-survfit(Surv(t,s)~1)
  
}             

t<-c(data$time, 1234, 1005)
s<-c(data$status, 0,0)
