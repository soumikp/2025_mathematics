# data<-rep(c(0:11, 19), times=c(65,14,10,6,4,2,2,2,1,1,1, 2,1))
data<-as.numeric(discoveries)
data

mean(data)

table(data)
round(dpois(unique(data), lambda=mean(data))*length(data))

rbind(table(data),
      round(dpois(sort(unique(data)), lambda=mean(data[data<9]))*length(data)), 
      #round(dpois(sort(unique(data)), lambda=ewd.finder(data, 1/197))*length(data)), 
      round(dpois(sort(unique(data)), lambda=ewd.finder(data, 0.013))*length(data)), 
      round(dpois(sort(unique(data)), lambda=dpd.finder(data, 0.35))*length(data)))


mean(data[data<9]) #target
ewd.finder(data, 0.0001)
ewd.finder(data, 0.005)
ewd.finder(data, 0.1)
dpd.finder(data, 0.35)


tune.finder.base<-function(tune, data){
  guess<-ewd.finder(data=data, tune)
  aim<-mean(data)
  return(abs(guess-aim))
}

tune.finder<-function(data){
  optimize(tune.finder.base, 
           interval=c(0.005, 0.1), 
           data=data)$minimum
}

tune.finder(data)
