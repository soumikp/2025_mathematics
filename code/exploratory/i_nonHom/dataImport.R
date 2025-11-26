
#### Belgium telephone data
data<-cbind(MASS::phones$calls/10, rep(1, 24), MASS::phones$year)
data<-data.frame(data)
