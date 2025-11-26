#### setup ####

results.ewd<-NULL
results.dpd<-NULL



#### a = 0.0, t=3 ####
alpha=0.0
r=2000
n=200
set.seed(1000)
data<-t(replicate(r, data.gen(n, cont.mean=3, cont.prop=alpha)))

  
estim.ewd<-cbind(apply(data, 1, mle.finder),
                   #apply(data, 1, ewd.finder, tune=1/1024), 
                   apply(data, 1, ewd.finder, tune=1/256), 
                   #apply(data, 1, ewd.finder, tune=1/64),  
                   apply(data, 1, ewd.finder, tune=1/16),  
                   #apply(data, 1, ewd.finder, tune=1/2),  
                   apply(data, 1, ewd.finder, tune=1),  
                   #apply(data, 1, ewd.finder, tune=4))  
                   apply(data, 1, ewd.finder, tune=16))
results.ewd<-cbind(results.ewd, round(n*apply(estim.ewd, 2, mse, target=1), 3))

estim.dpd<-cbind(#apply(data, 1, mle.finder),
                 #apply(data, 1, dpd.finder, tune=ewd.link.dpd(1/1024)),
                 apply(data, 1, dpd.finder, tune=ewd.link.dpd(1/256, 1)),
                 #apply(data, 1, dpd.finder, tune=ewd.link.dpd(1/64)),
                 apply(data, 1, dpd.finder, tune=ewd.link.dpd(1/16, 1)),
                 #apply(data, 1, dpd.finder, tune=ewd.link.dpd(1/2)),
                 apply(data, 1, dpd.finder, tune=ewd.link.dpd(1, 1)),
                 apply(data, 1, dpd.finder, tune=ewd.link.dpd(16, 1)),
                 apply(data, 1, dpd.finder, tune=1))
results.dpd<-cbind(results.dpd, round(n*apply(estim.dpd, 2, mse, target=1), 3))



#### a = 0.05, t=3 ####
alpha=0.05
r=2000
n=200
set.seed(1000)
data<-t(replicate(r, data.gen(n, cont.mean=3, cont.prop=alpha)))


estim.ewd<-cbind(apply(data, 1, mle.finder),
                 #apply(data, 1, ewd.finder, tune=1/1024), 
                 apply(data, 1, ewd.finder, tune=1/256), 
                 #apply(data, 1, ewd.finder, tune=1/64),  
                 apply(data, 1, ewd.finder, tune=1/16),  
                 #apply(data, 1, ewd.finder, tune=1/2),  
                 apply(data, 1, ewd.finder, tune=1),  
                 #apply(data, 1, ewd.finder, tune=4))  
                 apply(data, 1, ewd.finder, tune=16))
results.ewd<-cbind(results.ewd, round(n*apply(estim.ewd, 2, mse, target=1), 3))

estim.dpd<-cbind(#apply(data, 1, mle.finder),
  #apply(data, 1, dpd.finder, tune=ewd.link.dpd(1/1024)),
  apply(data, 1, dpd.finder, tune=ewd.link.dpd(1/256, 1)),
  #apply(data, 1, dpd.finder, tune=ewd.link.dpd(1/64)),
  apply(data, 1, dpd.finder, tune=ewd.link.dpd(1/16, 1)),
  #apply(data, 1, dpd.finder, tune=ewd.link.dpd(1/2)),
  apply(data, 1, dpd.finder, tune=ewd.link.dpd(1, 1)),
  apply(data, 1, dpd.finder, tune=ewd.link.dpd(16, 1)),
  apply(data, 1, dpd.finder, tune=1))
results.dpd<-cbind(results.dpd, round(n*apply(estim.dpd, 2, mse, target=1), 3))



#### a = 0.10, t=3 ####
alpha=0.10
r=2000
n=200
set.seed(1000)
data<-t(replicate(r, data.gen(n, cont.mean=3, cont.prop=alpha)))


estim.ewd<-cbind(apply(data, 1, mle.finder),
                 #apply(data, 1, ewd.finder, tune=1/1024), 
                 apply(data, 1, ewd.finder, tune=1/256), 
                 #apply(data, 1, ewd.finder, tune=1/64),  
                 apply(data, 1, ewd.finder, tune=1/16),  
                 #apply(data, 1, ewd.finder, tune=1/2),  
                 apply(data, 1, ewd.finder, tune=1),  
                 #apply(data, 1, ewd.finder, tune=4))  
                 apply(data, 1, ewd.finder, tune=16))
results.ewd<-cbind(results.ewd, round(n*apply(estim.ewd, 2, mse, target=1), 3))

estim.dpd<-cbind(#apply(data, 1, mle.finder),
  #apply(data, 1, dpd.finder, tune=ewd.link.dpd(1/1024)),
  apply(data, 1, dpd.finder, tune=ewd.link.dpd(1/256, 1)),
  #apply(data, 1, dpd.finder, tune=ewd.link.dpd(1/64)),
  apply(data, 1, dpd.finder, tune=ewd.link.dpd(1/16, 1)),
  #apply(data, 1, dpd.finder, tune=ewd.link.dpd(1/2)),
  apply(data, 1, dpd.finder, tune=ewd.link.dpd(1, 1)),
  apply(data, 1, dpd.finder, tune=ewd.link.dpd(16, 1)),
  apply(data, 1, dpd.finder, tune=1))
results.dpd<-cbind(results.dpd, round(n*apply(estim.dpd, 2, mse, target=1), 3))
#### a = 0.20, t=3 ####
alpha=0.20
r=2000
n=200
set.seed(1000)
data<-t(replicate(r, data.gen(n, cont.mean=3, cont.prop=alpha)))


estim.ewd<-cbind(apply(data, 1, mle.finder),
                 #apply(data, 1, ewd.finder, tune=1/1024), 
                 apply(data, 1, ewd.finder, tune=1/256), 
                 #apply(data, 1, ewd.finder, tune=1/64),  
                 apply(data, 1, ewd.finder, tune=1/16),  
                 #apply(data, 1, ewd.finder, tune=1/2),  
                 apply(data, 1, ewd.finder, tune=1),  
                 #apply(data, 1, ewd.finder, tune=4))  
                 apply(data, 1, ewd.finder, tune=16))
results.ewd<-cbind(results.ewd, round(n*apply(estim.ewd, 2, mse, target=1), 3))

estim.dpd<-cbind(#apply(data, 1, mle.finder),
  #apply(data, 1, dpd.finder, tune=ewd.link.dpd(1/1024)),
  apply(data, 1, dpd.finder, tune=ewd.link.dpd(1/256, 1)),
  #apply(data, 1, dpd.finder, tune=ewd.link.dpd(1/64)),
  apply(data, 1, dpd.finder, tune=ewd.link.dpd(1/16, 1)),
  #apply(data, 1, dpd.finder, tune=ewd.link.dpd(1/2)),
  apply(data, 1, dpd.finder, tune=ewd.link.dpd(1, 1)),
  apply(data, 1, dpd.finder, tune=ewd.link.dpd(16, 1)),
  apply(data, 1, dpd.finder, tune=1))
results.dpd<-cbind(results.dpd, round(n*apply(estim.dpd, 2, mse, target=1), 3))

#### a = 0.05, t=5 ####
alpha=0.05
r=2000
n=200
set.seed(1000)
data<-t(replicate(r, data.gen(n, cont.mean=5, cont.prop=alpha)))


estim.ewd<-cbind(apply(data, 1, mle.finder),
                 #apply(data, 1, ewd.finder, tune=1/1024), 
                 apply(data, 1, ewd.finder, tune=1/256), 
                 #apply(data, 1, ewd.finder, tune=1/64),  
                 apply(data, 1, ewd.finder, tune=1/16),  
                 #apply(data, 1, ewd.finder, tune=1/2),  
                 apply(data, 1, ewd.finder, tune=1),  
                 #apply(data, 1, ewd.finder, tune=4))  
                 apply(data, 1, ewd.finder, tune=16))
results.ewd<-cbind(results.ewd, round(n*apply(estim.ewd, 2, mse, target=1), 3))

estim.dpd<-cbind(#apply(data, 1, mle.finder),
  #apply(data, 1, dpd.finder, tune=ewd.link.dpd(1/1024)),
  apply(data, 1, dpd.finder, tune=ewd.link.dpd(1/256, 1)),
  #apply(data, 1, dpd.finder, tune=ewd.link.dpd(1/64)),
  apply(data, 1, dpd.finder, tune=ewd.link.dpd(1/16, 1)),
  #apply(data, 1, dpd.finder, tune=ewd.link.dpd(1/2)),
  apply(data, 1, dpd.finder, tune=ewd.link.dpd(1, 1)),
  apply(data, 1, dpd.finder, tune=ewd.link.dpd(16, 1)),
  apply(data, 1, dpd.finder, tune=1))
results.dpd<-cbind(results.dpd, round(n*apply(estim.dpd, 2, mse, target=1), 3))



#### a = 0.10, t=5 ####
alpha=0.10
r=2000
n=200
set.seed(1000)
data<-t(replicate(r, data.gen(n, cont.mean=5, cont.prop=alpha)))


estim.ewd<-cbind(apply(data, 1, mle.finder),
                 #apply(data, 1, ewd.finder, tune=1/1024), 
                 apply(data, 1, ewd.finder, tune=1/256), 
                 #apply(data, 1, ewd.finder, tune=1/64),  
                 apply(data, 1, ewd.finder, tune=1/16),  
                 #apply(data, 1, ewd.finder, tune=1/2),  
                 apply(data, 1, ewd.finder, tune=1),  
                 #apply(data, 1, ewd.finder, tune=4))  
                 apply(data, 1, ewd.finder, tune=16))
results.ewd<-cbind(results.ewd, round(n*apply(estim.ewd, 2, mse, target=1), 3))

estim.dpd<-cbind(#apply(data, 1, mle.finder),
  #apply(data, 1, dpd.finder, tune=ewd.link.dpd(1/1024)),
  apply(data, 1, dpd.finder, tune=ewd.link.dpd(1/256, 1)),
  #apply(data, 1, dpd.finder, tune=ewd.link.dpd(1/64)),
  apply(data, 1, dpd.finder, tune=ewd.link.dpd(1/16, 1)),
  #apply(data, 1, dpd.finder, tune=ewd.link.dpd(1/2)),
  apply(data, 1, dpd.finder, tune=ewd.link.dpd(1, 1)),
  apply(data, 1, dpd.finder, tune=ewd.link.dpd(16, 1)),
  apply(data, 1, dpd.finder, tune=1))
results.dpd<-cbind(results.dpd, round(n*apply(estim.dpd, 2, mse, target=1), 3))
#### a = 0.20, t=5 ####
alpha=0.20
r=2000
n=200
set.seed(1000)
data<-t(replicate(r, data.gen(n, cont.mean=5, cont.prop=alpha)))


estim.ewd<-cbind(apply(data, 1, mle.finder),
                 #apply(data, 1, ewd.finder, tune=1/1024), 
                 apply(data, 1, ewd.finder, tune=1/256), 
                 #apply(data, 1, ewd.finder, tune=1/64),  
                 apply(data, 1, ewd.finder, tune=1/16),  
                 #apply(data, 1, ewd.finder, tune=1/2),  
                 apply(data, 1, ewd.finder, tune=1),  
                 #apply(data, 1, ewd.finder, tune=4))  
                 apply(data, 1, ewd.finder, tune=16))
results.ewd<-cbind(results.ewd, round(n*apply(estim.ewd, 2, mse, target=1), 3))

estim.dpd<-cbind(#apply(data, 1, mle.finder),
  #apply(data, 1, dpd.finder, tune=ewd.link.dpd(1/1024)),
  apply(data, 1, dpd.finder, tune=ewd.link.dpd(1/256, 1)),
  #apply(data, 1, dpd.finder, tune=ewd.link.dpd(1/64)),
  apply(data, 1, dpd.finder, tune=ewd.link.dpd(1/16, 1)),
  #apply(data, 1, dpd.finder, tune=ewd.link.dpd(1/2)),
  apply(data, 1, dpd.finder, tune=ewd.link.dpd(1, 1)),
  apply(data, 1, dpd.finder, tune=ewd.link.dpd(16, 1)),
  apply(data, 1, dpd.finder, tune=1))
results.dpd<-cbind(results.dpd, round(n*apply(estim.dpd, 2, mse, target=1), 3))


#### display results ####
table<-round(rbind(results.ewd[1,]/results.ewd[1,],
                   results.ewd[1,]/results.dpd[1,],
                   results.ewd[1,]/results.ewd[2,],
                   results.ewd[1,]/results.dpd[2,],
                   results.ewd[1,]/results.ewd[3,],
                   results.ewd[1,]/results.dpd[3,],
                   results.ewd[1,]/results.ewd[4,],
                   results.ewd[1,]/results.dpd[4,],
                   results.ewd[1,]/results.ewd[5,],
                   results.ewd[1,]/results.dpd[5,]),3)
table

beepr::beep(1)



rownames(table)<-c("MLE",
                   "D(0.153)", "E(0.004)", 
                   "D(0.440)", "E(0.063)",
                   "D(0.844)", "E(1.000)",
                   "D(0.989)", "E(16.00)", 
                   "L2")
write.table(table, "expSim.txt")
