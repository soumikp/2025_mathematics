#true from exp(mean=2)
#contaminant from exp(mean=4/6)
#contamination levels 0.05, 0.10, 0.20

nrep=100
n=100
lambda=3

data<-t(replicate(nrep, c(rexp(n*0.8, rate=1/lambda), rep(0, n*0.2))))

mle<-apply(data, 1, mean)
mean(mle)
n*var(mle)

dpd<-apply(data, 1, estim.exp.dpd, tune=0.1, start=5)
mean(dpd)
n*var(dpd)
tune.avar.dpd.exp(0.1, 5)

ewd<-apply(data, 1, estim.exp.ewd, tune=0.9, start=5)
mean(ewd)
n*var(ewd)
tune.avar.ewd.exp(0.1, 2)