nrep=100
n=100
lambda=5

data<-t(replicate(nrep, rexp(n, rate=1/lambda)))

mle<-apply(data, 1, mean)
mean(mle)
n*var(mle)

dpd<-apply(data, 1, estim.exp.dpd, tune=0.1, start=5)
mean(dpd)
n*var(dpd)
tune.avar.dpd.exp(0.1, 5)

ewd<-apply(data, 1, estim.exp.ewd, tune=0.1)
mean(ewd)
n*var(ewd)
tune.avar.ewd.exp(0.1, 2)
