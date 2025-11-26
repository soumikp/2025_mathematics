require(tidyverse)
require(ggsci)
require(latex2exp)

##comparison of influence functions

### helper functions ####
tune.avar.ewd<-function(tune){
  k.func<-function(x, k){
    (x^2)*(1-exp(-dnorm(x)/k))^(2)*dnorm(x)
    #(x^2)*dnorm(x)
  }
  
  j.func<-function(x, k){
    (x^2)*(1-exp(-dnorm(x)/k))*dnorm(x)
    #(x^2)*dnorm(x)
  }
  
  j<-integrate(j.func, k=tune, -Inf, Inf)$value
  k<-integrate(k.func, k=tune, -Inf, Inf)$value
  return(k/(j*j))
}

tune.avar.dpd<-function(tune){
  k.func<-function(x, k){
    (x^2)*(dnorm(x)^k)^(2)*dnorm(x)
    #(x^2)*dnorm(x)
  }
  
  j.func<-function(x, k){
    (x^2)*(dnorm(x)^k)*dnorm(x)
    #(x^2)*dnorm(x)
  }
  
  j<-integrate(j.func, k=tune, -Inf, Inf)$value
  k<-integrate(k.func, k=tune, -Inf, Inf)$value
  return(k/(j*j))
}

dpd.ewd.link<-function(ewd.tune){
  tune.avar.ewd<-function(tune){
    k.func<-function(x, k){
      (x^2)*(1-exp(-dnorm(x)/k))^(2)*dnorm(x)
      #(x^2)*dnorm(x)
    }
    
    j.func<-function(x, k){
      (x^2)*(1-exp(-dnorm(x)/k))*dnorm(x)
      #(x^2)*dnorm(x)
    }
    
    j<-integrate(j.func, k=tune, -Inf, Inf)$value
    k<-integrate(k.func, k=tune, -Inf, Inf)$value
    return(k/(j*j))
  }
  
  ewd.var<-tune.avar.ewd(ewd.tune)
  
  tune.avar.dpd<-function(tune){return((1+(tune^2)/(1+2*tune))^1.5)}
  
  best.fit.tune<-function(tune){return(abs(tune.avar.dpd(tune) - ewd.var))}
  
  alpha<-seq(0, 1, 0.00001)
  alpha.fits<-sapply(alpha, best.fit.tune)
  
  return(alpha[which.min(alpha.fits)])
}


##### influence functions ####
inf.func.ewd<-function(x, theta, tune){
  j.func<-function(x, k){(x^2)*(1-exp(-dnorm(x)/k))*dnorm(x)}
  j<-integrate(j.func, k=tune, -Inf, Inf)$value
  return((x-theta)*(1-exp(-dnorm(x-theta)/tune))*(1/j))
}


inf.func.dpd<-function(x, theta, tune){
  j.func<-function(x, k){(x^2)*(dnorm(x)^k)*dnorm(x)}
  j<-integrate(j.func, k=tune, -Inf, Inf)$value
  return((x-theta)*((dnorm(x-theta))^tune)*(1/j))
}



##### pairs of parms #### 
beta <- c(1/1024, 1/256, 1/64, 1/16, 1/4, 1)
alpha <- sapply(beta, dpd.ewd.link)

x <- seq(-4, 4, 0.001)

y1.ewd <- sapply(x, inf.func.ewd, theta = 0, tune = beta[1])
y1.dpd <- sapply(x, inf.func.dpd, theta = 0, tune = alpha[1])

p1 <- as_tibble(cbind(x = x, 
      ewd = y1.ewd, 
      dpd = y1.dpd)) %>% 
  pivot_longer(cols = -x) %>% 
  mutate(name = factor(name)) %>% 
  ggplot(aes(x = x, y = value)) + 
  geom_line(aes(color = name), size = 1) + 
  geom_hline(yintercept = 0) + 
  geom_vline(xintercept = 0) + 
  theme(legend.position = "bottom") + 
  scale_color_lancet(name = "Estimator", 
                    labels = c("MDPDE(0.052)", "MEWDE(0.001)")) +
  ylab("IF(t)") + 
  xlab("t") 


round(c(beta[2], 
      alpha[2]), 3)

y1.ewd <- sapply(x, inf.func.ewd, theta = 0, tune = beta[2])
y1.dpd <- sapply(x, inf.func.dpd, theta = 0, tune = alpha[2])

p2 <- as_tibble(cbind(x = x, 
                      ewd = y1.ewd, 
                      dpd = y1.dpd)) %>% 
  pivot_longer(cols = -x) %>% 
  mutate(name = factor(name)) %>% 
  ggplot(aes(x = x, y = value)) + 
  geom_line(aes(color = name), size = 1) + 
  geom_hline(yintercept = 0) + 
  geom_vline(xintercept = 0) + 
  theme(legend.position = "bottom") + 
  scale_color_lancet(name = "Estimator", 
                     labels = c("MDPDE(0.104)", "MEWDE(0.004)")) +
  ylab("IF(t)") + 
  xlab("t")

round(c(beta[3], 
        alpha[3]), 3)

y1.ewd <- sapply(x, inf.func.ewd, theta = 0, tune = beta[3])
y1.dpd <- sapply(x, inf.func.dpd, theta = 0, tune = alpha[3])

p3 <- as_tibble(cbind(x = x, 
                      ewd = y1.ewd, 
                      dpd = y1.dpd)) %>% 
  pivot_longer(cols = -x) %>% 
  mutate(name = factor(name)) %>% 
  ggplot(aes(x = x, y = value)) + 
  geom_line(aes(color = name), size = 1) + 
  geom_hline(yintercept = 0) + 
  geom_vline(xintercept = 0) + 
  theme(legend.position = "bottom") + 
  scale_color_lancet(name = "Estimator", 
                     labels = c("MDPDE(0.210)", "MEWDE(0.016)")) +
  ylab("IF(t)") + 
  xlab("t") 



y1.ewd <- sapply(x, inf.func.ewd, theta = 0, tune = beta[4])
y1.dpd <- sapply(x, inf.func.dpd, theta = 0, tune = alpha[4])

p4 <- as_tibble(cbind(x = x, 
                      ewd = y1.ewd, 
                      dpd = y1.dpd)) %>% 
  pivot_longer(cols = -x) %>% 
  mutate(name = factor(name)) %>% 
  ggplot(aes(x = x, y = value)) + 
  geom_line(aes(color = name), size = 1) + 
  geom_hline(yintercept = 0) + 
  geom_vline(xintercept = 0) + 
  theme(legend.position = "bottom") + 
  scale_color_lancet(name = "Estimator", 
                     labels = c("MDPDE(0.430)", "MEWDE(0.062)")) +
  ylab("IF(t)") + 
  xlab("t") 








y1.ewd <- sapply(x, inf.func.ewd, theta = 0, tune = beta[5])
y1.dpd <- sapply(x, inf.func.dpd, theta = 0, tune = alpha[5])

p5 <- as_tibble(cbind(x = x, 
                      ewd = y1.ewd, 
                      dpd = y1.dpd)) %>% 
  pivot_longer(cols = -x) %>% 
  mutate(name = factor(name)) %>% 
  ggplot(aes(x = x, y = value)) + 
  geom_line(aes(color = name), size = 1) + 
  geom_hline(yintercept = 0) + 
  geom_vline(xintercept = 0) + 
  theme(legend.position = "bottom") + 
  scale_color_lancet(name = "Estimator", 
                     labels = c("MDPDE(0.742)", "MEWDE(0.250)")) +
   
  ylab("IF(t)") + 
  xlab("t") 

y1.ewd <- sapply(x, inf.func.ewd, theta = 0, tune = beta[6])
y1.dpd <- sapply(x, inf.func.dpd, theta = 0, tune = alpha[6])

p6 <- as_tibble(cbind(x = x, 
                      ewd = y1.ewd, 
                      dpd = y1.dpd)) %>% 
  pivot_longer(cols = -x) %>% 
  mutate(name = factor(name)) %>% 
  ggplot(aes(x = x, y = value)) + 
  geom_line(aes(color = name), size = 1) + 
  geom_hline(yintercept = 0) + 
  geom_vline(xintercept = 0) + 
  theme(legend.position = "bottom") + 
  scale_color_lancet(name = "Estimator", 
                     labels = c("MDPDE(0.922)", "MEWDE(1.000)")) +
   
  ylab("IF(t)") + 
  xlab("t") #+ 
  #labs(title = "Comparison of influence curves of MEWDE and MDPDE.", 
     #  subtitle = TeX("Influence function for estimation of $\\mu$ of $N(\\mu, 1)$ family at $N(0, 1)$. Under no contamination, asymptotic variance of MDPDE(0.922) and MEWDE(1.000) are equal."))


require(ggpubr)
p <- annotate_figure(ggarrange(p3, p4, p5, p6, ncol = 2, nrow = 2), 
                     top = text_grob("Comparison of influence curves of MEWDE and MDPDE."), 
                     bottom = text_grob("Influence function for estimation of \u03bc of N(\u03bc, 1) family at N(0, 1). \n Under no contamination, asymptotic variance of estimators indicated by red and blue are equal."))

ggsave('infFunc.png', 
       p, 
       width = 14.1, 
       height = 9.7, 
       units = "in", 
       dpi = 300)





