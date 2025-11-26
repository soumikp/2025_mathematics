#### helper functions ####
j.11.helper <- function(x, mean, sd, tune){
  (((x - mean)/sd^2)^2)*
    pexp(dnorm(x, mean = mean, sd = sd), rate = 1/tune)*
    dnorm(x, mean = mean, sd = sd)
}

j.12.helper <- function(x, mean, sd, tune){
  (((x - mean)/sd^2))*
    ((((x - mean)^2 - sd^2)/sd^3))*
    pexp(dnorm(x, mean = mean, sd = sd), rate = 1/tune)*
    dnorm(x, mean = mean, sd = sd)
    
}

j.22.helper <- function(x, mean, sd, tune){
  ((((x - mean)^2 - sd^2)/sd^3)^2)*
    pexp(dnorm(x, mean = mean, sd = sd), rate = 1/tune)*
    dnorm(x, mean = mean, sd = sd)
}

j.matrix <- function(mean, sd, tune){
  j.11 <- integrate(j.11.helper, 
                    mean = mean, 
                    sd = sd, 
                    tune = tune, 
                    lower = -Inf, 
                    upper = Inf)$value
  
  j.22 <- integrate(j.22.helper, 
                    mean = mean, 
                    sd = sd, 
                    tune = tune, 
                    lower = -Inf, 
                    upper = Inf)$value
  
  # j.12 <- integrate(j.12.helper, 
  #                   mean = mean, 
  #                   sd = sd, 
  #                   tune = tune, 
  #                   lower = -Inf, 
  #                   upper = Inf)$value
  
  return(rbind(c(j.11, 0), 
               c(0, j.22)))
}

psi.1.helper <- function(x, mean, sd, tune){
  ((x - mean)/sd^2)*
    pexp(dnorm(x, mean = mean, sd = sd), rate = 1/tune)*
    dnorm(x, mean = mean, sd = sd)
}

psi.2.helper <- function(x, mean, sd, tune){
  ((((x - mean)^2 - sd^2)/sd^3))*
    pexp(dnorm(x, mean = mean, sd = sd), rate = 1/tune)*
    dnorm(x, mean = mean, sd = sd)
}

psi.vector <- function(mean, sd, tune){
  c(integrate(psi.1.helper, 
              mean = mean, 
              sd = sd, 
              tune = tune, 
              lower = -Inf, 
              upper = Inf)$value, 
    integrate(psi.2.helper, 
              mean = mean, 
              sd = sd, 
              tune = tune, 
              lower = -Inf, 
              upper = Inf)$value)
}

psi.matrix <- function(mean, sd, tune){
  psi.vector(mean, sd, tune) %*% t(psi.vector(mean, sd, tune))
}

k.11.helper <- function(x, mean, sd, tune){
  (((x - mean)/sd^2)^2)*
    (pexp(dnorm(x, mean = mean, sd = sd), rate = 1/tune)^2)*
    dnorm(x, mean = mean, sd = sd)
}

k.22.helper <- function(x, mean, sd, tune){
  ((((x - mean)^2 - sd^2)/sd^3)^2)*
    (pexp(dnorm(x, mean = mean, sd = sd), rate = 1/tune)^2)*
    dnorm(x, mean = mean, sd = sd)
}

k.12.helper <- function(x, mean, sd, tune){
  (((x - mean)/sd^2))*
    ((((x - mean)^2 - sd^2)/sd^3))*
    (pexp(dnorm(x, mean = mean, sd = sd), rate = 1/tune)^2)*
    dnorm(x, mean = mean, sd = sd)
  
}

k.matrix <- function(mean, sd, tune){
  k.11 <- integrate(k.11.helper, 
                    mean = mean, 
                    sd = sd, 
                    tune = tune, 
                    lower = -Inf, 
                    upper = Inf)$value
  
  k.22 <- integrate(k.22.helper, 
                    mean = mean, 
                    sd = sd, 
                    tune = tune, 
                    lower = -Inf, 
                    upper = Inf)$value
  
  # j.12 <- integrate(j.12.helper, 
  #                   mean = mean, 
  #                   sd = sd, 
  #                   tune = tune, 
  #                   lower = -Inf, 
  #                   upper = Inf)$value
  
  return(rbind(c(k.11, 0), 
               c(0, k.22)) - psi.matrix(mean, sd, tune))
}

trace.avar.matrix <- function(mean, sd, tune){
  sum(diag(solve(j.matrix(mean, sd, tune))%*%
    k.matrix(mean, sd, tune)%*%
    solve(j.matrix(mean, sd, tune))))
}



##### data cleaning ####
data<-c(0.553, 0.570, 0.576, 0.601, 0.606, 0.606, 0.609, 0.611, 0.615, 0.628,
        0.654, 0.662, 0.668, 0.670, 0.672, 0.690, 0.693, 0.749, 0.844, 0.933)


pilot <- dpd.finder(data = cbind(data, 1), 
                    tune = 1)



tuner.finder <- function(data, tune){
  
  estim <- ewd.finder(data = cbind(data, 1), 
                      tune = tune)
  
  sum((estim - pilot)^2) + trace.avar.matrix(estim[1], 
                                             estim[2], 
                                             tune = tune)/length(data)
                      
}

tune.vals <- sapply(((1:20)/10), tuner.finder, data = data)

tune.vals <- as_tibble(cbind(tune.vals, (1:20)/10)) %>% 
  rename(MSE = tune.vals, 
         Tune = V2)

plotly::ggplotly(ggplot(data = tune.vals, aes(x = Tune, y = MSE)) + 
                   geom_point() + 
                   geom_line(group = 1))

tune.vals2 <- sapply(seq(0.3, 0.5, by = 0.01), tuner.finder, data = data)

tune.vals2 <- as_tibble(cbind(tune.vals2, seq(0.3, 0.5, by = 0.01))) %>% 
  rename(MSE = tune.vals2, 
         Tune = V2)

plotly::ggplotly(ggplot(data = tune.vals2, aes(x = Tune, y = MSE)) + 
                   geom_point() + 
                   geom_line(group = 1))

tune.vals2 <- sapply(seq(0.3, 0.5, by = 0.01), tuner.finder, data = data)

tune.vals2 <- as_tibble(cbind(tune.vals2, seq(0.3, 0.5, by = 0.01))) %>% 
  rename(MSE = tune.vals2, 
         Tune = V2)

plotly::ggplotly(ggplot(data = tune.vals2, aes(x = Tune, y = MSE)) + 
                   geom_point() + 
                   geom_line(group = 1))



