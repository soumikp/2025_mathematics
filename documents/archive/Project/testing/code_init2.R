dpdts <- function(data, beta){
  theta.hat <- dpd.finder.unrest(data, beta)
  theta.tilde <- c(0, dpd.finder.rest(data[,1], beta))
  
  g<-function(x){
    dnorm(x, theta.hat[1], theta.hat[2])
  }
  
  f<-function(x){
    dnorm(x, theta.tilde[1], theta.tilde[2])
  }
  
  integrand<- function(x, beta){
    (b.dpd(g(x), tune=beta) - b.dpd(f(x), tune=beta)) - (g(x) - f(x))*b.dash.dpd(f(x), tune=beta)}
  
  dpdts <- (2*nrow(data)*integrate(integrand, -Inf, Inf, beta=beta)$value)
  
  scaler <- (theta.tilde[2]*sqrt(beta + 1)*((2*beta + 1)^(1.5))*((2*pi)^(beta/2)))/((beta + 1)^3)
  
  return (pchisq(scaler*dpdts, 1, lower.tail=FALSE))
}



d<-c(- 988, - 135, - 78, 3, 59 ,83, 93, 110 ,189 ,197 ,204, 229 ,289 ,310)
d<-data.frame(cbind(d, rep(1, length(d))))

         

dpdts(d, 0.1)
