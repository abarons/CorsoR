

# The Wolf Of Wall Street -------------------------------------------------


# Titolo 1 ----------------------------------------------------------------

normalProcess<-function(x0,u,sigma,t,dt){
x<-c()
x[1]<-x0
for (i in 2:(t/dt)){
    x[i]<-x[i-1]*(1+u*dt+sigma*rnorm(1,mean=0,sd=sigma))
}
return(x)
}


# Titolo 2 ----------------------------------------------------------------

uniformProcess<-function(x0,u,sigma,t,dt,min,max){
  x<-c()
  x[1]<-x0
  for (i in 2:(t/dt)){
    x[i]<-x[i-1]*(1+u*dt+sigma*runif(1,min,max))
  }
  return(x)
}


# Main --------------------------------------------------------------------


# Titolo 1 ----------------------------------------------------------------

x0<-100 # valore iniziale
u<-0.05 # rendimento medio annuale
sigma<-0.05 # diffusione annuale
dt<-1/200 # intervallo temporale (un giorno, rispetto a un anno)
t<-5 # anni
nsim<-10000

mat_sim<-matrix(NA,nrow=nsim,ncol=t/dt)
for(i in 1:nrow(mat_sim)){
  mat_sim[i,]<-normalProcess(x0,u,sigma,t,dt)
}

#Simulazione media e bande di confidenza
sim_mean<-apply(mat_sim,2,mean)
sim_percentili<-apply(mat_sim,2,quantile,probs=c(0.05,0.95))

#Risultato finale
matplot(t(mat_sim[1:1000,]),type='l',col="lightgrey")
lines(sim_mean,lwd=0.5,col='red')
matlines(t(sim_percentili),type='l',col='blue',lwd=0.5)
grid()


# Titolo 2 ----------------------------------------------------------------

x0<-100 # valore iniziale
u<-0.01 # rendimento medio annuale
sigma<-0.05 # diffusione annuale
dt<-1/200 # intervallo temporale (un giorno, rispetto a un anno)
t<-5 # anni
min<--0.02
max<-0.025
nsim<-10000


mat_sim2<-matrix(NA,nrow=nsim,ncol=t/dt)
for(i in 1:nrow(mat_sim2)){
  mat_sim2[i,]<-uniformProcess(x0,u,sigma,t,dt,min,max)
}

#Simulazione media e bande di confidenza
sim_mean2<-apply(mat_sim2,2,mean)
sim_percentili2<-apply(mat_sim2,2,quantile,probs=c(0.05,0.95))

#Risultato finale
matplot(t(mat_sim2[1:1000,]),type='l',col="lightgrey")
lines(sim_mean2,lwd=0.5,col='red')
matlines(t(sim_percentili2),type='l',col='blue',lwd=0.5)
grid()


# Confronto ---------------------------------------------------------------

plot((1:(t/dt))/200,sim_mean,type='l')
lines((1:(t/dt))/200,sim_mean2,type='l',col='red')
