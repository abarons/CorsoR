
# Un pò di matematica... -----------------------------------------------------------

y<-function(x){
  return((x-1)*log((x^2+1))/(x^2+1))
}


# Scelgo l'intervallo xo di definizione... ----------------------------------------------
a_x0<-seq(-20,20,0.001)
mat_totalsim<-matrix(0,nrow=length(a_x0),ncol=2)
for(i in 1:length(a_x0)){
  mat_totalsim[i,1]<-a_x0[i]
  mat_totalsim[i,2]<-y(a_x0[i])
}


# Plotto la funzione ---------------------------------------------------------

mat_sim<-mat_totalsim
plot(mat_totalsim)

# Attenzione al minimo locale! --------------------------------------------

plot(mat_totalsim[16000:24000,])


# Minimo globale ----------------------------------------------------------

#Il minimo sembra esserci tra -10 e 0

mat_sim<-mat_totalsim[10000:20000,]
plot(mat_sim[,2])


#Verso 6000:10000

mat_sim<-mat_sim[6000:10000,]
plot(mat_sim)


# Calcoliamo x0 minimo -----------------------------------------

ind_optim<-which.min(mat_sim[,2])
optim<-mat_sim[ind_optim,]


# x soluzione dell'equazione ----------------------------------------------

optim[1]
yoptim<-y(optim[1])
yoptim


# Approccio piu' matematico... --------------------------------------------

optimize(y,interval = c(-20,20))

