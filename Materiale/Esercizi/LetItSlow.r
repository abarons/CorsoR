# Let It Slow, Let It Slow, Let It Slow... --------------------------------

sample<-matrix(runif(200000*100),20000,100)

factorize<-function(elem){
  
  if(elem>=0 && elem<0.25){
    return(1)
  }
  
  if(elem>=0.25 && elem<0.5){
    return(2)
  }
  
  if(elem>=0.5 && elem<0.75){
    return(3)
  }
  
  if(elem>=0.75){
    return(4)
  }
}


# C Like ------------------------------------------------------------------

start1<-Sys.time()
mat_sample<-sample
for(i in 1:nrow(mat_sample)){
  for(j in 1:ncol(mat_sample)){
    mat_sample[i,j]<-factorize(mat_sample[i,j])
  }
}
res1<-difftime(Sys.time(),start1,units="secs")

# R Like V1 -----------------------------------------------------------------

start2<-Sys.time()
mat_sample2<-apply(sample,c(1,2),FUN=factorize)
res2<-difftime(Sys.time(),start2,units="secs")


# R Like V2 ---------------------------------------------------------------

start3<-Sys.time()
mat_sample3<-ifelse(sample>=0.75,4
       ,ifelse(sample>=0.5,3
               ,ifelse(sample>=0.25,2
                       ,1)))
res3<-difftime(Sys.time(),start3,units="secs")




# C++ Power ----------------------------------------------------------------

library(Rcpp)
sourceCpp("LetItSlow.cpp")
start4<-Sys.time()
mat_sample4<-letItSlow(sample)
res4<-difftime(Sys.time(),start4,units="secs")


# Check Matrici -----------------------------------------------------------

identical(mat_sample,mat_sample2)
identical(mat_sample2,mat_sample3)
identical(mat_sample3,mat_sample4)
