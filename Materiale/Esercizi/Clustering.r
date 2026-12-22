

# Clustering ----------------------------------------------------


updateTag<-function(datapoints,centroids){
  newtag<-c()
  for(i in 1:nrow(datapoints)){
    newdist<-c()
    for(j in 1:nrow(centroids)){
      newdist[j]<-sqrt((datapoints[i,1]-centroids[j,2])^2+(datapoints[i,2]-centroids[j,3])^2)
    }
    newtag[i]<-which.min(newdist)
  }
  return(newtag)
}


clustering<-function(df_datapoints,k){
  
df_datapoints$Tag<-sample(k,nrow(df_datapoints),replace = T)
df_datapoints$OldTag<-NA
cont<-0

 while(!identical(df_datapoints$Tag,df_datapoints$OldTag)){
 df_datapoints$OldTag<-df_datapoints$Tag
 df_centroids<-aggregate(.~Tag,data = df_datapoints, mean)
 df_datapoints$Tag<-updateTag(as.matrix(df_datapoints),as.matrix(df_centroids))
 cont<-cont+1
 }

df_datapoints$OldTag<-NULL
cat("L'algoritmo è arrivato a convergenza con",cont,"iterazioni\n")
return(df_datapoints)
}



# Test --------------------------------------------------------------------

dataset<-data.frame(matrix(runif(10000,-10,10),5000,2))
dataset<-clustering(dataset,4)
plot(dataset[,1:2],col=dataset$Tag)

dataset<-data.frame(matrix(rnorm(10000,mean=0,sd=20),5000,2))
dataset<-clustering(dataset,4)
plot(dataset[,1:2],col=dataset$Tag)
