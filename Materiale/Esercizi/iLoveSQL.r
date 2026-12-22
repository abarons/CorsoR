

# I <3 SQL! ---------------------------------------------------------------


loveSQL<-function(){
  path<-file.path(getwd(),"Dataset Per Esercitazioni")
  df_checkTest<-read.csv(file.path(path,"CheckTesting.csv"),sep=";")
  df_Test<-read.csv(file.path(path,"Testing.csv"),sep=";")
  df_groupby<-aggregate(.~id,data=df_Test,max)
  colnames(df_groupby)<-c("id","CycleMax")
  df_Final<-merge(df_Test,df_checkTest,by.x="id",by.y="Id",all.x=TRUE)
  df_Final<-merge(df_Final,df_groupby,by="id")
  df_Final$RUL<-df_Final$RUL-df_Final$cycle+df_Final$CycleMax
  df_Final$FlagRUL<-ifelse(df_Final$RUL<=50,1,0)
  df_Final$CycleMax<-NULL
  return(df_Final)
  
  #In alternativa...
  library(sqldf)
  df_Final2<-sqldf("
                   SELECT  A.[id]
	                        ,A.cycle
	                        ,C.RUL-A.cycle+B.CycleMax		    AS RUL
	                        ,CASE
	                          WHEN C.RUL-A.cycle+B.cycleMax	<=50 THEN 1
	                          ELSE 0
	                         END                            AS FlagRUL
                          FROM df_Test A

                          LEFT JOIN 
                        			  (SELECT id
					                            ,MAX(cycle) AS CycleMax
			                                FROM df_Test B
			                                GROUP BY id
			                           ) B
                           ON B.Id = A.Id

                          LEFT JOIN df_checkTest C
                            ON C.Id = B.id
                   ")
  
}

loveSQL()
