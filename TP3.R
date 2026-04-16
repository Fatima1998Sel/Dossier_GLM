# TP 3 r�gression logistique avec covariables qualitatives 

den=read.csv("job.csv",header=T)
summary(den)
head(den)
# r�gression logistique avec fr�quences 
# extracation de Y et X
Y=den[,1]
X=den[,2:5]
# prise en compte des fr�quences 
freq=den[,6]
# mise en facteur de variables qualitatives
X[,1]=as.factor(X[,1])
X[,3]=as.factor(X[,3])
X[,4]=as.factor(X[,4])
Z=X[,2]
Z[Z==1]=27 
Z[Z==2]=42
Z[Z==3]=57
res=glm(Y~.,family=binomial,data=as.data.frame(X),weights=freq)
summary(res)
res2=step(res)
# prise en compte de l'interaction 
res2=glm(Y~X[,1]+X[,2]+X[,3]+X[,4]+X[,1]*X[,2],family=binomial,weights=freq)
summary(res2)
res3=glm(Y~X[,1]+Z+X[,3]+X[,4]+X[,1]*X[,2],family=binomial,weights=freq)
summary(res3)
# Comment prendre en compte les interactions ?
# par exemple sexe et âge : 
res4=glm(Y~X[,1]+X[,2]+X[,4]+X[,1]*X[,2],family=binomial,weights=freq)
summary(res4)


