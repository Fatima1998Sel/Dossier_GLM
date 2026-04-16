# TP Ridge et LASSO 

# TP mod�le lin�aire
den=read.table("tele.txt",header=T)
summary(den)
dim(den)
# on extrait Y et X: 
Y=den[,1] 
X=as.matrix(den[,2:161])
# on peut changer X en scale(X) pour normaliser les X 
# ici c'est déjà le cas 
# petite vérif sur les 3 premières :
cor(X[,1:3],X[,1:3])
X=scale(X) 
# on peut essayer un modèle linéaire de Y sur X 
reslm=lm(Y~X)
summary(reslm)
# ici on ne peut utiliser directement un modèle linéaire 
# On va donc sélectionner des données par ridge, lasso, ou enet. 
###############################################################
# RIDGE 
# On r�alise une validation crois�e pour choisir le meilleur param�tre Ridge
# on utilise le package glmnet
# on d�marre avec 100% RIDGE <=> alpha= 0
library(glmnet)
# validation crois�e (cv = cross validation)
# Y ~ Gaussian (modèle linéaire, avec par défaut un lien linéaire) 
# cv.glmnet va calculer les erreurs de prédictions par CV 
# pour une grille de valeurs du paramètre Ridge 
# donc pour décider quel paramètre choisir 
# on va tout simplement prendre celui qui minimise les erreurs 
rescv=cv.glmnet(X,Y,family=gaussian,alpha=0) 
plot(rescv)
rescv=cv.glmnet(X,Y,family=gaussian,alpha=0,lambda=c(1:500)/100) 
plot(rescv) 
summary(rescv)
# on s�lectionne le lambda.min qui minimise la déviance 
lambdaRidge=rescv$lambda.min
# on r�alise une seule r�gression ridge avec le lambda s�lectionné
resRidge=glmnet(X,Y,family=gaussian,alpha=0,lambda=lambdaRidge)
lambdaRidge
# on va regarder les coefficients obtenus 
# il y en a 160 + la constante 
# on ne s'int�resse pas � la constante => on retient les 
# 160 betas associ�s aux cha�nes
# on enl�ve la constante 
betaRidge=coef(resRidge)[-1]
length(betaRidge)
# on fait un plot des coefficients obtenus
plot(betaRidge)
# on les ordonne en valeurs absolues pour 
# retenir les plus significatifs 
plot(sort(abs(betaRidge)))
# Si on veut peu de variables on peut choisir les 6 premiers coefficients
sort(abs(betaRidge))[155:160]
label6=which(abs(betaRidge)>1)
# de quelles variabes s'agit-il ? 
colnames(X[,c(8,10,28,50,55,133)])
# on a "Film.8"   "Film.10"  "Serie.8"  "Sport.10" "Sport.15" "Music.13"
# LEs coefficients associ�s sont tous positifs
betaRidge[c(8,10,28,50,55,133)]
# 1.608072 1.228518 1.457800 2.555232 1.942986 2.056199
# regardons les corrélations des variables sélectionnées 
cor(X[,c(8,10,28,50,55,133)],X[,c(8,10,28,50,55,133)])
# on peut revenir à un modèle gaussien classique avec ces 6 variables 
# en reprenant les unités d'origine (donc sans le "scale") mais ici on ne les a pas 




# Comparons maintenant avec LASSO 
# Il suffit de recommencer avec alpha=1
# alpha = 1 <=> 100 LASSO <=> le lambda sera le lambda LASSO
# Visualisation du path (le chemin LASSO) 
path = glmnet(X,Y,family=gaussian,alpha=1)
plot(path)
# validation crois�e 
rescv=cv.glmnet(X,Y,family=gaussian,alpha=1) 
plot(rescv) 
# on pourrait sélectionner le lambda.min qui minimise le rmse (ou ici la déviance)
lambdaLasso=rescv$lambda.min
# Mais on aura alors trop de coefficients non nulles
# Donc on garderait alors trop de variables (environ 50) 
# On préfère prendre un lambda plus grand, 
# pour sélectionner moins de variables
# on choisit alors le lambda.1se = lambda.min + se(lambda.min) 
lambdaLasso=rescv$lambda.1se 
log(lambdaLasso)
# 1se = one standard deviation en plus du lambda.min 

# On s'était perçu tout à l'heure, et maintenant aussi, que la 
# valeur du lambda.min (et don cdu lambda.1se) n'est pas très stable. 
# On propose de la stabiiser comme suit : 
lambda=0
k=10
for (i in 1:k)
{
res=cv.glmnet(X,Y,family=gaussian,alpha=1)
lambda=lambda+res$lambda.1se
}
lambdaLasso = lambda/k
lambdaLasso

# on r�alise une r�gression LASS0 avec le lambda s�lectionn�
resLASSO=glmnet(X,Y,family=gaussian,alpha=1,lambda=lambdaLasso)
# on va regarder les coefficients retenus 
# on ne s'int�resse pas � la constante # on enl�ve la constante 
betaLASSO=coef(resLASSO)[-1]
length(betaLASSO)
# on fait un plot des coefficients obtenus
plot(betaLASSO)
# on les ordonne en valeurs absolues pour 
# retenir les plus significatifs 
plot(sort(abs(betaLASSO)))
sort(abs(betaLASSO))[156:160]
label5=which(abs(betaLASSO)>2)
# de quelles variabes s'agit-il ? 
colnames(X[,label5])
# Lasso n'a ps retenu film10 qui est très corrélée à film8 car il pénalise les 
# corrélation 
# Il a retenu les autres de Ridge 
# Si on veut garder les 22 de Lasso 
sort(abs(betaLASSO))[139:160]
label22=which(abs(betaLASSO)>sort(abs(betaLASSO))[138])
colnames(X[,label22])
 [1] "Film.3"     "Film.6"     "Film.8"     "Film.9"     "Film.10"   
 [6] "Film.12"    "Film.13"    "Serie.8"    "Serie.9"    "Serie.10"  
[11] "Serie.16"   "Serie.20"   "Sport.7"    "Sport.10"   "Sport.11"  
[16] "Sport.12"   "Sport.15"   "Sport.20"   "Science.11" "Jeux.6"    
[21] "Jeux.11"    "Music.13"  
# On pourrait comparer les chaînes les plus impotantes pour Ridge et LASSO 
# (et comprendre pourquoi il y a d'éventuelles différences)

# On pourrait faire de l'enet avec par exemple alpha=0.5 
resENET=glmnet(X,Y,family=gaussian,alpha=0.5)

# Pour finir il faut maintenant faire une r�gression classique avec 
# les meilleures cha�nes s�lectionn�es par Ridge ou LASSO
# on va faire une sélection automatique sur les 22 variables pré-sélectionnées 
datanew=data.frame(cbind(Y,X[,label22]))
model22=step(lm(Y~.,data= datanew))
# on garde 20 variables !! 
# et sinon les 6 de Ridge sont significatives 
model6=lm(Y~X[,label6])
summary(model6)

# On a un modèle simple avec 6 variables qui fonctionne
# On a un modèle plus complexe avec 20 variables, qui est meilleur (R2 ajusté meilleur) 
# Il faudrait cependant les comparer en les entrainant sur un jeu de 
# données training et en comparant les résidus sur un jeu test

# Mais il nous manque le jeu de données initiales pour pouvoir faire 
# interpréter et prédire... 
 
-------------------------------------------------------------------


 









