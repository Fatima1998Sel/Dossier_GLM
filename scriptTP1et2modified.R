# TP  Logistique 
# Ici on a un pb de dimension 
# plus de variables que d'observations 
# => le maximum de vraisemblance n'est pas unique 
# => pas d'estimation des beta 
# Deux solutions : 
# 1/ on r�duit le nombre de variables
# 2/ on fait de la r�gression p�nalis�e (Ridge, LASSO, Elasticnet)

# chargement des donn�es 
den = read.table("telelogit.txt", sep=" ",header=T)
summary(den)
dim(den)
# Y = variable � expliquer = satisfaction (oui = 1, non =0)
Y=as.vector(den[,1])
X=as.matrix(den[,2:161])
# on peut changer X en scale(X) pour normaliser les X 
# ici on ne peut utiliser directement un modèle logistique
# On va donc sélectionner des données par ridge, lasso, ou enet. 
###############################################################
# RIDGE 
# On r�alise une validation crois�e pour choisir le meilleur param�tre Ridge
# on utilise le package glmnet
# on d�marre avec 100% RIDGE <=> alpha= 0
library(glmnet)
# validation crois�e (cv = cross validation)
# Y ~ Bernoulli (0 ou 1, avec par défaut un lien logistique) 
# cv.glmnet va calculer les erreurs de prédictions par CV 
# pour une grille de valeurs du paramètre Ridge 
# donc pour décider quel paramètre choisir 
# on va tout simplement prendre celui qui minimise les erreurs 
rescv=cv.glmnet(X,Y,family=binomial,alpha=0) 
plot(rescv)
# Le lambda doit être cherché un peu plus à droite 
# On fait une boucle pour stabiliser 
lambda=0
for (i in 1:10)
{
rescv=cv.glmnet(X,Y,family=binomial,alpha=0,lambda=c(5:500)/50) 
lambda=lambda+rescv$lambda.min
}
lambdaRidge=lambda/10
lambdaRidge
# on r�alise une seule r�gression ridge avec le lambda s�lectionné
resRidge=glmnet(X,Y,family=binomial,alpha=0,lambda=lambdaRidge)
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
sort(abs(betaRidge))[151:160]
label10=which(abs(betaRidge)>sort(abs(betaRidge))[150])
label9Ridge=which(abs(betaRidge)>sort(abs(betaRidge))[151])
# de quelles variabes s'agit-il ? 
colnames(X[,label10])
 [1] "Film.18"   "Serie.8"   "Serie.16"  "Sport.5"   "Sport.20"  "Science.7"
 [7] "Jeux.1"    "Jeux.17"   "Music.13"  "Music.18" 
# LEs coefficients associ�s sont tous positifs
# regardons les corrélations des variables sélectionnées 
cor(X[,label10],X[,label10])
# Les chaînes de musique sont très corrélées 

boxplot(betaRidge)
plot(density(betaRidge))

# Ici difficile de sélectionner des variables, si ce n'est Musique8 


# Comparons maintenant avec LASSO 
# Il suffit de recommencer avec alpha=1
# alpha = 1 <=> 100 LASSO <=> le lambda sera le lambda LASSO
# Visualisation du path (le chemin LASSO) 
path = glmnet(X,Y,family=binomial,alpha=1)
plot(path)
# validation crois�e 
rescv=cv.glmnet(X,Y,family=binomial,alpha=1) 
plot(rescv)
# boucle pour stabiliser le lambda 
lambda=0
for (i in 1:10)
{
res=cv.glmnet(X,Y,family=binomial,alpha=1) 
lambda=lambda+res$lambda.1se
}
lambdaLasso=lambda/10
lambdaLasso 
# on n'a pas choisi le lambda.min qui minimise le rmse (ou ici la déviance)
#  on aurait alors trop de coefficients non nulles
# Donc on garderait alors trop de variables (environ 50) 
# On préfère prendre un lambda plus grand, 
# pour sélectionner moins de variables
# on a choisi alors le lambda.1se = lambda.min + se(lambda.min) 
# 1se = one standard deviation en plus du lambda.min 


# on r�alise une r�gression LASS0 avec le lambda s�lectionn�
resLASSO=glmnet(X,Y,family=binomial,alpha=1,lambda=lambdaLasso)
# on va regarder les coefficients retenus 
# on ne s'int�resse pas � la constante # on enl�ve la constante 
betaLASSO=coef(resLASSO)[-1]
length(betaLASSO)
# on fait un plot des coefficients obtenus
plot(betaLASSO)
# on les ordonne en valeurs absolues pour 
# retenir les plus significatifs 
plot(sort(abs(betaLASSO)))
sort(abs(betaLASSO))[152:160]
label9Lasso=which(abs(betaLASSO)>abs(betaLASSO)[151])
# de quelles variabes s'agit-il ? 
colnames(X[,label9Lasso])
# On compare à celles de Ridge
colnames(X[,label9Ridge])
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

# Pour finir il faut maintenant faire une r�gression logistique avec 
# les meilleures cha�nes s�lectionn�es par Ridge et LASSO
logRidge=glm(Y~X[,label9Ridge],family=binomial)
logLasso=glm(Y~X[,label9Lasso],family=binomial)
# On va comparer les courbes ROC et l'AUC des deux modèles
summary(logRidge)
summary(logLasso)
# En termes d'AIC ce serait LASSO qui gagne (149.46 < 165.26)
# Regardons les courbes ROC 

library(pROC)
predRidge=predict(logRidge,type="response")
predLasso=predict(logLasso,type="response")
curveRidge=roc(Y,predRidge)
curveLasso=roc(Y,predLasso)
par(mfrow=c(2,1))
plot.roc(curveRidge)
plot.roc(curveLasso)
curveRidge
curveLasso
# Conclusion : Lasso a une aire sous la courbe (légèrement) plus grande
# et donc il l'emporte sur Ridge. 
# Il a une meilleure prédiction globale. 






# on va faire une sélection automatique sur les 9 variables pré-sélectionnées 
datanewRidge=data.frame(cbind(Y,X[,label9Ridge]))
datanewLasso=data.frame(cbind(Y,X[,label9Lasso]))
modelRidge=step(glm(Y~.,data= datanewRidge))
modelLasso=step(glm(Y~.,data= datanewLasso))

summary(modelRidge)
summary(modelLasso)

# Ce ne sont pas les même modèles finaux, et LAsso semble l'emporter à chaque fois. 
 
# Si on veut faire une comparaison plus rigoureuse entre Lasso et Ridge
# il faut prendre un jeu de training (par ex. 100 observations) 
# et un jeu de données test (par ex. 50 observations) 
# et calculer les AUC sur le jeu de données test. 
# et même le refaire plusieurs fois (et prendre la moyenne des AUC) 

# Pour finir, analysons les effets des X sur Y dans le modèle obtenu par LAsso 

Music13 est la var la plus significative. 
Une augmentation  d'une unité fait accroître P(Y=1), plus préciment le rapport 
(le ratio) P(Y=1)/P(Y=0) est multiplié par exp(0.13672)=1.14. 
Donc une augmentation de 14% de ce ratio. 


# REMARQUE IMPORTANTE 
# Il faudrait un �chantillon test et un �chantillon d'apprentissage 
# sur l'apprentissage => on estime les param�tres 
# sur le test on d�cide du meilleur mod�le 
# Ainsi on aurait calcul� l'AUC sur le test (et non sur le training) 


# TP  : R�gression de Poisson (et n�gative binomiale) 
# Encore une fois on a p>n (car p=2*75=150 et n=100)
 
den2=read.table("achat.txt",sep=" ", header=T)
summary(den2)
dim(den2)
Y=den2[,1]
X=as.matrix(den2[,2:151])
hist(Y)
# Attention : Y n'est pas censée suire une loi de Poisson
# Elle est dans la famille de Poisson (ce sont des lois de Poisson différentes 
# suivant les valeurs des X) 
# Y est une variable de comptage. C'est le nombre d'achats. 
max(Y)
min(Y)

# On commence une régression LASSO 
# Il suffit de prendre alpha=1
# alpha = 1 <=> 100 LASSO <=> le lambda sera le lambda LASSO
# Visualisation du path (le chemin LASSO) 
library(glmnet)
path = glmnet(X,Y,family=poisson,alpha=1)
plot(path)
# validation crois�e 
rescv=cv.glmnet(X,Y,family=poisson,alpha=1) 
plot(rescv)
# boucle pour stabiliser le lambda 
lambda=0
for (i in 1:10)
{
res=cv.glmnet(X,Y,family=poisson,alpha=1) 
lambda=lambda+res$lambda.1se
}
lambdaLasso=lambda/10
lambdaLasso 
# on n'a pas choisi le lambda.min qui minimise le rmse (ou ici la déviance)
#  on aurait alors trop de coefficients non nulles
# Donc on garderait alors trop de variables (environ 50) 
# On préfère prendre un lambda plus grand, 
# pour sélectionner moins de variables
# on a choisi alors le lambda.1se = lambda.min + se(lambda.min) 
# 1se = one standard deviation en plus du lambda.min 
# on r�alise une r�gression LASS0 avec le lambda s�lectionn�
resLASSO=glmnet(X,Y,family=poisson,alpha=1,lambda=lambdaLasso)
# on va regarder les coefficients retenus 
# on ne s'int�resse pas � la constante # on enl�ve la constante 
betaLASSO=coef(resLASSO)[-1]
length(betaLASSO)
# on fait un plot des coefficients obtenus
plot(betaLASSO)
# on les ordonne en valeurs absolues pour 
# retenir les plus significatifs 
plot(sort(abs(betaLASSO)))
sort(abs(betaLASSO))[138:150]
label13Lasso=which(abs(betaLASSO)>sort(abs(betaLASSO))[137])
# de quelles variabes s'agit-il ? 
colnames(X[,label13Lasso])


# On compare à Ridge : 
rescv=cv.glmnet(X,Y,family=poisson,alpha=0,lambda=seq(1,10,0.5)) 
plot(rescv)
lambda=0
for (i in 1:10)
{
res=cv.glmnet(X,Y,family=poisson,alpha=0,lambda=seq(1,10,0.5)) 
lambda=lambda+res$lambda.min
}
lambdaRidge=lambda/10
lambdaRidge 
resRidge=glmnet(X,Y,family=poisson,alpha=0,lambda=lambdaRidge)
# on va regarder les coefficients retenus 
# on ne s'int�resse pas � la constante # on enl�ve la constante 
betaRidge=coef(resRidge)[-1]
length(betaRidge)
# on fait un plot des coefficients obtenus
plot(betaRidge)
# on les ordonne en valeurs absolues pour 
# retenir les plus significatifs 
plot(sort(abs(betaRidge)))
sort(abs(betaRidge))[138:150]
label13Ridge=which(abs(betaRidge)>sort(abs(betaRidge))[137])
# de quelles variabes s'agit-il ? 
colnames(X[,label13Ridge])
colnames(X[,label13Lasso])

# R�gression de Poisson avec les sélections Ridge et Lasso
# ATTENTION ! 
# vous avez oublié de normaliser les covariables pour 
# la sélection LASSO ou Ridge 
# Maintenant pour le modèle final et l'interprétation on revient 
# aux données initiales 
# on fait une sélection basée sur l'AIC 
# Pour la  sélection LASSO
resLasso=glm(Y~.,data=as.data.frame(X[,label13Lasso]),family=poisson)
resLasso=step(resLasso)
summary(resLasso)
# Pour la sélection Ridge 
resRidge=glm(Y~.,data=as.data.frame(X[,label13Ridge]),family=poisson)
resRidge=step(resRidge)
summary(resRidge)
# Comparaiosn en termes d'AIC
# L'AIC du modèle issu de  LASSO < AIC du modèle issu de Ridge 
# donc LASSO semble meilleur 
  
# Interprétation 
# On revient aux variables initiales 
summary(resLasso)
On s'aperçoit que pour une augmentation de une unité sur Forum6 
on a E(Y) qui est multipliée par exp(beta(forum6)) = exp(0.25982) = 1.30 
(= means ratio associé à forum6). 
Donc une augmentation de la moyenne des achats de 30%
 


# Etude de la surdisperion du modèle obtenu par Lasso 
# Calcul des r�sidus de Pearson 
residu=residuals(resLasso,type="pearson")
# somme des résidus de Pearson au carré 
D=sum(residu^2)
# Calcul de l'indicateur de surdisperion 
# phi=D/(n-p) # Indicateur de surdisperion
# avec n=100, et p=13 (avec la constante)
phi=D/(100-13)
# en gros, � partir de 1.5 c'est surdispers�... 
phi
# on trouve 1.29 => c'est très peu surdispersé 
# Une solution si c'était plus dispersé : 
# régression binomiale n�gative 
library(MASS)
resNB=glm.nb(Y~.,data=as.data.frame(X[,label13Lasso]))
step(resNB)
resNB=step(resNB)
summary(resNB)
# on pourrait enlever les variables non significatives... 
# V�rifions la surdispersion 
residu2=residuals(resNB,type="pearson")
D2=sum(residu2^2)
phi2=D2/(100-13) # Indicateur de surdisperion
phi2
phi