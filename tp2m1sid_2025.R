######### Préparation des données ######
library(tidyverse)
Z=read.table(file.choose(), sep=";", header=TRUE)
Z
y = filter(Z, Issue=="Decede")
head(y)
tail(Z)
head(Z)
summary(Z)
### Transformation en facteurs des variables qualitatives
for (i in 2:12) { Z[,i]=as.factor(Z[,i])}
summary(Z)
### Correction des variables AntPath et Visite14
levels(Z[,9])=c("NON","NON","NON","OUI","OUI")
levels(Z[,9])
summary(Z[,9])
levels(Z[,11])=c("NON","NON", "OUI")
levels(Z[,11])
summary(Z[,11])
### Découpage de la variabe Age
hist(Z[,1],main="Distribution de l'Age", col="darkred")
Z[,1]=cut(Z[,1],breaks=c(min(Z[,1])-0.1,20,40,60,80,max(Z[,1])+0.1),labels=c("a:-20","a:20-40","a:40-60","a:60-80","a:+80"))
summary(Z[,1])
### Regroupement de la variable Province ########
v=rep(NA,length(Z[,3]))
for (i in 1: length(Z[,3])) { if (Z[,3][i]=="RM-Dakar") v[i]="RM-Dakar"
                               else v[i]="Autre" }
v=as.factor(v)
summary(v)
### Remplacement de Province
Z[,3]=v

summary(Z)

######## ACM ###################
library(FactoMineR)
r=MCA(Z, quali.sup=12, ncp =10)
summary(r)
r$var$coord
head(r$ind$coord)
head(r$var$coord)
r$var$coord
###### MANOVA  #############
A=data.frame(cbind(Z,r$ind$coord))
head(A)
# fit=manova(r$ind$coord~.,A )
fit=manova(r$ind$coord~Issue, A)
summary(fit, test="Wilks")
## Le test de Wilks donne une valeur de 0.69 avec une p-value< 0.05. 
## Donc les Dim1,..., Dim5 sont globalement discriminantes.
### Pour avoir les dimensions les plus significatives on exécute la commande:
summary.aov(fit)
### Les Dim 2,3, 5, 7 et 9 sont les plus significatives. On réalise l'AFD sur ces trois dimensions

##### ADL et Taux de mal classés ####
Y=r$ind$coord[,c(2,3,5,7,9)]
head(Y)
library(MASS)
res=lda(Y, Z[,12])
res
summary(res)
d=res$scaling # coefficients des variables discr associés aux variables explicatives
d
M=r$var$coord[, -c(1,4,6,8,10)] # Coordonnées des modalités sur les trois dimensions
head(M)
score=M%*%d
score
plot(res)
### Prédiction d'un individu donné
e=Y[1,]
e=Y[212,]
e=Y[100,]
w=Y[14950,]
predict(res,w)$class
Z[14950,]
#### calcul du taux de mal classés avec la régle de validation croisée
prev=lda( Y, Z[,12],CV=TRUE)$class
table(prev, Z[,12])
tau=sum(prev!=Z[,12])/nrow(Z)
tau
## Le taux de bien classés est faible de l'ordre 1.22%. 
## Donc la règle d'affectation est très satisfaisante. Mais il y a un problème de déséquilibre des deux classes
taux=sum(prev==Z[,12])/nrow(Z)
taux
