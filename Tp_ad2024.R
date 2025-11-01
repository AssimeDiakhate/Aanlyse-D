tab=read.table(file.choose(), sep=";", header=TRUE)
head(tab)
summary(tab)
tab[,8]=as.factor(tab[,8])
summary(tab[,8])
library(MASS)
rst=lda(tab[,2:7],tab[,8])
rst
plot(rst, col=as.numeric(tab[,8]))
predict(rst, tab[,2:7])$class
prev=lda(tab[,2:7],tab[,8], CV=TRUE)$class
table(prev,tab[,8])
tau=sum(prev!=tab[,8])/nrow(tab)
tau

## Définition d'une règle empirique de classement

nd=data.frame(QTSEM=45,QTENG=50,EVAPO=602,PRECI=373,JR_CROISS=122,RDT=600)
predict(rst,nd)$class
X=tab[,2:7]
v=rep(NA,6)
for(i in 1:6) {
v[i]= ( nd[[i]]- mean(X[,i]) )
}
v
Z1=sum(rst$scaling[,1]%*%v)
Z1

