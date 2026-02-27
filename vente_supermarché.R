library(questionr)
library(corrplot)



ventes<- read.csv("C:/Users/anohs/Downloads/PowerBI/supermarket_sales - Sheet1.csv")
View(ventes)
print(ventes)
summary(ventes)
lapply(ventes,summary)# même fonction que summary
questionr::freq.na(ventes)
describe(vente)

vente<-ventes
vente$Invoice.ID<-NULL
vente$Unit.price<-NULL
vente$Tax.5.<-NULL
vente$Date<-NULL
vente$Time<-NULL
vente$cogs<-NULL
vente$gross.margin.percentage<-NULL
vente$gross.income<-NULL

View(vente)
unique(vente$Rating)
sort(unique(vente$Rating))
vente$note<-"mauvais"
vente$note[vente$Rating>4.9]<-"pas_mal"
vente$note[vente$Rating>6.9]<-"bien"
vente$Rating<-NULL
unique(vente$City)
str(vente)
freq(vente$Gender)
freq(vente$Customer.type)
freq(vente$Branch)# il y a eu plus de client en secteur A
freq(vente$Product.line)

vente$Customer.type<-factor(vente$Customer.type)
vente$Customer.type<-relevel(vente$Customer.type,ref = "Menber") #pour dire que l'individu 1 est menbre de l'entreprise(menber=1 normal=2)

vente$Branch<-factor(vente$Branch,labels = c("A","B","C")) 
vente$Branch<-relevel(vente$Branch,ref = "A") #pour dire que le 1er secteur est l secteur A 

vente$City<-factor(vente$City,labels = c("Yangon","Naypyitaw","Mandalay")) 
vente$City<-relevel(vente$City,ref = "Yangon") #pour dire que le 1er secteur est l secteur A 

vente$Gender<-factor(vente$Gender,labels = c("Female","Male")) 
vente$Gender<-relevel(vente$Gender,ref = "Female") #pour dire que l'individu 1 est une femme

vente$Payment<-factor(vente$Payment,labels = c("Cash","Credit card","Ewallet")) 
vente$Payment<-relevel(vente$Payment,ref = "Ewallet") #pour dire que l'individu utilise un chèque

vente$Product.line<-factor(vente$Product.line,labels = c("Electronic accessories","Fashion accessories","Food and beverages","Health and beauty","Home and lifestyle","Sports and travel")) 
vente$Product.line<-relevel(vente$Product.line,ref = "Health and beauty") #pour dire que l'individu 1 est une femme
levels(vente$Product.line)

vente$note<-factor(vente$note,labels = c("mauvais","pas_mal","bien")) 
vente$note<-relevel(vente$note,ref = "bien") #pour dire que l'individu 1 est une femme

#nbre d'achat des catégories de produit  par sexe
table(vente$Product.line, vente$Gender)
table(vente$Product.line, vente$note)

#nombre de client par secteur
freq(vente$Branch)# il y a eu plus de client en secteur A
freq(vente$City)# il y a eu plus de client en secteur A

#nbre de produit par secteur
ns=tapply(X=vente$Quantity,INDEX = vente$Branch, FUN = sum)
ns
#nbre de produit par ville
nv=tapply(X=vente$Quantity,INDEX = vente$City, FUN = sum)
nv
#CA par secteur
ca=tapply(X=vente$Total,INDEX = vente$Branch, FUN=sum)
ca# on remarque que le secteur C a le plus grand chiffre d'affaire 
#cherchons à savoir quel produit est le plus vendu en secteur C
freq(vente$Product.line)# les produits achetés par les clients sont  les produits de la catégorie food
#la catégorie food attire plus de monde
#nbre de produit acheté par catégorie
nc=tapply(X=vente$Quantity,INDEX = vente$Product.line, FUN = sum)
nc# on remarque que la catégorie Fashion accesories à plus de demande que les autres catégories
 # ZOOM sur le secteur C => naypyitaw
c<- subset(vente, Branch == "C")
c
c$Branch<-NULL
#nbr produit le plus vendu en secteur c
npc=tapply(X=c$Quantity,INDEX = c$Product.line, FUN=sum)
npc#on remarque que les produits les plus vendus sont de type health and beauty 
table(c$Product.line, c$note)
table(c$Product.line, c$Payment)

##Qu'est ce qui augmente le chiffre d'affaire? le nbre de produit acheté, le type du produit,les notes attribué, le sex des clients, le moyen de paiement,le prix ou le type de client
#etudions la cor et cov
# tableau de covariance
cov(cbind(c$Customer.type,c$Gender,c$Product.line,c$note,c$Quantity,c$Payment,c$Total),use = "pairwise.complete.obs")#pas nécessaire d'utiliser use car on n'a pas de valeur manquante
#tableau de correlation
#interprètation:
matrice=cor(cbind(c$Customer.type,c$Gender,c$Product.line,c$Quantity,c$Total,c$Payment,c$note),use = "pairwise.complete.obs")
matrice
corrplot(matrice, method = "circle")

nuage_pts=pairs(c[,3:9])
print(nuage_pts)
##### je dois transformer mes données en variable binaire pour pouvoir les utiliser

summary(c)

c$Customer.type_normal<-0
c$Customer.type_normal[c$Customer.type=="Member"]<-1

c$Customer.type_menber<-0
c$Customer.type_menber[c$Customer.type=="Normal"]<-1

c$Gender_f<-0
c$Gender_f[c$Gender=="Male"]<-1

c$Gender_g<-0
c$Gender_g[c$Gender=="Female"]<-1

c <- mutate(c,
            Gender_g = ifelse(Gender=="Male", 1,0),
            Gender_f = ifelse(Gender=="Female", 1,0))

c$Product_Health_beauty<-0
c$Product_Health_beauty[c$Product.line=="Health and beauty"]<-1

c$Product_Electronic<-0
c$Product_Electronic[c$Product.line=="Electronic accessories"]<-1














































res.ca = CA(vente[,6:7],graph = FALSE)
print(res.ca)
eig.val <- get_eigenvalue(res.ca)
eig.val
























































































library(gplots)
#tableau
dt <- as.table(as.matrix(vente))
dt
#2. Graph
balloonplot(t(dt), main ="vente", xlab ="", ylab="", label = FALSE,
            show.margins = FALSE)



#*******************************
# ACP avec la procedure princomp
#*******************************

#centrage et reduction des donnees --> cor = T
#=> il faut que les donn?es soient comparables

#calcul des coordonn?es factorielles --> scores = T

#install.packages("stat")


acp.vente <- PCA (vente [,6:7],graph = F)
#print
print(acp.vente)
#summary
print(summary(acp.vente))# ecart type et proportion cumulatifs du pouvoir e
#quelques proprietes associees a l'objet : la liste des infirmations utilisables par la suite 
print(attributes(acp.vente))

##princomp() Description
#sdev	: l'?cart type des composantes principales
#loadings : 	Matrice.loading des variables (les colonnes sont les vecteurs propres)
#center :	Moyenne des variables
#scale	: Ecart type des variables
#scores :	Coordonn?es des individus (observations).


#*************************
#**** val. propres *******
#*************************

#obtenir les variances associees aux axes c-a-d les valeurs propres
val.propres <- acp.vente$sdev^2
print(val.propres)


toto2 <- acp.autos$loadings#chaq dimensio,
print(toto2)
#scree plot (graphique dit "des ?boulis" des valeurs propres)
# => permet de s?lectionner le nombre de dimensions ? prendre en compte
plot(1:6,val.propres,type="b",ylab="Valeurs propres",xlab="dimensions",main="Contribution de chaque dimension")
#type b pour les ronds eple la 1ere variable expliq 4 de la var la 2e 1 de la var

#1er axe contient comme info :
#4.4209/6=0.736809677 valeur=inertie expliqu?e par le 1er axe sur l'inertie totale
#2e axe : 0.8561/6=0.142677048
# les 2 premiers axes contiennent 88 % de l'info

# Axes  	Valeurs   Diff?rence	  % explicatif	% cumul?  B?ton 
#         propres	                                        bris?
# 1 	    4,420858	  3,564796  	73,68%      	73,68%    2,45
# 2	      0,856062  	0,482996  	14,27%      	87,95%    1,45
# 3 	    0,373066  	0,159144  	6,22%       	94,17%    0,95
# 4 	    0,213922  	0,121121  	3,57%       	97,73%    0,62
# 5 	    0,092801	  0,049511  	1,55%       	99,28%    0,37
# 6 	    0,04329 		            0,72%       	100,00%   0,17
# Tot     6		                    100,00%	


#S?lection du nb de dimensions
#1) le b?ton bris? = suppose que l'inertie est r?partie al?atoirement sur les axes,
#la distribution des v.p. suivrait la loi des ? b?tons bris?s ?.
#=> b1=1/1+1/2+1/3+1/4+1/5+1/6=2.45 ;
#=> b2=1/2+1/3+1/4+1/5+1/6=1.45
# Seulement la dimension 1
# si valeur propre plus elevé alors il a repartition uniforme 
#donc une seule dimension arrive à expliquer largement l'inertie totale 

#diff?rence d1-d2=3.564796

#2?me m?thode seuil = R?gle de Karlis-Saporta-Spinaki : rendre la règle
#kl seuil pour selectionner les dimensions
#plus stricte en tenant compte des caract?ristiques (n et p) des donn?es.
#seul = 1+2sqr((dimension-1)/(nb d'obs-1))=1+2sqr((6-1)/(18-1)) => 2.08465 pour la 1ere dim
#6 dimensions

#intervalle de confiance des val.propres ? 95% (Saporta, page 172)
val.basse <- val.propres * exp(-1.96 * sqrt(2.0/(n-1)))
val.haute <- val.propres * exp(+1.96 * sqrt(2.0/(n-1)))


#tableau
tableau <- cbind(val.basse,val.propres,val.haute)
tableau

#print(tableau)

colnames(tableau) <- c("B.Inf.","Val.","B.Sup")
print(tableau,digits=3)



#*************************************************
#coordonnees des variables sur les axes factoriels
#*************************************************

#**** correlation variables-facteurs ****
c1 <- acp.autos$loadings[,1]*acp.autos$sdev[1]
c2 <- acp.autos$loadings[,2]*acp.autos$sdev[2]
#affichage ; cbind est un merge des 2 tables c1 et c2
correlation <- cbind(c1,c2)
print(correlation,digits=2)

#carres de la correlation
print(correlation^2,digits=2)

#cumul carres de la correlation
print(t(apply(correlation^2,1,cumsum)),digits=2)

#*** cercle des correlations - variables actives ***
plot(c1,c2,xlim=c(-1,+1),ylim=c(-1,+1),type="n");abline(h=0,v=0);text(c1,c2,labels=colnames(autos.actifs[,2:7]),cex=0.75);symbols(0,0,circles=1,inches=F,add=T)
#elles vont tous dans la direction de la dimm1

#Commentaire : On observe (axe 1 : 74%) un ? effet taille ? marqu? =
# encombrement/gamme ? des v?hicules
# aussi (axe 2 : 14%), une caract?risation par les performances (sportivit?).


#***************************************************************
#*** projection des individus dans le premier plan factoriel ***
#***************************************************************

#l'option "scores" demande dans princomp est tres important ici

plot(acp.autos$scores[,1],acp.autos$scores[,2],type="n",xlab="Comp.1 - 74%",ylab="Comp.2 - 14%")
abline(h=0,v=0)
text(acp.autos$scores[,1],acp.autos$scores[,2],labels=autos.actifs$Modele,cex=0.75)



#**************************************************************************************
#*** representation simultan?e : individus x variables 
#**************************************************************************************

biplot(acp.autos,cex=0.75)
abline(h=0,v=0)


#**************************************
#*** cosinus carre des individus actifs
#**************************************

#calcul du carre de la distance d'un individu au center de gravite
d2 <- function(x){return(sum(((x-acp.autos$center)/acp.autos$scale)^2))}
#appliquer a l'ensemble des observations
all.d2 <- apply(autos.actifs[,2:7],1,d2)
#cosinus^2 pour une composante
cos2 <- function(x){return(x^2/all.d2)}
#cosinus^2 pour l'ensemble des composantes retenues (les 2 premieres)
all.cos2 <- apply(acp.autos$scores[,1:2],2,cos2)
print(all.cos2)



# Les v?hicules se caract?risent par l'encombrement (axe 1, illustr?s par les v?hicules {9, 10, 13}) 
# et la performance (axe 2, avec surtout {1, 2, 11}). 
# les v?hicules {6, 16 et 5} sont mal repr?sent?s sur les q = 2 
# premi?res composantes parce qu'ils ne se distinguent ni par l'encombrement (proche de la moyenne)
# ni par la performance (se situent dans la moyenne). 



#**************************************
#*** contributions des individus actifs
#**************************************

#contributions a une composante - calcul pour les 2 premieres composantes
all.ctr <- NULL
for (k in 1:2){all.ctr <- cbind(all.ctr,100.0*(1.0/n)*(acp.autos$scores[,k]^2)/(acp.autos$sdev[k]^2))}
print(all.ctr)

#on retourve les m?mes individus (v?hicules)

#***************************************
# traitement des variables illustratives
#***************************************

#*******************************************************************************************
#calcul des coordonnees des variables illustratives continues sur le cercle des correlations

#transformer en valeur numerik pour placer sur des axes
autos.illus$fini_num2 <- 1
autos.illus$fini_num2[autos.illus$FINITION=='2_B'] <- 2
autos.illus$fini_num2[autos.illus$FINITION=='3_TB'] <- 3


#premier axe
ma_cor_1 <- function(x){return(cor(x,acp.autos$scores[,1]))}
s1 <- sapply(autos.illus[,2:4],ma_cor_1)
#second axe
ma_cor_2 <- function(x){return(cor(x,acp.autos$scores[,2]))}
s2 <- sapply(autos.illus[,2:4],ma_cor_2)
#position sur le cercle
plot(s1,s2,xlim=c(-2,+2),ylim=c(-2,+2),type="n",main="Variables illustratives",xlab="Comp.1",ylab="Comp.2")
abline(h=0,v=0)
text(s1,s2,labels=colnames(autos.illus[2:4]),cex=1.0)
symbols(0,0,circles=1,inches=F,add=T)
#representation simultan?e
plot(c(c1,s1),c(c2,s2),xlim=c(-1,+1),ylim=c(-1,+1),type="n",main="Variables illustratives",xlab="Comp.1",ylab="Comp.2")
text(c1,c2,labels=colnames(autos.actifs[,2:7]),cex=0.5)
text(s1,s2,labels=colnames(autos.illus[2:4]),cex=0.75,col="red")
abline(h=0,v=0)
symbols(0,0,circles=1,inches=F,add=T)


#la repr?sentaion simultanée est plus instructive. La forte corr?lation entre une variable illustrative
# et un axe est d'autant plus interressante que la variable n'a pas particip?e ? la construction de l'axe.
# le rapport poids puissance n'est pas li? au positivement avec le poids parce que les voitures lourdes
# sont comparativement les plus puissantes.















