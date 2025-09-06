####################  Etape 1: Conception et d?finition des donn?es   #########################

#Thématique : Fuzzy Logic and AI-driven Decision Support Systems
#Problématique : Comment la logique floue contribue-t-elle à l’évolution des systèmes d’aide à la décision basés sur l’IA ?
#La population: Les ?tudiants de l'ENSA de 1?re-ann?e cycle ing?nieur en g?nie informatique
# Guide d'entretien et etude documentaire
#MCD et MCR
#Formulation des hypotheses possibles ;

#** H1 :           #La formation influence l'int?gration des etudiant au march? de travail .*
#** H2 :           #La classe sociale du candidat affecte ces chances pour d?crocher un travail .*
#** H5 :           #la fili?re influence l'integration au march? du travail .*


#Questionnaire

#Remarque :

#Notre population est connue dont on dispose de ses caract?ristiques, on a opt? pour
#les m?thodes : probabilistes,al?atoires et stratifi? pour l'?laboration de l'?chantillon


###################### Etape 2:Collecte des donn?es  #########################
#Administration du questionnaire 
#Importation des donnees:

library(readxl)
data <- read_excel("H:/Python_IA/Lectures/Etudes statistiques/da.xlsx")
View(data)

###################### Etape 3: Pre-traitement des donn?es #######################

#3.1.conversion :
#3.1.1 conversion :codification of variables


names(data)[3]="age"
names(data)[5]="Filiere"
names(data)[6]="item1"
names(data)[7]="item2"
names(data)[8]="item3"
names(data)[9]="item4"
names(data)[10]="item5"
names(data)[11]="item6"
names(data)[12]="item7"
names(data)[13]="item8"
names(data)[14]="item9"
names(data)[15]="item10"
names(data)[16]="item11"
names(data)[17]="item12"
names(data)[18]="item13"
names(data)[19]="item14"
names(data)[20]="item15"
names(data)[21]="item16"
names(data)[22]="item17"
names(data)[23]="item18"
names(data)[24]="item19"
names(data)[25]="item20"
names(data)[26]="item21"
data <-data[,-28]
#data=data.frame(data,'item8')

#3.1.2 conversion :codification du contenu
if(!is.character(data$Genre))
{
  data$Genre=as.character(data$Genre)
}
if(!is.factor(data$Genre))
{
  data$Genre=as.factor(data$Genre)
}
#Quanification de la Filiere

if(is.character(data$Filiere))
{
  for(i in 1:length(data$Filiere)){
    if(data$Filiere[i] == "G.Info"){
      data$Filiere[i] = "1"      
    }
    if(data$Filiere[i] == "G.Indus"){
      data$Filiere[i] = "2"
    }
        if(data$Filiere[i] == "Réseaux et Telecom"){
      data$Filiere[i] = "3"
    }
    
    if(data$Filiere[i] == "G.Meca"){
      data$Filiere[i] = "4"
    }
    
    if(data$Filiere[i] == "G.Ele (SE)"){
      data$Filiere[i] = "5"
    }
    if(data$Filiere[i] == "G.Ele (ER)"){
      data$Filiere[i] = "6"
    }
    
    if(data$Filiere[i] == "G.Civil"){
      data$Filiere[i] = "7"
    }
  }
}
#Quanification du niveau d'étude
if(is.character(data$`Niveau d'étude`))
{
  for(i in 1:length(data$`Niveau d'étude`)){
    if(data$`Niveau d'étude`[i] == "CI2" ||  is.na(data$`Niveau d'étude`[i]) ){
      data$`Niveau d'étude`[i] = "1"      
    }
    else{
      data$`Niveau d'étude`[i] = "2"
    }  }}
#la  fonction Codifcation sera utilisee pour quantifier item1..item21 :

Codifcation<-function(item){
    return (item=as.integer(item))
}
#appelle de la fonction Codifcation ;

data$item1<-Codifcation(data$item1)
data$item2<-Codifcation(data$item2)
data$item3<-Codifcation(data$item3)
data$item4<-Codifcation(data$item4)
data$item5<-Codifcation(data$item5)
data$item6<-Codifcation(data$item6)
data$item7<-Codifcation(data$item7)
data$item8<-Codifcation(data$item8)
data$item9<-Codifcation(data$item9)
data$item10<-Codifcation(data$item10)
data$item11<-Codifcation(data$item11)
data$item12<-Codifcation(data$item12)
data$item13<-Codifcation(data$item13)
data$item14<-Codifcation(data$item14)
data$item15<-Codifcation(data$item15)
data$item16<-Codifcation(data$item16)
data$item17<-Codifcation(data$item17)
data$item18<-Codifcation(data$item18)
data$item19<-Codifcation(data$item19)
data$item20<-Codifcation(data$item20)
data$item21<-Codifcation(data$item21)
data$`Niveau d'étude`<-Codifcation(data$`Niveau d'étude`)
data$Filiere<-Codifcation(data$Filiere)



if(is.character(data$age)){
  data$age=as.numeric(data$age)
}

#3.2 Nettoyage
  #3.2.1 traitement des valeurs aberrantes:
boxplot.stats(data$age)$out
for (out in boxplot.stats(data$age)$out) {
  for (i in 1:length(data$age)) {
    if(data$age[i]==out && !is.na(data$age[i])){
      data$age[i]=NA
    }
  }
}

#3.2.2 valeurs manquantes:

print('Type de traitement des NA :')
pourcentage=sum(is.na(data$age))/length(data$age)

#On a  3 cas: realimenter ,estimer,supprimer
if(pourcentage<0.05 && (length(data$age)-sum(is.na(data$age))>=139)){
  print("supprimer")
  for (i in 1:length(data$age)) {
    if(is.na(data$age[i])){
      data= data[-i,]
    }
  }
} else{
  print("estimer")
  for (i in 1:length(data$age)) {
    if(is.na(data$age[i])){
      data$age[i]=mean(data$age,na.rm =TRUE)
    }
  }
}

#dans notre etude,on s'interesse uniquement aux individus de la CI2 et par consequent on procedera 
#a la suppression des autres individus  pour respecter les exigences de l'etude



data <- data[data$`Niveau d'étude` != 2, , drop = FALSE]
if(sum(data$`Niveau d'étude`)>=139){
  print("OK")
}else{
  print("Realimenter le data set")
}

      #3.3 representativite de l'echantillon :

          #nombre d'individu dans notre echantillon

# Apres le nettoyage des donnees, notre echantillon compose de 140 individus(repondants),
# qui depasse  la taille minimale requise avec un niveau de confiance 95 %  
# et une marge d'erreur qui s'eleve a 6%

###lien : https://fr.surveymonkey.com/mp/sample-size-calculator/


          #Verification des proportionalites Homme/Femme dans l'echantillon

#notre population est compose de 99 H (soit 34.37%) et 189 F (soit 65.62%) 
#notre echantillon est compose de 49 H (soit 35%) et 91 F (soit 65%)

##--> hypothese de verification:

#H0 : il n'y a pas de difference significative en terme de prportionnalite Homme/Femme entre notre echantillon et la population 
#H1 : il y a difference significative en terme de prportionnalite Homme/Femme entre notre echantillon et la population 

##--> test de verification

chisq.test(table(data$Genre),p=c(0.65625,0.34375))

##--> Conclusion:
##-->p.value=0.8763>5% , donc l'echantillon est stratifie de part le genre


   #3.4 V?rification de la fiabilit? du questionnaire :

      #3.4.1 Test d'homog?nit? des Items:

items1=data.frame(data$item1,data$item2,data$item3,data$item4,data$item5,data$item6,data$item7,data$item8,data$item9,data$item10,data$item11,data$item12,data$item13,data$item14,data$item15,data$item16,data$item17,data$item18,data$item19,data$item20,data$item21)
bartlett.test(items1)


items1=data.frame(data$item7,data$item8,data$item9,data$item10,data$item11,data$item12,data$item13,data$item14,data$item15,data$item16,data$item17,data$item18,data$item19,data$item20,data$item21)
bartlett.test(items1)


#-->> p-value = 9.611e-07 donc on a association multiple

        #Test de la force association

#library(psy)
library(ltm)
cronbach.alpha(items1)

#-->> alpha: 0.23<0.6 donc on ne peut pas extraire les composants representatifs

      #--->>on  procede au nettoyage des Items


items2=data.frame(data$item3,data$item4,data$item5,data$item6)
bartlett.test(items2)
#p-value = 3.773e-05<0.5 donc on a une association multiple 
#on procede au test de la force de coherence
cronbach.alpha(items2)
#alpha: 0.607>0.6
#on procede a la reduction de dimention
#Pour ce faire on va utiliser la matrice de correlation

#Code genere par R Commander pour extraire les facteurs

local({
  .FA <- 
    factanal(~data.item1+data.item2+data.item3+data.item4+data.item5+data.item6,
             factors=2, rotation="varimax", scores="regression", data=items1)
  print(.FA)
  items1 <<- within(items1, {
    F2 <- .FA$scores[,2]
    F1 <- .FA$scores[,1]
  })
})

#fin code genere par R commander

########################### Etape 4 : Analyse des donnees: ###################################
#4.1 analyse multivariee


#Normalite de F1 et F2
shapiro.test(items1$F1)
plot(density(items1$F1))

shapiro.test(items1$F2)
plot(density(items1$F2))

#F1 et F2 ne suivent pas la loi normale

#la regression multiple
data$item7=as.numeric(data$item7)

#tests de correlation:
cor.test(data$item7,items1$F1 , method="spearman")
#p-value = 0.1052>5% donc il n'y a pas de correlation significative

cor.test(data$item7,items1$F2, method="spearman")
#p-value = 0.7856>5% donc il n'y a pas de correlation significative

#Conclusion: 
#**la regression lineaire multiple n'est pas validee*

#la regression lineaire simple

cor.test(data$item7, data$item1, method="spearman")
#p_value = 0.2991>5% donc il n'y a pas de correlation significative

cor.test(data$item7, data$item2 , method="spearman")
#p_value = 0.417>5% donc il n'y a pas de correlation significative

cor.test(data$item7, data$item3 , method="spearman")
#p_value = 0.4723>5% donc il n'y a pas de correlation significative

cor.test(data$item7, data$item4 , method="spearman")
#p_value = 0.1038>5% donc il n'y a pas de correlation significative

cor.test(data$item7, data$item5 , method="spearman")
#p_value = 0.08936>5% donc il n'y a pas de correlation significative

cor.test(data$item7, data$item6 , method="spearman")
#p_value = 0.9233>5% donc il n'y a pas de correlation significative

#Conclusion: 
#**la r?gression lin?aire simple n'est pas valid?e*



#4.2.Analyse descriptive univari?e:

# exploration num?rique:

summary(as.factor(data$Genre))
summary(data$Age)

#exploration graphique :

barplot(table((data$Age)),col = 'green')
plot(density(data$Age))
barplot(table(data$item1),col = 'green')
barplot(table(data$item2),col = 'green')
barplot(table(data$item3),col = 'green')
barplot(table(data$item4),col = 'green')
barplot(table(data$item5),col = 'green')
barplot(table(data$item6),col = 'green')
barplot(table(data$item7),col = 'green')

#4.2.1 Tests de normalite


    #Test de normalit? de la variable Age :

#H0: il n y a pas de diff?rence significative entre la variable age et une distribution qui suit la loi normale
#H1: il y a diff?rence significative entre la variable age et une distribution qui suit la loi normale

shapiro.test(data$Age)

##-->p.value< 5% , donc la varible Age ne suit pas la loi normale



    # Test de la quasi-normalit? de la variable Age:

library(moments)
skewness(data$Age)   
# L'application du Skewness nous donne une asymetrie de 0.7165281 (-3<0.0.7165281<3)
kurtosis(data$Age)
# L'application du kurtosis nous donne un aplatissement de 3.214413 (3<3.214413)

# Conclusion---> L'Age n'est pas une distibution quasi-normale 








