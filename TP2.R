#Exercice 1
#1
df=read.csv("L:/BUT/SD/Promo 2025/fgout/R/Différents csv/fao.csv", sep=";",dec=",",header=TRUE) #Ouverture du fichier csv
#2
nb_pays=nrow(df) #Nombre de pays dans le dataset
#3
summary(df) #résumé des données
#Exercice 2
#1
moy_monde_dispo_alim=mean(df$Dispo_alim, na.rm=TRUE) #moyenne de la dispo alimentaire mondiale en retirant valeurs manquantes
#2
nb_hab_monde=sum(df$Population,na.rm=TRUE) #nb habitants dans le monde en enlevant les valeurs manquantes
#3
sd_export_viande=sd(df$Export_viande,na.rm=TRUE)
sd_import=viande=sd(df$Import_viande,na.rm=TRUE) #écart-type exportation/importation de viandes
#4
mediane_prod_viande=median(df$Prod_viande,na.rm=TRUE) #médiane de la production de viande
#5
quartiles_dispo_alim=quantile(df$Dispo_alim) #quartiles de la disponibilité alimentaire
#6
quantile(df$Import_viande,seq(0,1,0.01)) #centiles du volume d'importation de viandes

#exercice 3
#1
classement_croissant_pop=order(df$Population) #création variable avec classement croissant nb pop
Flop5_pop=head(df[classement_croissant_pop,],n=5) #tableau créé avec  les 5 pays les moins peuplés
View(Flop5_pop)
#2
classement_decr_pop=order(df$Population, decreasing = TRUE)#création variable avec classement decroissant nb pop
top5_pop=head(df[classement_decr_pop,],n=5)  #tableau créé avec  les 5 pays les plus peuplés
View(top5_pop)
#3
classement_top_prod_viande=order(df$Prod_viande,decreasing = TRUE) #création variable avec classement decroissant production de viande
top5_prod_viande=head(df[classement_top_prod_viande,],n=5) #tableau créé avec  les 5 pays ayant la plus grande production de viande
View(top5_prod_viande)
#4
classement_top_import_viande=order(df$Import_viande,decreasing = TRUE) #création variable avec classement decroissant d'importation de viande
top5_import_viande=head(df[classement_top_import_viande,],n=5) #tableau créé avec  les 5 pays ayant la plus grande importation de viande
View(top5_import_viande)
#5
Pays_sup2300_dispo_alim=subset(df,df$Dispo_alim>=2300)#créé nouveau dataset avec que des pays ayant une dispo alim>=2300
View(Pays_sup2300_dispo_alim)
#6
Pays_sup3500_dispo_alim_1000000prodsup=subset(df,Dispo_alim>=3500 & import_viande>=1000) #cration dataset import>= 1000000 tonnes &  3500dispo alim
View(Pays_sup3500_dispo_alim_1000000prodsup)
#7
france_belgique=subset(df,Nom %in%c("France","Belgique")) #création dataset avec france et belgique
View(france_belgique)                       
#exercice 4
#1
df$Part_export=df$Export_viande/df$Prod_viande #nouvelle colonne 
View(df)
#2
df$dispo_alim_pays=df$Dispo_alim*df$Population #nouvelle colonne
#3
write.table(df,file="L:/BUT/SD/Promo 2025/fgout/R/Différents csv/ExportTp2.csv",sep=";",dec=",") #export de df
#4
somme_dispo_alim_mond=sum(df$dispo_alim_pays,na.rm=TRUE) #dispo alim monde
somme_dispo_alim_mond
#5
nb_adulte_nouri_dispo_mond=somme_dispo_alim_mond/2300 #calcul nu nb d'adulte qu'on peut nourir
nb_adulte_nouri_dispo_mond

#Exercice 5
#1
plot(df$Prod_viande,df$Export_viande,main = "Pays: prod_viande / Export_viande")
#On ne remarque pas de vrai lien entre la production de viande et l'export.
#2
cor(x=df$Prod_viande,y=df$Export_viande, use="complete.obs") #corrélation entre variables
#3
mat_cor=cor(df[,-1],use="complete.obs") # création matrice cor
mat_cor=round(mat_cor,2) #arrondi
View(mat_cor)
#4
install.packages("corrplot") #installation corrplot
library(corrplot) #appel de corrplot dans le script
#5
corrplot(mat_cor,method="circle") #création du corrélogramme
