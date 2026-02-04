#  Analyse des données de 500 élèves d’un lycée de la Guinée

# ***** Importation de la base de données 
lycee <- read.csv(file = "lycee_guinee_500.csv",
                  sep = ";")
dim(lycee) # Dimension de la base
head(lycee)
View(lycee)
str(lycee)
summary(lycee)

# Taux de reussite (moyenne >= 10)
lycee$reussite <- lycee$moyenne >= 10
taux_reussite <- mean(lycee$reussite)*100
taux_reussite
# Le taux de reussite global des élève est de 50,6%

#    Reussite selon le sexe
taux_sexe <- aggregate(reussite~sexe,data = lycee,mean)
taux_sexe$reussite <- taux_sexe$reussite*100
taux_sexe
# les filles representent un taux de reussite légèrement inférieur
# à celui des garçons. soit 49.18% contre 51.96%


# Quelle est la matière la plus difficile ?
moyennes_matieres <- c(
  Maths = mean(lycee$maths),
  Francais = mean(lycee$francais),
  Physique = mean(lycee$physique)
)
moyennes_matieres


# Impact de l'assiduité sur la reussite

cor(lycee$assiduite,lycee$moyenne)
# L'analyse montre que la corrélation entre l'assituité
# et la moyenne générale est quasi nulle (r = 0.011),
# indiquant qu'il n'existe pas de lien linéaire significatif entre
# la presence en classe et la performence des élèves dans cet échantillon.

#  Visualisation professionnelle (ggplot2)
library(ggplot2)
# Distribution des moyennes
ggplot(lycee,aes(x = moyenne))+
  geom_histogram(binwidth = 2,fill="orange",
                 color = "black",
                 alpha = 0.5)+
  labs(
    title = "Distribution des moyenne générales",
    x = "Moyenne",
    y = "Nombre d'élèves"
  )
theme_minimal()


# Moyenne par sexe
ggplot(lycee,aes(x= sexe,y= moyenne))+
  geom_boxplot()+
  labs(
    title = "Performance scolaire selon le sexe",
    x= "Sexe",
    y = "Moyenne générale"
  )

# Assiduité vs moyenne

ggplot(lycee,aes(x =assiduite,y = moyenne))+
  geom_point(alpha = 0.5)+ # Nuage de point de l'assiduité
  geom_smooth(method = "lm")+ # La droite de la moyenne dont est distribué l'assiduité
  labs(
    title = "Relation entre assiduité et performance",
    x = "Assiduité",
    y = "Moyenne générale"
  )

# 
