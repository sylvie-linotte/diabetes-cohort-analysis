# C0 — IMPORTATION ET PREPARATION DES DONNEES ----

# Chargement des packages ----
library(dplyr)
library(ggplot2)
library(tidyr)
library(pROC)
library(factoextra)
# Également utilisés via :: (installation nécessaire) : car, rstatix


# C0.1 — Importation et exploration des données ----

# Importation des quatre tables ----
# Les fichiers CSV originaux sont conservés sans modification.

patients <- read.csv("data_raw/Patients.csv")
hygiene_vie <- read.csv("data_raw/Hygiene_vie.csv")
historique_glycemique <- read.csv("data_raw/Historique_glycemique.csv")
consultations <- read.csv("data_raw/Consultations.csv")


# Vérification de la structure des tables ----
# Examiner les dimensions, les noms des colonnes et les types de variables.

str(patients)
str(hygiene_vie)
str(historique_glycemique)
str(consultations)


# Vérification des valeurs manquantes ----
# Compter les valeurs manquantes pour chaque variable.

colSums(is.na(patients))
colSums(is.na(hygiene_vie))
colSums(is.na(historique_glycemique))
colSums(is.na(consultations))


# Exploration des modalités de la variable Sexe ----
# Identifier les différentes modalités et leurs effectifs.
# La fonction count() inclut également les valeurs NA.

patients %>%
  count(Sexe)


# Observations C0.1 ----

# Les quatre tables ont été importées :
# Patients : 1500 observations, 9 variables.
# Hygiene_vie : 1500 observations, 13 variables.
# Historique_glycemique : 11565 observations, 6 variables.
# Consultations : 3609 observations, 5 variables.
#
# Les types des variables semblent globalement cohérents.
# Les dates sont importées au format caractère (chr).
#
# Valeurs manquantes :
# - Patients : 5 NA (1 pour Sexe, 4 pour Corticoïdes).
# - Les trois autres tables ne contiennent aucun NA.
#
# La variable Sexe présente plusieurs modalités incohérentes :
# F, f, Femme, femme, M, m, H, h, homme, na et valeurs vides.
#
# Après regroupement théorique des modalités :
# - Femmes : 929
# - Hommes : 566
# - Unknown : 5
#
# Ces anomalies seront traitées lors du nettoyage C0.2.

# C0.2 — Nettoyage des données ----

# R1 — Harmonisation de la variable Sexe ----

# Création d'une copie pour conserver les données originales
patients_clean <- patients
patients_clean <- patients_clean %>%
  mutate(Sexe = recode(Sexe,
                       "f" = "F",
                       "femme" = "F",
                       "Femme" = "F"))
patients_clean <- patients_clean %>%
  mutate(Sexe = recode(Sexe,
                       "m" = "M",
                       "h" = "M",
                       "H" = "M",
                       "homme" = "M",
                       "Homme" = "M"))
patients_clean %>%
  count(Sexe)
# C0.2 — Renommage des colonnes ----

patients_clean <- patients_clean %>%
  rename(
    age = Âge..ans.,
    poids = Poids..kg.,
    taille = Taille..cm.,
    glycemie = Glycémie..mg.dL.,
    insuline = Insuline..µUI.mL.
  )
names(patients_clean)
# R1 — Remplacement des valeurs inconnues ----
patients_clean <- patients_clean %>%
  mutate(Sexe = ifelse(is.na(Sexe) | Sexe %in% c("", "na"),
                       "Unknown",
                       Sexe))
patients_clean %>%
  count(Sexe)
# R2 — Vérification des données sur les corticoïdes ----

# Importation de la table des traitements
traitements <- read.csv("data_raw/Traitements.csv")

# Vérification de sa structure
str(traitements)
patients_clean %>%
  count(Corticoïdes)
# R2 — Identification des valeurs anormales ----

patients_anomalies <- patients_clean %>%
  filter(is.na(Corticoïdes) |
           Corticoïdes %in% c("", "na", "Na"))

patients_anomalies %>%
  select(ID.patient, Corticoïdes)
# R2 — Vérification des traitements des patients concernés ----

verification_corticoides <- patients_anomalies %>%
  left_join(traitements, by = "ID.patient") %>%
  select(ID.patient, Corticoïdes, Médicament, Catégorie.Médicament)

print (verification_corticoides)
# R2 — Correction des valeurs de Corticoïdes ----

patients_clean <- patients_clean %>%
  mutate(Corticoïdes = ifelse(
    is.na(Corticoïdes) | Corticoïdes %in% c("", "na", "Na"),
    "Non",
    Corticoïdes
  ))

patients_clean %>%
  count(Corticoïdes)
# Bilan du nettoyage R1 et R2 ----
# R1 : harmonisation de la variable Sexe en trois catégories :
# F (929), M (566) et Unknown (5).
# R2 : identification de 8 valeurs anormales dans Corticoïdes.
# Vérification dans la table Traitements : aucun des 8 patients
# concernés ne reçoit de médicament de la catégorie Corticoïdes.
# Remplacement des 8 valeurs anormales par "Non".
# Résultat : Non (1372), Oui (128).
# Les 1500 patients ont été conservés.
# R3 — Identification des âges aberrants ----

# Identifier les patients dont l'âge dépasse 110 ans
patients_clean %>%
  filter(age > 110)


# R3 — Correction des âges aberrants ----

# Remplacer les âges supérieurs à 110 ans par NA
patients_clean <- patients_clean %>%
  mutate(age = ifelse(
    age > 110,
    NA,
    age
  ))


# R3 — Vérification après nettoyage ----

# Vérifier le nombre de valeurs manquantes dans la colonne age
print(sum(is.na(patients_clean$age)))

# Vérifier que le patient P144 est toujours présent
patients_clean %>%
  filter(ID.patient == "P144") %>%
  select(ID.patient, age)

# Un âge aberrant de 278 ans a été identifié chez le patient P144.
# Conformément à la règle R3, cet âge a été remplacé par NA.
# Le patient P144 a été conservé dans la base de données.
# Après nettoyage, la variable age comporte une valeur manquante.

# R4 — Harmonisation de l'activité physique ----

# Création d'une copie de la table originale
hygiene_vie_clean <- hygiene_vie

# Vérification des modalités existantes
print(hygiene_vie_clean %>% count(Niveau.d.activité))

# R4.1 — Correction des modalités de l'activité physique ----

hygiene_vie_clean <- hygiene_vie_clean %>%
  mutate(Niveau.d.activité = recode(
    Niveau.d.activité,
    "faible" = "Faible"
  ))

# R4.2 — Vérification après nettoyage ----

print(hygiene_vie_clean %>% count(Niveau.d.activité))

# R4 — Observations après nettoyage ----
# Une anomalie de casse a été identifiée dans la variable Niveau d'activité.
# La modalité "faible" (1 observation) a été remplacée par "Faible".
# Après harmonisation : Faible (313), Modérée (456), Élevée (731).
# Les 1500 observations ont été conservées.

# R5 — Identification des doublons exacts ----

# Création d'une copie de la table Consultations
consultations_clean <- consultations

# Nombre total de lignes
print(nrow(consultations_clean))

# Nombre de lignes en double
print(sum(duplicated(consultations_clean)))

# R5.1 — Suppression des doublons dans Consultations ----

consultations_clean <- consultations_clean %>%
  distinct()

# Vérification du nombre de consultations après nettoyage
print(nrow(consultations_clean))

# Vérification de l'absence de doublons
print(sum(duplicated(consultations_clean)))

# R5.2 — Vérification des doublons dans les antécédents familiaux ----

# Importation de la table
antecedents_familiaux <- read.csv("data_raw/Antecedents_familiaux.csv")

# Vérification de la structure
str(antecedents_familiaux)

# R5.2 — Identification des doublons dans les antécédents familiaux ----

# Création d'une copie pour le nettoyage
antecedents_familiaux_clean <- antecedents_familiaux

# Nombre initial de lignes
print(nrow(antecedents_familiaux_clean))

# Nombre de doublons exacts
print(sum(duplicated(antecedents_familiaux_clean)))

# R5.3 — Suppression des doublons dans les antécédents familiaux ----

antecedents_familiaux_clean <- antecedents_familiaux_clean %>%
  distinct()

# Vérification après nettoyage
print(nrow(antecedents_familiaux_clean))
print(sum(duplicated(antecedents_familiaux_clean)))

# R5 — Observations après nettoyage ----
# Consultations : 1 doublon exact supprimé (3609 à 3608 lignes).
# Antécédents familiaux : 10 doublons exacts supprimés (1662 à 1652 lignes).
# Aucun doublon exact ne reste dans les deux tables.

# C0.2 — Bilan du nettoyage ----
# Les cinq règles R1 à R5 ont été appliquées et vérifiées.
# Les 1500 patients ont été conservés.
# Une valeur manquante subsiste dans la variable age (règle R3).
# Les fichiers CSV originaux n'ont pas été modifiés.

# C0.3 — Fusion des tables Patients et Hygiène de vie ----

# Vérification du nombre de patients dans chaque table
print(nrow(patients_clean))
print(nrow(hygiene_vie_clean))

# Vérification des doublons sur l'id patient
print(sum(duplicated(patients_clean$ID.patient)))
print(sum(duplicated(hygiene_vie_clean$ID.patient)))

# Fusion des tables et vérification
donnees_fusionnees <- left_join(patients_clean, hygiene_vie_clean, by = "ID.patient")
print(nrow(donnees_fusionnees))
names(donnees_fusionnees)
# C0.3 - Vérification des correspondances entre les tables ----

print(all(patients_clean$ID.patient %in% hygiene_vie_clean$ID.patient))

# Les deux tables contiennent chacune 1500 patients, sans identifiant dupliqué.
# Tous les identifiants de Patients ont une correspondance dans Hygiène de vie.
# La fusion a produit un tableau de 1500 lignes et 21 colonnes.
# Aucun patient n'a été perdu lors de la fusion.

# C0.4 — Calcul de l'IMC ----

donnees_fusionnees <- donnees_fusionnees %>%
  mutate(imc = poids / (taille / 100)^2)

# C0.4 — Exploration de la distribution de l'IMC ----
summary(donnees_fusionnees$imc)

# C0.4 — Distribution de l'IMC ----

ggplot(donnees_fusionnees, aes(x = imc)) +
  geom_histogram(
    binwidth = 1,
    fill = "#4A9B8E",
    color = "white"
  ) +
  labs(
    title = "Distribution de l'IMC",
    x = "IMC (kg/m²)",
    y = "Nombre de patients"
  ) +
  theme_minimal()

# C0.4 — Enregistrement de l'histogramme ----

ggsave(
  filename = "result/distribution_imc.png",
  width = 8,
  height = 5,
  dpi = 300
)

# C0.4 — Observations sur la distribution de l'IMC ----
# IMC moyen : 25,35 kg/m² ; médiane : 25,25 kg/m².
# Valeurs comprises entre 16,48 et 39,58 kg/m².
# Distribution unimodale, légèrement asymétrique vers la droite.
# Aucune valeur manifestement aberrante observée.


# C1 — DESCRIPTION DE LA COHORTE ----

# C1.1 — Caractéristiques générales de la cohorte ----

# Nombre de patients
print(nrow(donnees_fusionnees))

# Statistiques descriptives de l'âge
print(summary(donnees_fusionnees$age))

# Glycémie moyenne et écart-type
print(mean(donnees_fusionnees$glycemie, na.rm = TRUE))
print(sd(donnees_fusionnees$glycemie, na.rm = TRUE))

# Répartition par sexe (analyse complémentaire)
print(table(donnees_fusionnees$Sexe, useNA = "ifany"))

print(round(
  prop.table(table(donnees_fusionnees$Sexe, useNA = "ifany")) * 100,
  1
))

# C1.1 — Observations ----
# La cohorte comprend 1500 patients.
# L'âge moyen est de 50,75 ans et l'âge médian de 51 ans.
# La glycémie moyenne est de 93,41 mg/dL.
# Une valeur d'âge est manquante après correction de l'anomalie R3.
# La cohorte comprend 61,9 % de femmes, 37,7 % d'hommes
# et 0,3 % de patients dont le sexe est inconnu.

# C1.2 — Distribution et catégories de glycémie ----

ggplot(donnees_fusionnees, aes(x = glycemie)) +
  geom_histogram(
    binwidth = 5,
    fill = "#4A9B8E",
    color = "white"
  ) +
  labs(
    title = "Distribution de la glycémie",
    x = "Glycémie (mg/dL)",
    y = "Nombre de patients"
  ) +
  theme_minimal()

ggsave(
  filename = "result/distribution_glycemie.png",
  width = 8,
  height = 5,
  dpi = 300
)
# C1.2 — Interprétation de la distribution ----
# La distribution de la glycémie est unimodale, avec une
# concentration des valeurs autour de 90 mg/dL.
# Elle présente une asymétrie à droite, liée à la présence
# de quelques glycémies élevées, pouvant atteindre 200 mg/dL.
# La distribution ne semble pas parfaitement normale.

# C1.2 — Classification des glycémies ----

donnees_fusionnees <- donnees_fusionnees %>%
  mutate(
    categorie_glycemie = case_when(
      glycemie < 100 ~ "Normale",
      glycemie >= 100 & glycemie < 126 ~ "Altérée",
      glycemie >= 126 ~ "Plage diabétique",
      TRUE ~ NA_character_
    )
  )

# C1.2 — Effectifs et pourcentages par catégorie ----

# Effectifs
print(table(donnees_fusionnees$categorie_glycemie, useNA = "ifany"))

# Pourcentages
print(round(
  prop.table(table(donnees_fusionnees$categorie_glycemie,
                   useNA = "ifany")) * 100,
  1
))
# C1.2 — Interprétation des catégories ----
# La majorité des patients (73,6 %) présentent une glycémie
# normale, contre 23,1 % avec une glycémie altérée et
# 3,3 % avec une glycémie dans la plage diabétique.
# Ces catégories décrivent les valeurs observées et ne
# constituent pas, à elles seules, un diagnostic clinique.

# C1.3 — Glycémie selon le tabagisme et l'alimentation ----


# C1.3 — Analyse selon le tabagisme ----

# Vérifier les modalités et les valeurs manquantes
print(table(donnees_fusionnees$Tabagisme, useNA = "ifany"))

# Calculer la glycémie moyenne par groupe
resultats_tabagisme <- donnees_fusionnees %>%
  group_by(Tabagisme) %>%
  summarise(
    effectif = n(),
    glycemie_moyenne = mean(glycemie, na.rm = TRUE),
    .groups = "drop"
  )

print(resultats_tabagisme)

# Représenter la distribution de la glycémie selon le tabagisme
ggplot(donnees_fusionnees, aes(x = Tabagisme, y = glycemie)) +
  geom_boxplot(fill = "#4A9B8E") +
  labs(
    title = "Glycémie selon le statut tabagique",
    x = "Tabagisme",
    y = "Glycémie (mg/dL)"
  ) +
  theme_minimal()

# Enregistrer le graphique
ggsave(
  filename = "result/glycemie_tabagisme.png",
  width = 8,
  height = 5,
  dpi = 300
)

# Interprétation
# La glycémie moyenne est légèrement plus élevée chez les
# fumeurs (93,9 mg/dL) que chez les non-fumeurs (93,3 mg/dL).
# Les médianes et les dispersions centrales sont comparables.
# Des valeurs atypiques élevées sont présentes dans les deux groupes.
# La différence descriptive observée est faible.


# C1.3 — Analyse selon la qualité de l'alimentation ----

# Vérifier les modalités et les valeurs manquantes
print(table(
  donnees_fusionnees$Qualité.de.l.alimentation,
  useNA = "ifany"
))

# Calculer la glycémie moyenne par catégorie alimentaire
resultats_alimentation <- donnees_fusionnees %>%
  group_by(Qualité.de.l.alimentation) %>%
  summarise(
    effectif = n(),
    glycemie_moyenne = mean(glycemie, na.rm = TRUE),
    .groups = "drop"
  )

print(resultats_alimentation)

# Représenter la distribution de la glycémie selon l'alimentation
ggplot(
  donnees_fusionnees,
  aes(x = Qualité.de.l.alimentation, y = glycemie)
) +
  geom_boxplot(fill = "#4A9B8E") +
  labs(
    title = "Glycémie selon la qualité de l'alimentation",
    x = "Qualité de l'alimentation",
    y = "Glycémie (mg/dL)"
  ) +
  theme_minimal()

# Enregistrer le graphique
ggsave(
  filename = "result/glycemie_alimentation.png",
  width = 8,
  height = 5,
  dpi = 300
)
# Interprétation des résultats C1.3
# Le boxplot montre une légère augmentation des médianes
# lorsque la qualité de l'alimentation diminue.
# Les distributions se chevauchent néanmoins largement.
# Des valeurs atypiques élevées sont observées,
# particulièrement dans le groupe "Peu équilibrée".


#C2 TABAGISME ET GLYCEMIE----


# C2.1 — Choix de la méthode statistique ----
# Variable dépendante : glycémie (quantitative continue).
# Variable indépendante : tabagisme (qualitative binaire).
# Un test t pour échantillons indépendants est envisagé
# afin de comparer la glycémie moyenne des deux groupes.
# Les conditions d'application seront vérifiées en C2.2.

# C2.2 — Vérification de la normalité ----

# Test de Shapiro-Wilk chez les fumeurs
shapiro.test(donnees_fusionnees$glycemie[
  donnees_fusionnees$Tabagisme == "Oui"
])

# Test de Shapiro-Wilk chez les non-fumeurs
shapiro.test(donnees_fusionnees$glycemie[
  donnees_fusionnees$Tabagisme == "Non"
])
# C2.2 — Interprétation de la normalité ----
# Les tests de Shapiro-Wilk sont significatifs dans les
# deux groupes (p < 0,001).
# L'hypothèse de normalité est donc rejetée.
# Toutefois, les effectifs importants (289 et 1211 patients)
# permettent d'envisager un test t robuste à la non-normalité.
# Le test t de Welch sera privilégié si nécessaire.
# comme nous avons deux échantillons indépendants, on utilise Fisher pour 
# comparer les variances des 2 groupes.

# C2.2 — Comparaison des variances ----

var.test(glycemie ~ Tabagisme, data = donnees_fusionnees)

# C2.2 — Interprétation des variances ----
# Le test F de Fisher est significatif (F = 1,449 ; p = 0,00013).
# L'hypothèse d'égalité des variances est rejetée.
# La variance est environ 45 % plus élevée chez les non-fumeurs.
# Ce résultat doit être interprété avec prudence, car les
# distributions ne respectent pas l'hypothèse de normalité.
# Le test t de Welch (utilisé par défaut dans R) est envisagé
# car il ne suppose pas l'égalité des variances.
# Malgré la non-normalité des distributions, les effectifs importants
# permettent son utilisation, sous réserve de vérifier que les
# valeurs extrêmes n'influencent pas excessivement les moyennes.

# C2.2 — Vérification des valeurs extrêmes ----

donnees_fusionnees %>%
  group_by(Tabagisme) %>%
  summarise(
    moyenne = mean(glycemie, na.rm = TRUE),
    mediane = median(glycemie, na.rm = TRUE),
    maximum = max(glycemie, na.rm = TRUE)
  )
# Les moyennes et médianes sont proches dans les deux groupes.
# Malgré quelques glycémies élevées (201 et 180 mg/dL),
# les valeurs extrêmes ne semblent pas influencer fortement les moyennes.
# Le test t de Welch peut donc être envisagé.

# C2.3 — Comparaison des glycémies : test t de Welch ----
t.test(glycemie ~ Tabagisme, data = donnees_fusionnees)

# C2.3 — Interprétation du test t de Welch ----
# Aucune différence significative de glycémie moyenne selon le tabagisme
# (93,29 vs 93,92 mg/dL ; t = -0,615 ; p = 0,5389 ;
# IC à 95 % [-2,63 ; 1,37]).


# C3 — QUALITE DE L'ALIMENTATION ET GLYCEMIE ----


# C3.1 — Statistiques descriptives ----

# Comparaison de la glycémie selon la qualité de l'alimentation
donnees_fusionnees %>%
  group_by(Qualité.de.l.alimentation) %>%
  summarise(
    effectif = n(),
    moyenne = mean(glycemie, na.rm = TRUE),
    mediane = median(glycemie, na.rm = TRUE),
    ecart_type = sd(glycemie, na.rm = TRUE)
  )

# La glycémie moyenne augmente lorsque la qualité de l'alimentation
# diminue (88,6 à 95,2 mg/dL).
# La dispersion est plus importante dans le groupe
# ayant une alimentation peu équilibrée (ET = 19,9).


# C3.1 — Représentation graphique ----

# Le boxplot de la glycémie selon la qualité de l'alimentation
# a déjà été réalisé en C1.3.
# Il sera réutilisé dans le rapport.


# C3.2 — Choix du test et vérification des conditions ----

# Variable réponse : glycémie (quantitative).
# Variable explicative : qualité de l'alimentation (3 groupes indépendants).
# Une ANOVA à un facteur est initialement envisagée.
# Conditions : indépendance des observations, normalité des résidus
# et homogénéité des variances.
# L'indépendance est supposée (une observation par patient).


# C3.2 — Vérification de la normalité des résidus ----

# Construction du modèle ANOVA pour examiner les résidus
modele_anova <- aov(
  glycemie ~ Qualité.de.l.alimentation,
  data = donnees_fusionnees
)

# Test de Shapiro-Wilk
shapiro.test(residuals(modele_anova))

# Shapiro-Wilk : W = 0,851 ; p < 0,001.
# Normalité des résidus rejetée.
# Résultat à nuancer compte tenu de la taille de l'échantillon.


# C3.2 — Vérification de l'homogénéité des variances ----

# Test de Levene
car::leveneTest(
  glycemie ~ Qualité.de.l.alimentation,
  data = donnees_fusionnees
)

# Levene : F(2,1497) = 5,31 ; p = 0,005.
# Homogénéité des variances rejetée.


# C3.2 — Justification du choix statistique ----

# Choix initial : Kruskal-Wallis, compte tenu du non-respect
# des conditions de l'ANOVA classique.
# Des recherches complémentaires ont conduit à retenir
# l'ANOVA de Welch, adaptée aux variances inégales et
# à notre objectif de comparaison des moyennes.
# Les effectifs des trois groupes sont également très différents.
# Kruskal-Wallis est conservé comme analyse complémentaire.
# Le test post-hoc retenu est Games-Howell.


# C3.3 — Test de Kruskal-Wallis ----

# Analyse non paramétrique complémentaire
kruskal.test(
  glycemie ~ Qualité.de.l.alimentation,
  data = donnees_fusionnees
)

# Kruskal-Wallis : χ²(2) = 9,38 ; p = 0,009.
# Différence significative entre les distributions des groupes.


# C3.3 — ANOVA de Welch ----

# Analyse principale : comparaison des glycémies moyennes
# sans supposer l'égalité des variances.
oneway.test(
  glycemie ~ Qualité.de.l.alimentation,
  data = donnees_fusionnees,
  var.equal = FALSE
)

# ANOVA de Welch : F(2, 229,04) = 10,20 ; p < 0,001.
# Différence significative des glycémies moyennes entre les groupes.
# Les deux approches conduisent à une conclusion globale significative.


# C3.4 — Comparaisons post-hoc : Games-Howell ----

# Identification des groupes présentant des différences significatives
# en tenant compte des variances et des effectifs inégaux.
rstatix::games_howell_test(
  data = donnees_fusionnees,
  formula = glycemie ~ Qualité.de.l.alimentation
)

# Résultats des comparaisons :
# Équilibrée vs peu équilibrée : +6,58 mg/dL ; p < 0,001.
# Moyennement équilibrée vs peu équilibrée : +3,20 mg/dL ; p = 0,00136.
# Équilibrée vs moyennement équilibrée : non significative (p = 0,100).

# Les patients ayant une alimentation peu équilibrée présentent
# une glycémie moyenne significativement plus élevée que les autres.
# La différence maximale est de 6,58 mg/dL.
# La pertinence clinique des différences observées
# sera discutée dans le rapport Word.



# C3.5 — Graphique complémentaire des moyennes et IC à 95 % ----

# Calcul des statistiques par groupe
resume_alimentation <- donnees_fusionnees %>%
  group_by(Qualité.de.l.alimentation) %>%
  summarise(
    n = sum(!is.na(glycemie)),
    moyenne = mean(glycemie, na.rm = TRUE),
    ecart_type = sd(glycemie, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  mutate(
    erreur_standard = ecart_type / sqrt(n),
    marge_erreur = qt(0.975, df = n - 1) * erreur_standard,
    ic_inf = moyenne - marge_erreur,
    ic_sup = moyenne + marge_erreur
  )

# Vérification des résultats
print(resume_alimentation)


# C3.5 — Création du graphique ----

graphique_alimentation <- ggplot(
  resume_alimentation,
  aes(x = Qualité.de.l.alimentation, y = moyenne)
) +
  geom_point(
    size = 3,
    color = "steelblue"
  ) +
  geom_errorbar(
    aes(ymin = ic_inf, ymax = ic_sup),
    width = 0.15,
    color = "steelblue"
  ) +
  labs(
    title = "Glycémie moyenne selon la qualité de l'alimentation",
    x = "Qualité de l'alimentation",
    y = "Glycémie moyenne (mg/dL)"
  ) +
  theme_minimal()

# Affichage du graphique
print(graphique_alimentation)


# C3.5 — Enregistrement du graphique ----

ggsave(
  filename = "result/glycemie_moyenne_alimentation_IC95.png",
  plot = graphique_alimentation,
  width = 9,
  height = 5,
  dpi = 300
)

# Les intervalles de confiance illustrent la précision
# des moyennes estimées dans chaque groupe.
# Les comparaisons statistiques reposent sur Games-Howell,
# et non sur le chevauchement visuel des intervalles.


# C4 — ÉVOLUTION DE LA GLYCEMIE CHEZ UN MEME PATIENT ----

# C4.1 — Vérification des données longitudinales ----
names(historique_glycemique)

# Vérifier les types des variables
str(historique_glycemique)

# C4.1 — Renommer les colonnes ----

historique_glycemique <- historique_glycemique %>%
  rename(
    id_patient = ID.patient,
    date_mesure = Date.de.mesure,
    glycemie = Glycémie..mg.dL.,
    poids = Poids..kg.,
    tension = Tension.artérielle..mmHg.,
    hba1c = HbA1c....
  )
names(historique_glycemique)

# C4.1 — Conversion des dates ----

historique_glycemique <- historique_glycemique %>%
  mutate(date_mesure = as.Date(date_mesure))

# Vérification
class(historique_glycemique$date_mesure)

# C4.1 — Sélection des patients suivis ----

patients_suivis <- historique_glycemique %>%
  filter(!is.na(date_mesure), !is.na(glycemie)) %>%
  group_by(id_patient) %>%
  filter(n_distinct(date_mesure) >= 2) %>%
  ungroup()
# Nombre de patients suivis
n_distinct(patients_suivis$id_patient)

# Nombre total de mesures conservées
nrow(patients_suivis)

# C4.1 — Tri chronologique des mesures ----

patients_suivis <- patients_suivis %>%
  arrange(id_patient, date_mesure)
head(patients_suivis, 10)

# C4.1 — Première et dernière mesure par patient ----

evolution_glycemie <- patients_suivis %>%
  group_by(id_patient) %>%
  summarise(
    date_initiale = first(date_mesure),
    glycemie_initiale = first(glycemie),
    date_finale = last(date_mesure),
    glycemie_finale = last(glycemie),
    .groups = "drop"
  )
head(evolution_glycemie)
nrow(evolution_glycemie)

# C4.1 — Vérification des dates en double ----

patients_suivis %>%
  count(id_patient, date_mesure) %>%
  filter(n > 1)

# C4.1 — Examen des dates en double ----

patients_suivis %>%
  filter(id_patient %in% c("P712", "P799")) %>%
  filter(
    (id_patient == "P712" & date_mesure == as.Date("2025-12-18")) |
      (id_patient == "P799" & date_mesure == as.Date("2026-02-23"))
  )
# C4.1 — Vérification des dates extrêmes ----

evolution_glycemie %>%
  filter(id_patient %in% c("P712", "P799"))

# C4.1 — Regroupement des mesures par date ----

mesures_par_date <- patients_suivis %>%
  group_by(id_patient, date_mesure) %>%
  summarise(
    glycemie = mean(glycemie),
    .groups = "drop"
  )
# C4.1 — Vérification des mesures regroupées ----

mesures_par_date %>%
  filter(id_patient %in% c("P712", "P799")) %>%
  filter(date_mesure %in% as.Date(c("2025-12-18", "2026-02-23")))

# C4.1 — Première et dernière mesure par patient ----

evolution_glycemie <- mesures_par_date %>%
  arrange(id_patient, date_mesure) %>%
  group_by(id_patient) %>%
  summarise(
    date_initiale = first(date_mesure),
    glycemie_initiale = first(glycemie),
    date_finale = last(date_mesure),
    glycemie_finale = last(glycemie),
    .groups = "drop"
  )

evolution_glycemie %>%
  filter(id_patient %in% c("P712", "P799"))

nrow(evolution_glycemie)

# C4.2 — Calcul du delta glycémique ----

evolution_glycemie <- evolution_glycemie %>%
  mutate(
    delta_glycemie = glycemie_finale - glycemie_initiale
  )
head(evolution_glycemie)

# C4.2 — Description des variations glycémiques ----

evolution_glycemie %>%
  summarise(
    moyenne = mean(delta_glycemie),
    mediane = median(delta_glycemie),
    ecart_type = sd(delta_glycemie),
    minimum = min(delta_glycemie),
    maximum = max(delta_glycemie)
  )

# C4.2 — Distribution des variations glycémiques ----

ggplot(evolution_glycemie, aes(x = delta_glycemie)) +
  geom_histogram(bins = 30, fill = "steelblue", color = "white") +
  geom_vline(xintercept = 0, linetype = "dashed", color = "red") +
  labs(
    title = "Évolution de la glycémie entre la première et la dernière mesure",
    x = "Variation de la glycémie (mg/dL)",
    y = "Nombre de patients"
  ) +
  theme_minimal()
# C4.2 — Enregistrement de l'histogramme ----

ggsave(
  "result/distribution_delta_glycemie.png",
  width = 8,
  height = 5,
  dpi = 300
)
# C4.2 — Glycémies moyennes initiale et finale ----

evolution_glycemie %>%
  summarise(
    moyenne_initiale = mean(glycemie_initiale),
    moyenne_finale = mean(glycemie_finale)
  )

# C4.2 — Graphique de l'évolution moyenne ----

# C4.2 — Préparation des données pour le graphique ----

moyennes_glycemie <- evolution_glycemie %>%
  summarise(
    Initiale = mean(glycemie_initiale),
    Finale = mean(glycemie_finale)
  ) %>%
  pivot_longer(
    cols = everything(),
    names_to = "moment",
    values_to = "glycemie_moyenne"
  ) %>%
  mutate(
    moment = factor(moment, levels = c("Initiale", "Finale"))
  )
print(moyennes_glycemie)

ggplot(moyennes_glycemie,
       aes(x = moment, y = glycemie_moyenne, group = 1)) +
  geom_line(color = "steelblue", linewidth = 1) +
  geom_point(color = "steelblue", size = 3) +
  scale_y_continuous(
    limits = c(0, 120),
    breaks = seq(0, 120, 20)
  ) +
  labs(
    title = "Évolution moyenne de la glycémie",
    subtitle = "Variation moyenne : −0,53 mg/dL (1 500 patients)",
    x = "Moment de mesure",
    y = "Glycémie moyenne (mg/dL)"
  ) +
  theme_minimal()
# C4.2 — Enregistrement du graphique ----

ggsave(
  "result/evolution_moyenne_glycemie.png",
  width = 8,
  height = 5,
  dpi = 300
)

# C4.3 — Vérification de la normalité des différences ----

ggplot(evolution_glycemie, aes(sample = delta_glycemie)) +
  stat_qq() +
  stat_qq_line(color = "red") +
  labs(
    title = "Q-Q plot des variations glycémiques",
    x = "Quantiles théoriques",
    y = "Quantiles observés (mg/dL)"
  ) +
  theme_minimal()

# C4.3 — Test de normalité de Shapiro-Wilk ----

# Le test t apparié repose sur l'hypothèse de normalité des différences
# entre les deux mesures, et non des glycémies initiales ou finales.

# Nous utilisons Shapiro-Wilk pour compléter l'examen graphique
# de la distribution des deltas (histogramme et Q-Q plot).

# H0 : les différences suivent une distribution normale.
# Si p < 0,05, nous rejetons cette hypothèse.

# Attention : avec 1 500 patients, ce test est très sensible
# et peut détecter des écarts mineurs à la normalité.
# Le résultat sera donc interprété conjointement avec le Q-Q plot,
# sans décider du choix du test statistique sur la seule valeur p.

test_normalite_delta <- shapiro.test(evolution_glycemie$delta_glycemie)

test_normalite_delta
# Interprétation :
# W = 0,998 ; p = 0,077 > 0,05.
# Nous ne rejetons pas l'hypothèse de normalité des différences.
# Ce résultat est cohérent avec l'histogramme et le Q-Q plot.
# La normalité des différences paraît suffisamment respectée
# pour envisager un test t apparié.

# C4.3 — Test t de Student apparié ----

# Nous comparons les glycémies initiales et finales des mêmes patients.
# Les observations sont donc appariées.
# La normalité des différences étant raisonnablement respectée,
# nous utilisons un test t de Student apparié.

# H0 : la différence moyenne est égale à zéro.
# H1 : la différence moyenne est différente de zéro.

test_apparie <- t.test(
  evolution_glycemie$glycemie_finale,
  evolution_glycemie$glycemie_initiale,
  paired = TRUE
)

test_apparie

# Interprétation du test t apparié ----

# Différence moyenne = -0,527 mg/dL.
# t(1499) = -1,764 ; p = 0,078.
# IC à 95 % : [-1,112 ; 0,059] mg/dL.

# La différence n'est pas statistiquement significative (p > 0,05).
# Nous ne rejetons donc pas H0.

# L'intervalle de confiance contient zéro.
# La variation moyenne observée est également très faible
# et semble de pertinence clinique limitée.

# Limites : les durées de suivi diffèrent selon les patients
# et la moyenne masque des évolutions individuelles importantes.


# C5 — MODELISATION DE LA GLYCEMIE ----

# C5.1 — Choix du modèle statistique ----

# Nous choisissons une régression linéaire multiple.
#
# La variable dépendante, la glycémie (mg/dL), est quantitative continue.
# L'objectif est d'étudier son association avec plusieurs variables
# explicatives simultanément.
#
# Ce modèle permet d'estimer l'effet associé à chaque prédicteur
# sur la glycémie, en tenant compte des autres variables du modèle.
#
# Les conditions d'application de la régression linéaire
# seront vérifiées après l'ajustement du modèle.

# C5.2 — Préparation des données pour la modélisation ----

# Vérification de l'activité physique hebdomadaire ----
summary(donnees_fusionnees$Activité.physique..min.sem.)

# Renommer la variable d'activité physique ----
donnees_fusionnees <- donnees_fusionnees %>%
  rename(activite_min_sem = Activité.physique..min.sem.)

# Création du jeu de données pour la régression et renommer les var  ----


names(donnees_fusionnees)

donnees_modele <- donnees_fusionnees %>%
  select(
    age,
    imc,
    glycemie,
    tabagisme = Tabagisme,
    activite_min_sem,
    alimentation = Qualité.de.l.alimentation
  )

# Vérification des valeurs manquantes ----

donnees_modele %>%
  summarise(across(everything(), ~sum(is.na(.))))

# Exclusion des observations incomplètes ----

# Un patient présente un âge manquant après correction d'une valeur aberrante.
# Nous l'excluons de la régression, car le modèle nécessite des données complètes.
# Cette exclusion concerne 1 patient sur 1500 (0,07 %) et permet
# de conserver 1499 observations pour la modélisation.

donnees_modele <- donnees_modele %>%
  drop_na()

# Vérification du nombre de patients conservés ----
nrow(donnees_modele)

# Vérification du type des variables ----
str(donnees_modele)

# Conversion des variables qualitatives en facteurs ----

donnees_modele <- donnees_modele %>%
  mutate(
    tabagisme = factor(tabagisme, levels = c("Non", "Oui")),
    alimentation = factor(
      alimentation,
      levels = c(
        "Équilibrée",
        "Moyennement équilibrée",
        "Peu équilibrée"
      )
    )
  )
# Vérification des facteurs ----
str(donnees_modele)

# Bilan de la préparation des données ----
# Sur les 1500 patients initiaux, 1499 sont conservés pour la modélisation.
# Un patient a été exclu en raison d'un âge manquant (valeur aberrante corrigée).
# Les autres variables ne présentent aucune valeur manquante.
# Les variables quantitatives sont correctement définies.
# Le tabagisme et la qualité de l'alimentation ont été convertis en facteurs,
# avec respectivement "Non" et "Équilibrée" comme catégories de référence.
# Le jeu de données est prêt pour la régression linéaire multiple.

# C5.3 — Ajustement de la régression linéaire multiple ----

# Construction du modèle ----
modele_glycemie <- lm(
  glycemie ~ age + imc + tabagisme + activite_min_sem + alimentation,
  data = donnees_modele
)

# Affichage des résultats ----
summary(modele_glycemie)

# Interprétation des résultats ----
# L'âge et l'IMC sont positivement associés à la glycémie (p < 0,001).
# L'activité physique présente une association négative, de faible amplitude
# mais statistiquement significative (p = 0,038).
# Par rapport à une alimentation équilibrée, une alimentation moyennement
# ou peu équilibrée est associée à une glycémie significativement plus élevée.
# Le tabagisme n'est pas significativement associé à la glycémie (p = 0,404).
# Ces associations sont estimées en tenant compte des autres prédicteurs.

# C5.4 — Vérification des conditions d'application ----

# Graphiques diagnostiques du modèle ----
par(mfrow = c(2, 2))

plot(modele_glycemie)

# Rétablissement de l'affichage habituel ----
par(mfrow = c(1, 1))

# Enregistrement des graphiques diagnostiques ----

png(
  filename = "C5_graphiques_diagnostiques.png",
  width = 1600,
  height = 1200,
  res = 150
)

par(mfrow = c(2, 2))
plot(modele_glycemie)

dev.off()

# Rétablissement de l'affichage habituel ----
par(mfrow = c(1, 1))

# Déplacer les graphiques dans le dossier result ----
file.rename(
  "C5_graphiques_diagnostiques.png",
  "result/C5_graphiques_diagnostiques.png"
)
# Distribution des résidus ----
hist(
  residuals(modele_glycemie),
  breaks = 30,
  main = "Distribution des résidus",
  xlab = "Résidus"
)

# Enregistrement de l'histogramme des résidus ----

png(
  filename = "result/C5_histogramme_residus.png",
  width = 1200,
  height = 800,
  res = 150
)

hist(
  residuals(modele_glycemie),
  breaks = 30,
  main = "Distribution des résidus",
  xlab = "Résidus (mg/dL)",
  col = "lightblue",
  border = "white"
)

dev.off()

# Bilan des conditions d'application du modèle ----
# L'examen des graphiques diagnostiques suggère :
# - une légère déviation de la linéarité ;
# - une distribution asymétrique des résidus, avec une queue à droite ;
# - une variance des résidus qui augmente avec les valeurs prédites
#   (suspicion d'hétéroscédasticité) ;
# - quelques observations présentant des résidus importants.
#
# L'indépendance des observations ne peut pas être évaluée
# à partir de ces graphiques.
#
# Certaines hypothèses de la régression linéaire semblent donc
# insuffisamment respectées. Les résultats, notamment les tests
# de significativité, doivent être interprétés avec prudence.

# C5.5 — Qualité globale du modèle ----

# Le modèle est globalement significatif :
# F(6, 1492) = 46,17 ; p < 0,001.
#
# Cependant, son pouvoir explicatif reste limité :
# R² = 0,1566 et R² ajusté = 0,1532.
# Le modèle explique donc environ 15,7 % de la variabilité
# de la glycémie entre les patients.
#
# L'erreur standard résiduelle est de 16,04 mg/dL,
# ce qui représente une dispersion non négligeable.
#
# De plus, les graphiques diagnostiques suggèrent
# une non-normalité et une hétéroscédasticité des résidus.
#
# En conclusion, le modèle permet d'identifier certaines
# associations significatives, mais sa capacité explicative
# et prédictive reste limitée.
# Les résultats doivent être interprétés avec prudence.

# C5.6 — Comparaison du modèle complet et du modèle restreint ----

# Modèle restreint sans la qualité de l'alimentation ----
modele_restreint <- lm(
  glycemie ~ age + imc + tabagisme + activite_min_sem,
  data = donnees_modele
)

# Résultats du modèle restreint ----
summary(modele_restreint)

# Comparaison des modèles emboîtés par ANOVA ----

# H0 : l'ajout de la qualité de l'alimentation n'améliore pas le modèle.
# H1 : l'ajout de la qualité de l'alimentation améliore le modèle.

anova(modele_restreint, modele_glycemie)

# Vérification de la multicolinéarité ----

# Corrélations entre les prédicteurs quantitatifs
cor(
  donnees_modele %>%
    select(age, imc, activite_min_sem)
)
# Interprétation des corrélations ----
# Les corrélations entre les prédicteurs quantitatifs sont faibles :
# âge et IMC : r = 0,128
# âge et activité physique : r = -0,041
# IMC et activité physique : r = -0,109
#
# Aucune corrélation forte n'est observée entre ces variables.
# Ces résultats ne suggèrent donc pas de multicolinéarité
# importante entre les prédicteurs quantitatifs.
# Cette vérification ne couvre toutefois pas les variables
# qualitatives du modèle.


# Bilan de la comparaison des modèles ----
# Le modèle complet présente un R² ajusté légèrement supérieur
# à celui du modèle restreint (0,1532 contre 0,1468).
# Son erreur standard résiduelle est également plus faible
# (16,04 contre 16,10 mg/dL).
#
# Le test F de comparaison des modèles emboîtés est significatif :
# F(2, 1492) = 6,65 ; p = 0,0013.
# L'ajout de la qualité de l'alimentation améliore donc
# significativement l'ajustement du modèle.
#
# Nous retenons le modèle complet, car il présente un meilleur
# ajustement et la qualité de l'alimentation apporte une
# information supplémentaire statistiquement significative.
#
# Toutefois, l'amélioration du pouvoir explicatif reste modeste.
# Les violations possibles des hypothèses de la régression
# invitent à interpréter les résultats avec prudence.

# C6 — Régression logistique ----

# C6.1 — Création de la variable binaire ----

donnees_logistique <- donnees_modele %>%
  mutate(
    glycemie_elevee = if_else(glycemie >= 126, 1, 0)
  )

# Vérification de la répartition des patients ----
table(donnees_logistique$glycemie_elevee)

# Interprétation de la répartition des patients ----
# Sur 1499 patients, 1449 (96,7 %) présentent une glycémie
# inférieure à 126 mg/dL et 50 (3,3 %) une glycémie >= 126 mg/dL.
#
# Les deux catégories sont fortement déséquilibrées.
# Ce déséquilibre devra être pris en compte lors de
# l'évaluation des performances du modèle logistique.

# C6.2 — Ajustement de la régression logistique ----

modele_logistique <- glm(
  glycemie_elevee ~ age + imc + tabagisme,
  data = donnees_logistique,
  family = binomial
)

# Résultats du modèle ----
summary(modele_logistique)

# C6.3 — Calcul des odds ratios ----

# Transformation des coefficients en odds ratios ----
exp(coef(modele_logistique))


# Interprétation des odds ratios ----
# Âge : OR = 1,104 ; p < 0,001.
# Chaque année supplémentaire est associée à une augmentation
# de 10,4 % des odds de glycémie élevée,
# à IMC et tabagisme identiques.
#
# IMC : OR = 1,090 ; p = 0,0123.
# Chaque unité supplémentaire d'IMC est associée à une
# augmentation de 9,0 % des odds de glycémie élevée,
# à âge et tabagisme identiques.
#
# Tabagisme : OR = 0,548 ; p = 0,2232.
# Les fumeurs présentent des odds estimées de glycémie élevée
# inférieures de 45,2 % à celles des non-fumeurs,
# à âge et IMC identiques.
# Toutefois, cette association n'est pas statistiquement
# significative. Nous ne pouvons donc pas conclure à une
# association entre le tabagisme et la glycémie élevée.
#
# Ces résultats décrivent des associations statistiques
# et ne permettent pas d'établir des relations causales.
# Les odds ratios ne correspondent pas directement
# à des variations de probabilité.

# Intervalles de confiance à 95 % des odds ratios ----
exp(confint(modele_logistique))

# Interprétation des intervalles de confiance ----

# Intercept : OR = 0,00000811 ; p < 0,001.
# IC 95 % [0,000000555 ; 0,0000924].
# Il correspond aux odds estimées pour un patient non-fumeur,
# âgé de 0 an et présentant un IMC de 0.
# Ce profil étant irréaliste, l'intercept n'a pas
# d'interprétation clinique pertinente dans notre analyse.

# Âge : IC 95 % [1,077 ; 1,134].
# L'intervalle exclut 1 et confirme une association positive
# statistiquement significative, à IMC et tabagisme identiques.
#
# IMC : IC 95 % [1,020 ; 1,168].
# L'intervalle exclut également 1 et confirme une association
# positive significative, à âge et tabagisme identiques.
#
# Tabagisme : IC 95 % [0,184 ; 1,323].
# L'intervalle contient 1 et reste relativement large.
# Nous ne pouvons pas conclure à une association
# statistiquement significative, à âge et IMC identiques.
#
# Les intervalles de confiance confirment les conclusions
# obtenues à partir des tests de significativité.

# C6 — Évaluation du modèle logistique ----

# Calcul des probabilités prédites ----
donnees_logistique$proba_predite <- predict(
  modele_logistique,
  type = "response"
)

# Résumé des probabilités prédites ----
summary(donnees_logistique$proba_predite)

# Interprétation des probabilités prédites ----
# Les probabilités prédites varient de 0,013 % à 43,72 %.
# La probabilité moyenne est de 3,34 %, ce qui correspond
# à la proportion de patients ayant une glycémie >= 126 mg/dL.
#
# La médiane est de 0,97 %, indiquant que la majorité
# des patients présentent de faibles probabilités prédites.
#
# Aucune probabilité prédite ne dépasse 50 %.
# Avec un seuil de classification de 0,5, le modèle
# classerait donc tous les patients dans la catégorie 0.
#
# Une évaluation par courbe ROC et AUC est nécessaire
# pour apprécier sa capacité de discrimination.


# Calcul de la courbe ROC ----

roc_modele <- roc(
  response = donnees_logistique$glycemie_elevee,
  predictor = donnees_logistique$proba_predite,
  levels = c(0, 1),
  direction = "<"
)

# Calcul de l'aire sous la courbe (AUC) ----
auc(roc_modele)

# Interprétation de l'AUC ----
# L'AUC du modèle logistique est de 0,8501.
# Cette valeur indique une bonne capacité de discrimination
# entre les patients présentant une glycémie >= 126 mg/dL
# et ceux dont la glycémie est inférieure à ce seuil.
#
# Le modèle attribue généralement des probabilités plus élevées
# aux patients présentant réellement une glycémie élevée.
#
# Cette bonne discrimination contraste avec le fait qu'aucune
# probabilité prédite ne dépasse le seuil de classification de 0,5.
#
# L'AUC a toutefois été calculée sur les données utilisées
# pour ajuster le modèle, ce qui peut surestimer ses performances
# sur de nouveaux patients.
# De plus, seuls 50 patients appartiennent à la catégorie 1.

# Affichage de la courbe ROC ----
plot(
  roc_modele,
  main = "Courbe ROC du modèle logistique",
  col = "blue",
  lwd = 2,
  print.auc = TRUE
)

# Ajout de la diagonale de référence ----
abline(a = 1, b = -1, lty = 2, col = "grey")

# Enregistrement de la courbe ROC ----

png(
  filename = "result/C6_courbe_ROC.png",
  width = 1200,
  height = 900,
  res = 150
)

plot(
  roc_modele,
  main = "Courbe ROC du modèle logistique",
  col = "blue",
  lwd = 2,
  print.auc = TRUE
)

abline(a = 1, b = -1, lty = 2, col = "grey")

dev.off()

# Évaluation de la classification au seuil de 0,5 ----

# Création des classes prédites ----
donnees_logistique <- donnees_logistique %>%
  mutate(
    classe_predite = if_else(proba_predite >= 0.5, 1, 0)
  )

# Matrice de confusion ----
table(
  Observe = donnees_logistique$glycemie_elevee,
  Predit = donnees_logistique$classe_predite
)

# Interprétation de la matrice de confusion ----
# Au seuil de classification de 0,5, le modèle prédit
# systématiquement la catégorie 0 (glycémie < 126 mg/dL).
#
# Sur les 1499 patients :
# - 1449 patients négatifs sont correctement classés ;
# - aucun des 50 patients positifs n'est identifié.
#
# Accuracy = 96,7 %
# Sensibilité = 0 %
# Spécificité = 100 %
#
# L'accuracy élevée est trompeuse en raison du fort
# déséquilibre entre les deux catégories.
#
# Malgré une bonne discrimination globale (AUC = 0,850),
# le modèle ne détecte aucun patient positif au seuil de 0,5.
#
# Ce résultat illustre la différence entre la capacité
# de discrimination du modèle et sa performance
# de classification à un seuil donné.
#
# Un autre seuil pourrait être étudié, mais son choix
# devrait dépendre de l'objectif de l'analyse.

# C7 — Exploration multivariée des données ----

# C7.1 — Sélection et renommage des variables ----

donnees_acp <- donnees_fusionnees %>%
  select(
    age,
    imc,
    glycemie,
    insuline,
    activite_min_sem,
    `Sommeil..h.nuit.`,
    `Score.alimentation..0.10.`
  ) %>%
  rename(
    sommeil_h_nuit = `Sommeil..h.nuit.`,
    score_alimentaire = `Score.alimentation..0.10.`
  )

# Vérification de la structure des données ----
str(donnees_acp)

# C7.1 — Vérification des valeurs manquantes ----

# Nombre de valeurs manquantes par variable ----
colSums(is.na(donnees_acp))

# Nombre de patients ayant au moins une valeur manquante ----
sum(!complete.cases(donnees_acp))

# C7.1 — Gestion des valeurs manquantes ----

# Exclusion des observations incomplètes ----
donnees_acp_clean <- na.omit(donnees_acp)

# Vérification du nombre d'observations conservées ----
nrow(donnees_acp_clean)

# C7.1 — Examen des échelles de mesure ----

# Statistiques descriptives des sept variables ----
summary(donnees_acp_clean)

# Écarts-types des sept variables ----
sapply(donnees_acp_clean, sd)

# C7.1 — Recherche des durées de sommeil aberrantes ----

# Identifier les patients déclarant plus de 24 heures de sommeil ----
donnees_acp_clean %>%
  filter(sommeil_h_nuit > 24)

# C7.1 — Traitement de la durée de sommeil aberrante ----

# Remplacer la valeur impossible par NA ----
donnees_acp_clean <- donnees_acp_clean %>%
  mutate(
    sommeil_h_nuit = if_else(
      sommeil_h_nuit > 24,
      NA_real_,
      sommeil_h_nuit
    )
  )

# Exclure les observations incomplètes ----
donnees_acp_clean <- na.omit(donnees_acp_clean)

# Vérifier le nombre de patients conservés ----
nrow(donnees_acp_clean)

# Vérifier la nouvelle distribution du sommeil ----
summary(donnees_acp_clean$sommeil_h_nuit)

# C7.1 — Justification des prétraitements ----
# Les sept variables sélectionnées sont quantitatives.
# Deux observations ont été exclues :
# - un âge aberrant de 278 ans ;
# - une durée de sommeil impossible de 64 heures par nuit.
# L'analyse porte donc sur 1498 patients.
#
# Les variables présentent des unités et des dispersions différentes.
# Un centrage-réduction est nécessaire avant l'ACP afin d'éviter
# que les variables ayant les plus grandes variances dominent l'analyse.

# C7.1 — Centrage et réduction des variables ----

# Standardiser les sept variables ----
donnees_acp_standardisees <- scale(donnees_acp_clean)

# Vérifier les moyennes après standardisation ----
round(colMeans(donnees_acp_standardisees), 3)

# Vérifier les écarts-types après standardisation ----
round(apply(donnees_acp_standardisees, 2, sd), 3)

# Interprétation de la standardisation ----
# Les sept variables ont été centrées et réduites.
# Après standardisation, chaque variable présente une moyenne
# de 0 et un écart-type de 1.
# Les différences d'échelles ne domineront donc pas l'ACP.
#
# Le jeu de données final comprend 1498 patients
# et 7 variables quantitatives.

# C7.2 — Analyse en composantes principales ----

# Réalisation de l'ACP ----
modele_acp <- prcomp(
  donnees_acp_standardisees,
  center = FALSE,
  scale. = FALSE
)

# Affichage des résultats ----
summary(modele_acp)

# C7.2 — Interprétation des composantes principales ----
# L'ACP a permis d'obtenir 7 composantes principales.
# La première composante (PC1) explique 27,30 % de la variance.
# La deuxième composante (PC2) explique 17,24 % de la variance.
#
# Ensemble, PC1 et PC2 résument 44,54 % de la variance totale.
# Les trois premières composantes en expliquent 59,09 %.
#
# La représentation des patients sur les deux premiers axes
# ne restituera donc qu'une partie de la variabilité des données.

# C7.2 — Coordonnées des variables sur les composantes ----
round(modele_acp$rotation, 3)

# C7.2 — Interprétation des deux premières composantes ----
# PC1 explique 27,30 % de la variance totale.
# Elle est principalement associée à l'insuline (0,540),
# à l'IMC (0,521) et à la glycémie (0,490).
# Ces trois variables évoluent dans le même sens sur cet axe.
# PC1 peut être interprétée comme un axe de variation métabolique.
#
# PC2 explique 17,24 % de la variance totale.
# Elle oppose principalement le score alimentaire, l'IMC
# et l'insuline (coefficients positifs) à l'âge et à la
# durée du sommeil (coefficients négatifs).
# Son interprétation est plus complexe.
#
# Les deux premières composantes expliquent ensemble
# 44,54 % de la variance totale.
# Ces associations sont descriptives et non causales.

# C7.3 — Graphique de la variance expliquée ----

# Représenter la variance expliquée par chaque composante ----
fviz_eig(
  modele_acp,
  addlabels = TRUE
)

# C7.3 — Enregistrement du scree plot ----
ggsave(
  "result/C7_scree_plot.png",
  plot = last_plot(),
  width = 9,
  height = 6,
  dpi = 300
)
# C7.3 — Interprétation du scree plot ----
# Le graphique montre une forte diminution de la variance expliquée
# entre PC1 et PC2, suggérant un coude après la première composante.
# La décroissance devient ensuite plus progressive.
#
# Toutefois, PC1 n'explique que 27,30 % de la variance totale.
# Le critère de Kaiser suggère de retenir trois composantes,
# dont les valeurs propres sont supérieures à 1.
#
# Nous retenons donc trois composantes pour l'analyse exploratoire.
# Elles expliquent ensemble 59,09 % de la variance totale.

# C7.3 — Contributions des variables à PC3 ----

fviz_contrib(
  modele_acp,
  choice = "var",
  axes = 3
)

# C7.3 — Interprétation des contributions à PC3 ----
# PC3 explique 14,54 % de la variance totale.
# L'activité physique contribue principalement à cet axe (57,6 %).
# Le score alimentaire (19,2 %) et l'âge (15,3 %)
# présentent également des contributions supérieures à la moyenne.
#
# PC3 apporte une dimension principalement liée à l'activité physique,
# différente du profil métabolique représenté par PC1.


# C7.3 — Contributions des variables à PC1 ----

fviz_contrib(
  modele_acp,
  choice = "var",
  axes = 1
)

# C7.3 — Enregistrement des contributions à PC1 et PC3 ----

# Contributions à PC1 ----
graphique_pc1 <- fviz_contrib(
  modele_acp,
  choice = "var",
  axes = 1
)

ggsave(
  "result/C7_contributions_PC1.png",
  plot = graphique_pc1,
  width = 9,
  height = 6,
  dpi = 300
)

# Contributions à PC3 ----
graphique_pc3 <- fviz_contrib(
  modele_acp,
  choice = "var",
  axes = 3
)

ggsave(
  "result/C7_contributions_PC3.png",
  plot = graphique_pc3,
  width = 9,
  height = 6,
  dpi = 300
)

# C7.3 — Interprétation des contributions à PC1 ----
# PC1 explique 27,30 % de la variance totale.
# Les principales contributions proviennent de l'insuline (29,2 %),
# de l'IMC (27,1 %) et de la glycémie (24,0 %).
#
# Ces trois variables contribuent ensemble à environ 80 % de PC1.
# Leurs coefficients étant positifs, PC1 peut être interprétée
# comme un axe de variation métabolique.
#
# Les patients ayant un score élevé sur PC1 tendent à présenter
# des valeurs plus élevées d'insuline, d'IMC et de glycémie.
# Cette interprétation est descriptive et non causale.

# C7.3 — Contributions des variables à PC2 ----
fviz_contrib(
  modele_acp,
  choice = "var",
  axes = 2
)

# C7.3 — Enregistrement des contributions à PC2 ----
graphique_pc2 <- fviz_contrib(
  modele_acp,
  choice = "var",
  axes = 2
)

ggsave(
  "result/C7_contributions_PC2.png",
  plot = graphique_pc2,
  width = 9,
  height = 6,
  dpi = 300
)

# Interprétation de PC2 ----
# PC2 explique 17,24 % de la variance totale.
# Les principales contributions proviennent du score alimentaire,
# de l'âge, de l'IMC, de l'insuline et du sommeil.
# Cette composante oppose principalement le score alimentaire,
# l'IMC et l'insuline (coefficients positifs) à l'âge et
# au sommeil (coefficients négatifs).
# Son interprétation est moins immédiate que celle de PC1.

# C7.3 — Cercle des corrélations ----
fviz_pca_var(
  modele_acp,
  axes = c(1, 2),
  repel = TRUE
)

# C7.3 — Enregistrement du cercle des corrélations ----
graphique_cercle <- fviz_pca_var(
  modele_acp,
  axes = c(1, 2),
  repel = TRUE
)

ggsave(
  "result/C7_cercle_correlations.png",
  plot = graphique_cercle,
  width = 9,
  height = 7,
  dpi = 300
)

# Interprétation du cercle des corrélations ----
# Le cercle des corrélations montre une proximité entre l'IMC
# et l'insuline, suggérant une association positive.
# L'âge et la glycémie présentent également des directions proches.
# L'activité physique et le score alimentaire se situent
# globalement à l'opposé des variables métaboliques sur PC1.
# Certaines variables, notamment l'activité physique et le sommeil,
# sont moins bien représentées sur ce plan.
# Les deux premières composantes n'expliquant que 44,54 %
# de la variance totale, les interprétations restent prudentes.
# Ces associations ne permettent pas de conclure à des causalités.

# Cercle des corrélations : PC1 et PC2 ----
fviz_pca_var(modele_acp, axes = c(1, 2), repel = TRUE)

# Cercle des corrélations : PC1 et PC3 ----
fviz_pca_var(modele_acp, axes = c(1, 3), repel = TRUE)

# C7.3 — Enregistrement du cercle PC1-PC3 ----
graphique_cercle_13 <- fviz_pca_var(
  modele_acp,
  axes = c(1, 3),
  repel = TRUE
)

ggsave(
  "result/C7_cercle_correlations_PC1_PC3.png",
  plot = graphique_cercle_13,
  width = 9,
  height = 7,
  dpi = 300
)

# Cercle des corrélations : PC2 et PC3 ----
fviz_pca_var(modele_acp, axes = c(2, 3), repel = TRUE)

# C7.3 — Enregistrement du cercle PC2-PC3 ----
graphique_cercle_23 <- fviz_pca_var(
  modele_acp,
  axes = c(2, 3),
  repel = TRUE
)

ggsave(
  "result/C7_cercle_correlations_PC2_PC3.png",
  plot = graphique_cercle_23,
  width = 9,
  height = 7,
  dpi = 300
)

# C7.3.6 — Exploration complémentaire des plans factoriels ----

# Justification du choix des plans complémentaires ----
# Les deux premières composantes expliquent 44,54 % de la
# variance totale. PC3 explique encore 14,54 % et est
# principalement caractérisée par l'activité physique.
#
# J'ai donc choisi d'examiner également les plans PC1-PC3
# et PC2-PC3 pour mieux comprendre le rôle de cette variable
# et les relations moins visibles sur le plan PC1-PC2.
#
# Ces représentations complètent l'analyse, mais ne permettent
# pas d'établir de relations causales.


# C7.3.7 — Cercle des corrélations : PC1 et PC3 ----

# Créer le cercle des corrélations ----
graphique_cercle_13 <- fviz_pca_var(
  modele_acp,
  axes = c(1, 3),
  repel = TRUE
)

# Afficher le graphique ----
print(graphique_cercle_13)

# Enregistrer le graphique ----
ggsave(
  "result/C7_cercle_correlations_PC1_PC3.png",
  plot = graphique_cercle_13,
  width = 9,
  height = 7,
  dpi = 300
)

# Interprétation du cercle PC1-PC3 ----
# L'activité physique apparaît beaucoup plus clairement
# sur ce plan, avec une flèche longue orientée vers le haut.
# Cela confirme son rôle important dans PC3.
#
# L'IMC, l'insuline et la glycémie restent orientés vers
# la droite, conformément à leur contribution à PC1.
#
# Le score alimentaire est orienté vers le haut et la gauche,
# relativement proche de l'activité physique.
#
# Ce plan explique 41,84 % de la variance totale.
# Il permet de mieux visualiser l'activité physique,
# même s'il résume légèrement moins de variance que PC1-PC2.


# C7.3.8 — Cercle des corrélations : PC2 et PC3 ----

# Créer le cercle des corrélations ----
graphique_cercle_23 <- fviz_pca_var(
  modele_acp,
  axes = c(2, 3),
  repel = TRUE
)

# Afficher le graphique ----
print(graphique_cercle_23)

# Enregistrer le graphique ----
ggsave(
  "result/C7_cercle_correlations_PC2_PC3.png",
  plot = graphique_cercle_23,
  width = 9,
  height = 7,
  dpi = 300
)

# Interprétation du cercle PC2-PC3 ----
# L'activité physique reste la variable la plus fortement
# associée à PC3.
#
# Le score alimentaire contribue à la fois à PC2 et à PC3.
#
# L'âge, la glycémie et le sommeil sont situés du côté négatif
# de PC2, tandis que l'IMC et l'insuline se trouvent
# du côté positif.
#
# Ce plan explique 31,78 % de la variance totale.
# Il est surtout utile pour mieux comprendre les
# caractéristiques de PC3.


# C7.3.9 — Bilan de l'analyse des composantes ----

# PC1 explique 27,30 % de la variance et représente
# principalement une dimension métabolique associée
# à l'insuline, à l'IMC et à la glycémie.
#
# PC2 explique 17,24 % de la variance et oppose plusieurs
# variables, notamment le score alimentaire, l'IMC et
# l'insuline à l'âge et au sommeil.
#
# PC3 explique 14,54 % de la variance et est principalement
# caractérisée par l'activité physique.
#
# Les trois premières composantes expliquent ensemble
# 59,09 % de la variance totale.
#
# L'ACP met en évidence plusieurs dimensions de variation
# des données, sans permettre d'établir des relations causales.

# C7.4 — Représentation des patients sur PC1 et PC2 ----

# Afficher les patients sur le plan factoriel ----
fviz_pca_ind(
  modele_acp,
  axes = c(1, 2),
  repel = TRUE
)

# Afficher uniquement les points, sans les numéros des patients ----
fviz_pca_ind(
  modele_acp,
  axes = c(1, 2),
  geom = "point"
)

# C7.4 — Interprétation de la répartition des patients ----
# Les 1 498 patients forment un nuage relativement continu,
# principalement concentré autour du centre du graphique.
# Aucun regroupement nettement distinct n'est visible.
#
# Quelques patients se distinguent par des coordonnées élevées
# sur PC1, suggérant des profils métaboliques particuliers,
# notamment concernant l'insuline, l'IMC et la glycémie.
#
# La dispersion sur PC2 reflète également des différences
# entre les patients, sans séparation évidente en groupes.
#
# Les deux premières composantes n'expliquant que 44,54 %
# de la variance totale, cette représentation reste partielle.
# Les observations sont descriptives et non causales.

# C7.4 — Enregistrement de la représentation des patients ----
graphique_patients <- fviz_pca_ind(
  modele_acp,
  axes = c(1, 2),
  geom = "point"
)

ggsave(
  "result/C7_repartition_patients_PC1_PC2.png",
  plot = graphique_patients,
  width = 9,
  height = 7,
  dpi = 300
)


# Parce que j'avais envie de savoir
# C7.5 — Exploration complémentaire des profils métaboliques ----

# Récupérer les coordonnées des patients sur PC1 ----
scores_pc1 <- modele_acp$x[, "PC1"]

# Identifier les patients situés à droite du graphique ----
patients_pc1_eleves <- donnees_acp_clean[
  scores_pc1 > 3,
  ,
]

# Ajouter leur score sur PC1 ----
patients_pc1_eleves$score_PC1 <- scores_pc1[scores_pc1 > 3]

# Classer les patients du score le plus élevé au plus faible ----
patients_pc1_eleves <- patients_pc1_eleves[
  order(-patients_pc1_eleves$score_PC1),
  ,
]

# Afficher les résultats ----
print(patients_pc1_eleves)

# Compter les patients concernés ----
nrow(patients_pc1_eleves)

# C7.5 — Comparaison des profils métaboliques ----

# Moyennes pour l'ensemble des patients ----
colMeans(
  donnees_acp_clean[, c("age", "imc", "glycemie", "insuline")]
)

# Moyennes pour les patients avec PC1 > 3 ----
colMeans(
  patients_pc1_eleves[, c("age", "imc", "glycemie", "insuline")]
)

# C7.5 — Interprétation des profils avec PC1 élevé ----
# Une exploration complémentaire a permis d'identifier 40 patients
# présentant un score supérieur à 3 sur PC1, soit 2,7 % de la cohorte.
#
# Ces patients présentent des moyennes plus élevées que l'ensemble
# de la cohorte pour l'âge (71,3 contre 50,7 ans),
# l'IMC (31,8 contre 25,4), la glycémie
# (156,5 contre 93,4 mg/dL) et l'insuline (16,2 contre 9,4).
#
# Ces résultats illustrent le caractère principalement
# métabolique de PC1.
#
# Toutefois, les profils individuels restent hétérogènes :
# certains patients présentent surtout une glycémie élevée,
# tandis que d'autres se distinguent davantage par leur IMC
# et leur insuline.
#
# Le seuil PC1 > 3 a été choisi à titre exploratoire.
# Cette analyse descriptive ne permet pas d'identifier
# un sous-groupe clinique ni d'établir des relations causales.
