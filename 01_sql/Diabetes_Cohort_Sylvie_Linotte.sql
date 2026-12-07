-- Q1.1
SELECT * 
FROM patients
LIMIT 10;

--Q1.2
SELECT patient_id, age, sex, glucose_mg_dl 
FROM patients
WHERE age > 80 
ORDER BY age DESC;
-- The first row contains an impossible age.

--Q1.3
SELECT centre_name 
FROM care_centres
WHERE region LIKE 'Wallonie%' 
ORDER BY centre_name;

--Q1.4
SELECT DISTINCT blood_group 
FROM patients;

--Q1.5 
SELECT patient_id, age, glucose_mg_dl 
FROM patients
WHERE glucose_mg_dl >= 126 
ORDER BY glucose_mg_dl DESC;
-- 50 rows

--Q1.6
SELECT * 
FROM treatments 
WHERE patient_id = 'P335' 
ORDER BY start_date;

--Q1.7
SELECT measure_date, glucose_mg_dl, weight_kg, hba1c_pct
FROM glucose_history
WHERE patient_id = 'P365'
ORDER BY measure_date;
--The patient's history starts on 2020-04-05.

--Q1.8
SELECT patient_id, sex
FROM patients
WHERE sex IS NULL;

-- Q2.1
SELECT COUNT(*)
FROM patients;

SELECT COUNT(*)
FROM glucose_history;

SELECT COUNT(*)
FROM consultations;

-- Q2.2
SELECT MIN(age), MAX(age),
       ROUND(AVG(age)::numeric, 2),
       ROUND(AVG(glucose_mg_dl)::numeric, 1)
FROM patients;
---- The average age is not reliable because an extreme impossible age affects the mean.

--Q2.3
SELECT sex, COUNT(*)
FROM patients
GROUP BY sex;
-- 12 different values. 929 women, 566 men and 5 unknown.

--Q2.4
SELECT corticosteroids, COUNT(*)
FROM patients
GROUP BY corticosteroids;
-- NA, Na and na are inconsistent values and should be checked. There are also 2 NULL values.

--Q2.5
SELECT activity_level, COUNT(*)
FROM lifestyle
GROUP BY activity_level;
---- "faible" should be "Faible".

-- Q2.6 Nombre de mesures et de patients par année
SELECT
    SUBSTR(measure_date::text, 1, 4) AS annee,
    COUNT(*) AS nombre_mesures,
    COUNT(DISTINCT patient_id) AS nombre_patients
FROM glucose_history
GROUP BY annee
ORDER BY annee;
-- Q2.6 : De 2020 à 2023, seules les données historiques de 46 patients du centre C21 sont disponibles.
-- Ces années ne sont donc pas directement comparables aux années 2024 à 2026.

-- Q2.7 Nombre de traitements et de patients par catégorie
SELECT
    drug_class,
    COUNT(*) AS nombre_traitements,
    COUNT(DISTINCT patient_id) AS nombre_patients
FROM treatments
GROUP BY drug_class
ORDER BY nombre_traitements DESC;
-- Les antidiabétiques sont la catégorie la plus fréquente.
-- On compte 1 375 traitements pour 1 345 patients distincts.
-- Certains patients ont donc plusieurs lignes de traitements antidiabétiques.
-- Les autres catégories comptent autant de traitements que de patients.

-- Q2.8 
-- Vérification des colonnes de consultations

SELECT *
FROM consultations
LIMIT 5;

SELECT
    patient_id,
    consult_date,
    consult_type,
    provider,
    reason,
    COUNT(*) AS nombre_occurrences
FROM consultations
GROUP BY
    patient_id,
    consult_date,
    consult_type,
    provider,
    reason
HAVING COUNT(*) > 1
ORDER BY nombre_occurrences DESC;
-- Une consultation du patient P554, datée du 13/04/2025, apparaît deux fois à l'identique.
-- Il existe donc un doublon exact dans consultations.

-- Q2.8 
-- Recherche des doublons dans family_history

SELECT
    patient_id,
    relative,
    condition,
    COUNT(*) AS nombre_occurrences_fh
FROM family_history
GROUP BY
    patient_id,
    relative,
    condition
HAVING COUNT(*) > 1
ORDER BY nombre_occurrences_fh DESC;
-- consultations : 1 doublon exact (patient P554).
-- family_history : 10 groupes de doublons exacts.
-- Chaque groupe apparaît 2 fois.
-- Au total, 11 lignes excédentaires ont été identifiées.

-- Q2.9 Plusieurs mesures de glycémie le même jour

SELECT
    patient_id,
    measure_date,
    COUNT(*) AS nombre_mesures
FROM glucose_history
GROUP BY
    patient_id,
    measure_date
HAVING COUNT(*) > 1
ORDER BY nombre_mesures DESC;
-- Deux patients présentent plusieurs mesures de glycémie le même jour :
-- P712 (18/12/2025) et P799 (23/02/2026). Chacun possède 2 mesures à cette date.
-- Ces mesures ne sont pas nécessairement des doublons.

-- Q2.10 Les cinq valeurs de glycémie les plus fréquentes

SELECT
    glucose_mg_dl,
    COUNT(*) AS nombre_occurrences
FROM glucose_history
GROUP BY glucose_mg_dl
ORDER BY nombre_occurrences DESC
LIMIT 5;
-- La valeur la plus fréquente est 58 mg/dL (114 occurrences).
-- Cette glycémie correspond à une hypoglycémie.
-- Sa fréquence anormalement élevée suggère une anomalie des données.
-- Les mesures sont conservées, car leur caractère erroné n'est pas prouvé.


-- Q3.1 - R1 : Harmoniser les valeurs féminines
UPDATE patients
SET sex = 'F'
WHERE LOWER(sex) IN ('f', 'femme');

-- Q3.1 - R1 : Harmoniser les valeurs masculines
UPDATE patients
SET sex = 'M'
WHERE LOWER(sex) IN ('m', 'h', 'homme');

-- Q3.1 - R1 : Harmoniser les valeurs inconnues
UPDATE patients
SET sex = 'Unknown'
WHERE sex IS NULL
   OR sex NOT IN ('F', 'M');

-- Q3.1 - Vérification finale après nettoyage
SELECT
    sex,
    COUNT(*) AS nombre_patients
FROM patients
GROUP BY sex
ORDER BY sex;

-- Q3.2 - Identifier les valeurs anormales avant nettoyage

SELECT patient_id, corticosteroids
FROM patients
WHERE corticosteroids IS NULL
   OR LOWER(corticosteroids) = 'na';
-- Q3.2 - Vérifier les traitements des patients concernés

SELECT *
FROM treatments
WHERE drug_class = 'Corticoïdes'
  AND patient_id IN (
      SELECT patient_id
      FROM patients
      WHERE corticosteroids IS NULL
         OR LOWER(corticosteroids) = 'na'
  );

-- Q3.2 - R2 : Nettoyer les valeurs de corticosteroids

UPDATE patients
SET corticosteroids = 'Non'
WHERE corticosteroids IS NULL
   OR LOWER(corticosteroids) = 'na';
-- Q3.2 - Vérification après nettoyage

SELECT
    corticosteroids,
    COUNT(*) AS nombre_patients
FROM patients
GROUP BY corticosteroids
ORDER BY corticosteroids;
-- Aucun des 8 patients ne présente une valeur anormale
-- ne reçoit de traitement enregistré dans la classe Corticoïdes.
-- Après nettoyage : 1372 Non et 128 Oui.

-- Q3.3 - Identifier les âges impossibles

SELECT
    patient_id,
    age
FROM patients
WHERE age > 110
ORDER BY age DESC;

-- Q3.3 - R3 : Corriger les âges impossibles

UPDATE patients
SET age = NULL
WHERE age > 110;

-- Q3.3 - Vérifier les âges après nettoyage

SELECT
    MIN(age) AS age_minimum,
    MAX(age) AS age_maximum,
    ROUND(AVG(age), 2) AS age_moyen
FROM patients;
-- Un patient (P144) avait un âge impossible de 278 ans. Cet âge a été remplacé par NULL.
-- L'âge moyen passe de 50,90 à 50,75 ans, soit une diminution de 0,15 an.


-- Q3.4 - R4 : Harmoniser le niveau d'activité
UPDATE lifestyle
SET activity_level = 'Faible'
WHERE activity_level = 'faible';

-- Q3.4 - Vérifier les niveaux d'activité après nettoyage

SELECT
    activity_level,
    COUNT(*) AS nombre_patients
FROM lifestyle
GROUP BY activity_level
ORDER BY activity_level;

-- Q3.5 - R5 : Créer une table consultations sans doublons

CREATE TABLE consultations_clean AS
SELECT DISTINCT *
FROM consultations;

-- Q3.5 - R5 : Créer une table family_history sans doublons

CREATE TABLE family_history_clean AS
SELECT DISTINCT *
FROM family_history;

-- Q3.5 - Vérifier le nombre de lignes des tables nettoyées

SELECT COUNT(*) AS nombre_consultations
FROM consultations_clean;

SELECT COUNT(*) AS nombre_antecedents
FROM family_history_clean;

-- Q4.1 — Répartition des patients par sexe

SELECT
    sex,
    COUNT(*) AS nombre_patients,
    ROUND(
        100.0 * COUNT(*) / (SELECT COUNT(*) FROM patients),
        1
    ) AS pourcentage,
    ROUND(AVG(age), 2) AS age_moyen
FROM patients
GROUP BY sex
ORDER BY sex;

-- Résultats :
-- F : 929 patients (61,9 %), âge moyen de 50,44 ans.
-- M : 566 patients (37,7 %), âge moyen de 51,27 ans.
-- Unknown : 5 patients (0,3 %), âge moyen de 48,80 ans.
-- La cohorte est majoritairement féminine.
-- L'âge moyen est relativement similaire entre les femmes et les hommes.

-- Q4.2 — Répartition des patients par catégorie de glycémie

SELECT
    CASE
        WHEN glucose_mg_dl < 100 THEN 'Normal'
        WHEN glucose_mg_dl < 126 THEN 'Impaired'
        ELSE 'Diabetes range'
    END AS glucose_category,
    COUNT(*) AS n_patients,
    ROUND(AVG(age), 2) AS age_moyen
FROM patients
GROUP BY glucose_category;
-- Résultats :
-- Normal : 1104 patients, âge moyen de 48,20 ans.
-- Impaired : 346 patients, âge moyen de 55,83 ans.
-- Diabetes range : 50 patients, âge moyen de 71,78 ans.
-- L'âge moyen augmente avec la catégorie de glycémie.

-- Q4.3 — Nombre de consultations par année

SELECT
    SUBSTR(consult_date::text, 1, 4) AS annee,
    COUNT(*) AS nombre_consultations
FROM consultations_clean
GROUP BY annee
ORDER BY annee;
SELECT
    MIN(consult_date) AS premiere_consultation,
    MAX(consult_date) AS derniere_consultation
FROM consultations_clean;
-- Augmentation de 16,59 % des consultations entre 2024 et 2025.
-- En 2023, seulement 88 consultations malgré des données dès le 24 janvier : la couverture des données pourrait être incomplète.
-- En 2026, les données s'arrêtent au 22 juin (tjs en cours) Seules les années 2024 et 2025 sont directement comparables.

-- Q4.4 — Nombre de consultations par type

SELECT
    consult_type,
    COUNT(*) AS nombre_consultations
FROM consultations_clean
GROUP BY consult_type
ORDER BY nombre_consultations DESC;
-- La médecine générale est le type de consultation le plus fréquent (893).
-- Elle est suivie du suivi diabétologique (824) et de l'endocrinologie (801).
-- Les consultations de prévention et de bilan sont les moins fréquentes.

-- Q4.5 — Mesures de glycémie >= 126 mg/dL

SELECT
    COUNT(*) AS nombre_mesures_elevees,
    COUNT(DISTINCT patient_id) AS nombre_patients_concernes
FROM glucose_history
WHERE glucose_mg_dl >= 126;
-- 450 mesures de glycémie >= 126 mg/dL concernent 82 patients distincts.
-- Certains patients présentent donc plusieurs mesures élevées.

-- Q4.6 — Nombre de mesures et HbA1c moyenne par année

SELECT
    SUBSTR(measure_date::text, 1, 4) AS annee,
    COUNT(*) AS nombre_mesures,
    ROUND(AVG(hba1c_pct)::numeric, 2) AS hba1c_moyenne
FROM glucose_history
GROUP BY annee
ORDER BY annee;
-- L'HbA1c moyenne reste stable, autour de 7,1 %, entre 2020 et 2026.
-- Les années 2020 à 2023 comptent seulement 92 mesures chacune,
-- contre plusieurs milliers à partir de 2024.

-- Q4.7 — Vérification des noms de médicaments
SELECT DISTINCT drug_name
FROM treatments;

-- Q4.7 — Nombre de traitements encore en cours
SELECT
    COUNT(*) AS traitements_en_cours
FROM treatments
WHERE end_date IS NULL
  AND drug_name <> 'Aucun traitement';
-- 1194 traitements sont encore en cours (sans date de fin),
-- après exclusion des lignes "Aucun traitement".

-- Q5.1 — Glycémie moyenne selon le niveau de stress

SELECT
    l.stress_level,
    COUNT(*) AS n_patients,
    ROUND(AVG(p.glucose_mg_dl)::numeric, 1) AS avg_glucose
FROM patients AS p
JOIN lifestyle AS l ON l.patient_id = p.patient_id
GROUP BY l.stress_level;
-- Faible : 370 patients, glycémie moyenne de 90,6 mg/dL.
-- Modéré : 730 patients, glycémie moyenne de 93,0 mg/dL.
-- Élevé : 400 patients, glycémie moyenne de 96,7 mg/dL.
-- La glycémie moyenne augmente avec le niveau de stress.

-- Q5.2 — Glycémie moyenne selon le niveau d'activité physique

SELECT
    l.activity_level,
    COUNT(*) AS n_patients,
    ROUND(AVG(p.glucose_mg_dl)::numeric, 1) AS avg_glucose
FROM patients AS p
JOIN lifestyle AS l ON l.patient_id = p.patient_id
GROUP BY l.activity_level;
-- La glycémie moyenne diminue lorsque le niveau d'activité augmente.
-- Elle passe de 95,5 mg/dL (activité faible) à 92,2 mg/dL (activité élevée).

-- Q5.2 — Glycémie moyenne selon le tabagisme

SELECT
    l.smoker,
    COUNT(*) AS n_patients,
    ROUND(AVG(p.glucose_mg_dl)::numeric, 1) AS avg_glucose
FROM patients AS p
JOIN lifestyle AS l ON l.patient_id = p.patient_id
GROUP BY l.smoker;
-- Résultats globaux de Q5.2 :
-- La glycémie moyenne diminue avec l'augmentation de l'activité physique.
-- Elle varie peu selon le tabagisme (93,9 contre 93,3 mg/dL).
-- Le stress présente l'association la plus marquée avec la glycémie.

-- Q5.3 — Nombre de patients par région

SELECT
    c.region,
    COUNT(*) AS n_patients
FROM patient_centre AS p
JOIN care_centres AS c ON p.centre_id = c.centre_id
GROUP BY c.region;
-- Les 1 500 patients sont répartis entre 11 régions.
-- Bruxelles-Capitale compte le plus de patients (195).
-- La Flandre-Occidentale en compte le moins (98).

-- Q5.3 — Nombre de patients par Région belge

SELECT
    CASE
        WHEN c.region LIKE 'Wallonie%' THEN 'Wallonie'
        WHEN c.region LIKE 'Flandre%' THEN 'Flandre'
        ELSE 'Bruxelles-Capitale'
    END AS region_belge,
    COUNT(*) AS n_patients
FROM patient_centre AS p
JOIN care_centres AS c ON p.centre_id = c.centre_id
GROUP BY region_belge
ORDER BY n_patients DESC;
-- Les 1 500 patients sont répartis entre les trois Régions belges.
-- La Wallonie compte le plus de patients (682), suivie de la Flandre (623) et de Bruxelles-Capitale (195).
-- Les provinces ont été regroupées par Région belge.

-- Q5.4 — Nombre de patients et glycémie moyenne par type de centre

SELECT
    c.centre_type,
    COUNT(*) AS n_patients,
    ROUND(AVG(p.glucose_mg_dl)::numeric, 1) AS avg_glucose
FROM patients AS p
JOIN patient_centre AS pc ON p.patient_id = pc.patient_id
JOIN care_centres AS c ON pc.centre_id = c.centre_id
GROUP BY c.centre_type;
-- Les 1 500 patients sont répartis entre quatre types de centres.
-- La glycémie moyenne est la plus élevée dans les hôpitaux généraux
-- (95,2 mg/dL) et la plus faible dans les maisons médicales (91,4 mg/dL).


-- Q5.5 — Patients avec antécédent familial de diabète de type 2 ----

SELECT
    COUNT(*) AS n_patients,
    ROUND(AVG(glucose_mg_dl)::numeric, 1) AS avg_glucose
FROM patients
WHERE patient_id IN (
    SELECT patient_id
    FROM family_history_clean
    WHERE condition = 'Diabète de type 2'
);

-- Q5.5 — Patients sans antécédent familial de diabète de type 2 ----

SELECT
    COUNT(*) AS n_patients,
    ROUND(AVG(glucose_mg_dl)::numeric, 1) AS avg_glucose
FROM patients
WHERE patient_id NOT IN (
    SELECT patient_id
    FROM family_history_clean
    WHERE condition = 'Diabète de type 2'
);
-- Les patients avec antécédent familial de diabète T2 présentent
-- une glycémie moyenne supérieure de 8,2 mg/dL (101,0 contre 92,8).

-- Q5.6 — Glycémie moyenne par médicament antidiabétique

SELECT
    t.drug_name,
    COUNT(DISTINCT p.patient_id) AS n_patients,
    ROUND(AVG(p.glucose_mg_dl)::numeric, 1) AS avg_glucose
FROM patients AS p
JOIN treatments AS t ON p.patient_id = t.patient_id
WHERE t.drug_class = 'Antidiabétiques'
GROUP BY t.drug_name;
-- La metformine est de loin le traitement le plus fréquent.
-- Les trois autres médicaments concernent très peu de patients.
-- Leur glycémie moyenne est beaucoup plus élevée, probablement
-- parce qu'ils sont prescrits à des patients avec un diabète plus sévère.

-- Q5.7 — Stress des patients ayant reçu un antidépresseur

SELECT
    l.stress_level,
    COUNT(*) AS n_patients
FROM lifestyle AS l
WHERE l.patient_id IN (
    SELECT patient_id
    FROM treatments
    WHERE drug_class = 'Antidépresseurs'
)
GROUP BY l.stress_level;

-- Q5.7 — Stress des patients sans antidépresseur

SELECT
    l.stress_level,
    COUNT(*) AS n_patients
FROM lifestyle AS l
WHERE l.patient_id NOT IN (
    SELECT patient_id
    FROM treatments
    WHERE drug_class = 'Antidépresseurs'
)
GROUP BY l.stress_level;
-- Cette étude sur le diabète n'a pas été conçue pour évaluer l'effet des antidépresseurs sur le stress.
-- Les résultats montrent peu de différences entre les groupes, mais il s'agit de données descriptives, sans mesures avant
-- et après traitement. On ne peut donc pas conclure à un effet.

-- Q5.8 — Dernière date de mesure
SELECT MAX(measure_date) AS derniere_mesure
FROM glucose_history;

-- Q5.8 — Traitements commencés après la dernière mesure
SELECT *
FROM treatments
WHERE start_date > (
    SELECT MAX(measure_date)
    FROM glucose_history
)
ORDER BY start_date;
-- Six traitements ont commencé après la dernière mesure de glycémie du 28 juin 2026.
-- Ce n'est pas nécessairement une erreur : des traitements peuvent être prescrits sans nouvelle mesure de glycémie.
-- Les deux tables ne couvrent donc pas exactement la même période.
