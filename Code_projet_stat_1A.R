install.packages("aws.s3")
library(aws.s3)

df <- aws.s3::s3read_using(
  FUN = readRDS,
  object = "s3://manonlemaire/diffusion/projet/stu_qqq.rds",
  bucket = "manonlemaire",
  opts = list(region = "")
)   

library(dplyr)

names(df)[grepl("^ST038|^ST265|^ST266", names(df))]
names(df)[grepl("BULL|SAFE|RISK|BELONG|ESCS", names(df))]

vars_id <- c("CNT", "CNTSCHID", "CNTSTUID")
vars_interet <- c("BULLIED", "FEELSAFE", "SCHRISK")
vars_expl <- c("ST004D01T", "ESCS", "IMMIG", "BELONG", "RELATST",
               "DISCLIM", "TEACHSUP", "FAMSUP", "ST016Q01NA",
               "PV1MATH", "PV1READ", "PV1SCIE")
df_harc <- df %>%
  select(any_of(c(vars_id, vars_interet, vars_expl)),
         starts_with("ST038"), # harcèlement subi, bagarres, racket
         starts_with("ST265"), # sentiment de sécurité
         starts_with("ST266"), # violence vue dans l'établissement
         starts_with("ST034"), # appartenance
         starts_with("ST267"), # relation avec les enseignants
         starts_with("ST273"), # discipline en classe
         starts_with("ST062"), # absentéisme
         starts_with("ST127")) # redoublement

df_fr <- df_harc %>% filter(CNT == "FRA")

saveRDS(df_harc, "base_harcelement.rds")
rm(df); gc()

library(tidyr)

cols_continues <- c("CNTSCHID", "CNTSTUID", "ESCS", "BULLIED", "FEELSAFE", "SCHRISK",
                    "BELONG", "RELATST", "DISCLIM", "TEACHSUP", "FAMSUP",
                    "PV1MATH", "PV1READ", "PV1SCIE")
df_fr <- df_fr %>%
  mutate(across(where(is.numeric) & !any_of(cols_continues), # toutes les colonnes numériques sauf les continues
                ~ ifelse(.x %in% 95:99, NA, .x))) # 95 à 99 deviennent NA, le reste ne change pas

df_fr <- df_fr %>%
  mutate(across(any_of(c("ESCS", "BULLIED", "FEELSAFE", "SCHRISK", "BELONG",
                         "RELATST", "DISCLIM", "TEACHSUP", "FAMSUP")),
                ~ ifelse(.x >= 95, NA, .x))) # un indice standardisé ne dépasse jamais 95

noms_clairs <- c(
  # Identifiants
  pays = "CNT", # code pays (FRA)
  id_etab = "CNTSCHID", # identifiant de l'établissement
  id_eleve = "CNTSTUID", # identifiant de l'élève
  # Profil de l'élève
  sexe = "ST004D01T", # sexe
  niveau_scolaire = "ST001D01T", # niveau (classe) de l'élève
  niveau_social = "ESCS", # indice économique, social et culturel
  statut_migratoire= "IMMIG", # natif / 2e génération / 1re génération
  satisfaction_vie = "ST016Q01NA", # satisfaction de vie de 0 à 10
  # Indices OCDE
  indice_harcelement = "BULLIED", # exposition au harcèlement
  indice_securite = "FEELSAFE", # sentiment de sécurité
  indice_risque_etab = "SCHRISK", # risques et violence dans l'établissement
  indice_appartenance= "BELONG", # sentiment d'appartenance
  indice_relation_prof = "RELATST", # qualité de la relation avec les enseignants
  indice_discipline = "DISCLIM", # climat de discipline en classe
  indice_soutien_prof= "TEACHSUP", # soutien des enseignants
  indice_soutien_famille = "FAMSUP", # soutien familial
  # Scores PISA (1re valeur plausible)
  score_maths = "PV1MATH",
  score_lecture = "PV1READ",
  score_sciences = "PV1SCIE",
  # ST038 : violences subies au cours des 12 derniers mois
  exclu = "ST038Q03NA", # exclu volontairement par d'autres élèves
  moque = "ST038Q04NA", # moqué
  menace = "ST038Q05NA", # menacé
  affaires_prises = "ST038Q06NA", # affaires prises ou détruites
  frappe = "ST038Q07NA", # frappé ou bousculé
  rumeurs = "ST038Q08NA", # victime de rumeurs
  bagarre = "ST038Q09JA", # impliqué dans une bagarre dans l'établissement
  absent_par_peur = "ST038Q10JA", # resté chez soi par sentiment d'insécurité
  racket = "ST038Q11JA", # a donné de l'argent sous la menace
  # ST265 : sentiment de sécurité
  securite_trajet_aller = "ST265Q01JA",
  securite_trajet_retour = "ST265Q02JA",
  securite_classe = "ST265Q03JA",
  securite_autres_lieux = "ST265Q04JA", # couloirs, cantine, toilettes
  # ST266 : violence observée au cours des 4 dernières semaines
  vu_vandalisme = "ST266Q01JA",
  vu_bagarre_blesse= "ST266Q02JA",
  vu_bandes = "ST266Q03JA",
  vu_menace = "ST266Q04JA",
  vu_arme = "ST266Q05JA",
  # ST034 : appartenance à l'établissement
  se_sent_exclu = "ST034Q01TA",
  se_fait_des_amis = "ST034Q02TA",
  se_sent_a_sa_place = "ST034Q03TA",
  se_sent_mal_a_laise = "ST034Q04TA",
  apprecie_des_autres = "ST034Q05TA",
  se_sent_seul = "ST034Q06TA",
  # ST267 : relation avec les enseignants
  profs_respectueux = "ST267Q01JA",
  profs_attentifs = "ST267Q02JA",
  profs_contents_revoir = "ST267Q03JA",
  intimide_par_profs = "ST267Q04JA",
  profs_interesses = "ST267Q05JA",
  profs_amicaux = "ST267Q06JA",
  profs_bien_etre = "ST267Q07JA",
  profs_mechants = "ST267Q08JA",
  # ST273 : discipline en cours de mathématiques
  eleves_n_ecoutent_pas = "ST273Q01JA",
  bruit_desordre = "ST273Q02JA",
  prof_attend_calme = "ST273Q03JA",
  eleves_ne_travaillent_pas = "ST273Q04JA",
  debut_travail_tardif = "ST273Q05JA",
  distraits_numerique = "ST273Q06JA",
  distraits_par_autres = "ST273Q07JA",
  # ST127 : redoublement
  redouble_primaire = "ST127Q01TA",
  redouble_college = "ST127Q02TA",
  redouble_lycee = "ST127Q03TA",
  # ST226 : ancienneté dans l'établissement
  anciennete_etab = "ST226Q01JA",
  # ST062 : absentéisme sur les 2 dernières semaines
  absent_journee = "ST062Q01TA",
  absent_cours = "ST062Q02TA",
  retard = "ST062Q03TA"
)
df_fr <- df_fr %>% rename(any_of(noms_clairs)) # renomme seulement les colonnes présentes
names(df_fr) # vérification : liste des nouveaux noms

lib_frequence_an <- c("Jamais ou presque", "Quelques fois par an", # ST038 (codes 1 à 4)
                      "Quelques fois par mois", "Chaque semaine ou plus")
lib_accord_desc <- c("Tout à fait d'accord", "D'accord", # ST265 et ST034 : 1 = tout à fait d'accord
                     "Pas d'accord", "Pas du tout d'accord")
lib_accord_asc <- c("Pas du tout d'accord", "Pas d'accord", # ST267 : 1 = pas du tout d'accord (sens inverse !)
                    "D'accord", "Tout à fait d'accord")
lib_cours <- c("À chaque cours", "À la plupart des cours", # ST273
               "À certains cours", "Jamais ou presque")
lib_absence <- c("Jamais", "1 ou 2 fois", "3 ou 4 fois", "5 fois ou plus") # ST062
lib_redoublement <- c("Non, jamais", "Oui, une fois", "Oui, deux fois ou plus") # ST127

en_facteur <- function(x, libelles) factor(x, levels = seq_along(libelles), labels = libelles)
df_fr <- df_fr %>%
  mutate(
    # Variables à une seule colonne
    sexe = en_facteur(sexe, c("Fille", "Garçon")), # 1 = fille, 2 = garçon
    statut_migratoire = en_facteur(statut_migratoire, # indice IMMIG de l'OCDE
                                   c("Natif", "2e génération", "1re génération")),
    # Blocs de questions : across() applique la même transformation à plusieurs colonnes
    across(any_of(c("exclu", "moque", "menace", "affaires_prises", "frappe", "rumeurs",
                    "bagarre", "absent_par_peur", "racket")),
           ~ en_facteur(.x, lib_frequence_an)), # ST038 : fréquence sur 12 mois
    across(starts_with("securite_"), ~ en_facteur(.x, lib_accord_desc)), # ST265 : sécurité
    across(starts_with("vu_"), ~ en_facteur(.x, c("Oui", "Non"))), # ST266 : 1 = oui, 2 = non
    across(any_of(c("se_sent_exclu", "se_fait_des_amis", "se_sent_a_sa_place",
                    "se_sent_mal_a_laise", "apprecie_des_autres", "se_sent_seul")),
           ~ en_facteur(.x, lib_accord_desc)), # ST034 : appartenance
    across(any_of(c("profs_respectueux", "profs_attentifs", "profs_contents_revoir",
                    "intimide_par_profs", "profs_interesses", "profs_amicaux",
                    "profs_bien_etre", "profs_mechants")),
           ~ en_facteur(.x, lib_accord_asc)), # ST267 : relation profs
    across(any_of(c("eleves_n_ecoutent_pas", "bruit_desordre", "prof_attend_calme",
                    "eleves_ne_travaillent_pas", "debut_travail_tardif",
                    "distraits_numerique", "distraits_par_autres")),
           ~ en_facteur(.x, lib_cours)), # ST273 : discipline
    across(starts_with("redouble_"), ~ en_facteur(.x, lib_redoublement)), # ST127 : redoublement
    across(any_of(c("absent_journee", "absent_cours", "retard")),
           ~ en_facteur(.x, lib_absence)) # ST062 : absentéisme
  )