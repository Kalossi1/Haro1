# CAP HARO

# Likert


#Packages

pacman::p_load(rio,
               questionr,
               labelled,
               gtsummary,
               ggplot2,
               ggstats,
               broom.helpers,
               tidyverse)

# cleaning ----------------------------------------------------------------

df <- import("cap.xlsx") 

# analysis ----------------------------------------------------------------



# Likers plot -------------------------------------------------------------

# Définition des modalités de l’échelle
niveaux <- c( "Tout à fait en desaccord",             
              "En désaccord",
             "D'accord",
             "Tout a fait d’accord")

# Transformation en facteurs ordonnés + ajout de labels
df <- df |> 
  mutate(across(q1:q5, ~ factor(.x, levels = niveaux))) |> 
  set_variable_labels(
    q1 = "L’intégration de la stimulation psychosociale dans la prise en charge de la malnutrition sévère renforce la relation entre la mère et l’enfant.",
    q2 = "Les séances de stimulations psychosociales ont permis l’amélioration de l'état de santé de l’enfant.",
    q3 = "Les stimulations psychosociales permettent aux enfants de guérir rapidement.",
    q4 = "L’approche de la stimulation permet le renforcement de la cohésion familiale.",
    q5 = "Les jeux sont bénéfiques pour les enfants malnutris"
  )

#Tableau de fréquence avec gtsummary::tbl_likert()

df |> 
  tbl_likert(include = q1:q5)

df %>% 
  gglikert(include = c("q1", "q2", "q3", "q4", "q5"))

# caracteristiques socio demo


df %>% tbl_summary(include = c(Age, lien, eduction, profession, ethnie, region, religion),
                   statistic = list(all_categorical()  ~ "{n} ({p}%)", 
                                    all_continuous() ~ "{mean} ±{sd} ans"),
                   digits = list(all_categorical() ~ c(0, 2)),
                   sort = list(all_categorical() ~ "frequency"))

# analyse bivariee

