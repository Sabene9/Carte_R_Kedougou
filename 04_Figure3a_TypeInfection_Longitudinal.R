```r
###############################################################
# =============================================================
# 03_Figure3_TypeInfection_Longitudinal.R
#
# FIGURE 3
# Distribution longitudinale des types d'infection
#
# OBJECTIF :
#   Montrer l'évolution des différents types d'infection
#   (Pf, Pv, Pm, Po, Mixed...) chez les mêmes individus
#   au cours des visites C1 à C5.
#
# IDENTIFIANT :
#   code_ind
#
# VISITE :
#   extraite automatiquement de code_sample
#
# VARIABLE PRINCIPALE :
#   type_infection
#
# SORTIES :
#   PDF
#   SVG
#   TIFF 600 dpi
#   CSV
# elle calculera la distribution des types d'infection à chaque visite,
# en excluant les individus sans type d'infection renseigné.
###############################################################


###############################################################
# 1. PACKAGES
###############################################################

required_packages <- c(
  "tidyverse",
  "readr",
  "janitor",
  "ggplot2",
  "scales",
  "svglite"
)


installed_packages <- rownames(
  installed.packages()
)


missing_packages <- setdiff(
  required_packages,
  installed_packages
)


if(length(missing_packages) > 0){
  
  install.packages(
    missing_packages,
    dependencies = TRUE
  )
  
}


invisible(
  lapply(
    required_packages,
    library,
    character.only = TRUE
  )
)


###############################################################
# 2. DOSSIERS DE SORTIE
###############################################################

output_dirs <- c(
  "Results/Figures/PDF",
  "Results/Figures/SVG",
  "Results/Figures/TIFF",
  "Results/Tables"
)


for(d in output_dirs){
  
  if(!dir.exists(d)){
    
    dir.create(
      d,
      recursive = TRUE,
      showWarnings = FALSE
    )
    
  }
  
}


###############################################################
# 3. IMPORTATION DES DONNEES
###############################################################

data_file <- "Results/CleanData/Book1_clean.csv"


if(!file.exists(data_file)){
  
  stop(
    paste0(
      "\nFichier introuvable : ",
      data_file,
      "\n\n",
      "Vérifiez le chemin du fichier."
    )
  )
  
}


data <- read_csv(
  data_file,
  show_col_types = FALSE
)


###############################################################
# 4. NORMALISATION DES NOMS DE COLONNES
###############################################################

names(data) <- janitor::make_clean_names(
  names(data)
)


###############################################################
# 5. VERIFICATION DES COLONNES
###############################################################

required_columns <- c(
  "code_ind",
  "code_sample",
  "type_infection"
)


missing_columns <- setdiff(
  required_columns,
  names(data)
)


if(length(missing_columns) > 0){
  
  stop(
    paste0(
      "\nLes colonnes suivantes sont absentes : ",
      paste(
        missing_columns,
        collapse = ", "
      ),
      "\n\nColonnes nécessaires : ",
      paste(
        required_columns,
        collapse = ", "
      )
    )
  )
  
}


###############################################################
# 6. NETTOYAGE DES VARIABLES
###############################################################

data <- data %>%
  
  mutate(
    
    code_ind =
      str_trim(
        as.character(code_ind)
      ),
    
    code_sample =
      str_trim(
        as.character(code_sample)
      ),
    
    type_infection =
      str_trim(
        as.character(type_infection)
      )
    
  )


###############################################################
# 7. TRANSFORMATION DES VALEURS VIDES EN NA
###############################################################

data <- data %>%
  
  mutate(
    
    type_infection =
      na_if(
        type_infection,
        ""
      ),
    
    type_infection =
      na_if(
        type_infection,
        "NA"
      ),
    
    type_infection =
      na_if(
        type_infection,
        "N/A"
      )
    
  )


###############################################################
# 8. EXTRACTION DE LA VISITE
#
# Exemple :
#
# C1_MSS1-001 -> C1
# C2_MSS1-001 -> C2
# C3_MSS1-001 -> C3
#
###############################################################

data <- data %>%
  
  mutate(
    
    visit =
      stringr::str_extract(
        code_sample,
        "^C[0-9]+"
      )
    
  )


###############################################################
# 9. VERIFICATION DES VISITES
###############################################################

visit_order <- c(
  "C1",
  "C2",
  "C3",
  "C4",
  "C5"
)


available_visits <- intersect(
  visit_order,
  unique(
    data$visit
  )
)


if(length(available_visits) < 1){
  
  stop(
    "\nAucune visite C1-C5 n'a été trouvée dans code_sample."
  )
  
}


###############################################################
# 10. LABELS DES VISITES
###############################################################

visit_labels <- c(
  
  C1 = "Inclusion",
  
  C2 = "Visit 2",
  
  C3 = "Visit 3",
  
  C4 = "Visit 4",
  
  C5 = "Visit 5"
  
)


###############################################################
# 11. NORMALISATION DES TYPES D'INFECTION
#
# Cette partie permet d'éviter les problèmes liés aux
# différences d'écriture :
#
# Pf
# PF
# pf
# P. falciparum
#
###############################################################

data <- data %>%
  
  mutate(
    
    infection_clean = case_when(
      
      str_to_lower(type_infection) %in%
        c(
          "pf",
          "p. falciparum",
          "p falciparum",
          "plasmodium falciparum"
        ) ~ "Pf",
      
      
      str_to_lower(type_infection) %in%
        c(
          "pv",
          "p. vivax",
          "p vivax",
          "plasmodium vivax"
        ) ~ "Pv",
      
      
      str_to_lower(type_infection) %in%
        c(
          "pm",
          "p. malariae",
          "p malariae",
          "plasmodium malariae"
        ) ~ "Pm",
      
      
      str_to_lower(type_infection) %in%
        c(
          "po",
          "p. ovale",
          "p ovale",
          "plasmodium ovale"
        ) ~ "Po",
      
      
      str_to_lower(type_infection) %in%
        c(
          "mixed",
          "mixte",
          "mixed infection",
          "infection mixte"
        ) ~ "Mixed",
      
      
      TRUE ~ type_infection
      
    )
    
  )


###############################################################
# 12. VERIFICATION DES TYPES D'INFECTION
###############################################################

cat("\n")
cat("============================================================\n")
cat("TYPES D'INFECTION DETECTES\n")
cat("============================================================\n")

print(
  data %>%
    count(
      infection_clean,
      sort = TRUE
    )
)


###############################################################
# 13. FONCTION DE RESOLUTION DES DOUBLONS
#
# Si un individu possède plusieurs lignes pour une même visite,
# cette fonction détermine le type d'infection retenu.
#
###############################################################

resolve_infection <- function(x){
  
  x <- x[
    !is.na(x) &
      x != ""
  ]
  
  
  #############################################################
  # Aucun résultat
  #############################################################
  
  if(length(x) == 0){
    
    return("Missing")
    
  }
  
  
  #############################################################
  # Un seul résultat
  #############################################################
  
  if(length(unique(x)) == 1){
    
    return(
      unique(x)[1]
    )
    
  }
  
  
  #############################################################
  # Plusieurs espèces détectées
  #
  # Exemple :
  # Pf + Pm -> Mixed
  #############################################################
  
  species <- intersect(
    
    unique(x),
    
    c(
      "Pf",
      "Pv",
      "Pm",
      "Po"
    )
    
  )
  
  
  if(length(species) >= 2){
    
    return("Mixed")
    
  }
  
  
  #############################################################
  # Si une seule espèce biologique est présente
  #############################################################
  
  if(length(species) == 1){
    
    return(
      species[1]
    )
    
  }
  
  
  #############################################################
  # Dernière sécurité
  #############################################################
  
  return(
    unique(x)[1]
  )
  
}


###############################################################
# 14. UNE LIGNE = UN INDIVIDU × UNE VISITE
###############################################################

long_data <- data %>%
  
  select(
    
    code_ind,
    
    visit,
    
    infection_clean
    
  ) %>%
  
  group_by(
    
    code_ind,
    
    visit
    
  ) %>%
  
  summarise(
    
    infection =
      resolve_infection(
        infection_clean
      ),
    
    .groups = "drop"
    
  )


###############################################################
# 15. CREATION DE LA GRILLE COMPLETE
###############################################################

complete_data <- tidyr::expand_grid(
  
  code_ind =
    unique(
      data$code_ind
    ),
  
  visit =
    available_visits
  
) %>%
  
  left_join(
    
    long_data,
    
    by = c(
      "code_ind",
      "visit"
    )
    
  ) %>%
  
  mutate(
    
    infection =
      replace_na(
        infection,
        "Missing"
      )
    
  )


###############################################################
# 16. VERIFICATION
###############################################################

cat("\n")
cat("============================================================\n")
cat("CONTROLE INDIVIDU × VISITE\n")
cat("============================================================\n")

print(
  complete_data %>%
    count(
      visit,
      infection
    )
)


###############################################################
# 17. STATISTIQUES PAR VISITE ET TYPE D'INFECTION
###############################################################

summary_data <- complete_data %>%
  
  group_by(
    
    visit,
    
    infection
    
  ) %>%
  
  summarise(
    
    n =
      n(),
    
    .groups = "drop"
    
  )


###############################################################
# 18. DENOMINATEUR PAR VISITE
#
# IMPORTANT :
# Le dénominateur correspond au nombre d'individus ayant
# un type d'infection identifiable à cette visite.
#
###############################################################

total_positive <- complete_data %>%
  
  filter(
    
    !is.na(infection),
    
    infection != "Missing"
    
  ) %>%
  
  group_by(
    
    visit
    
  ) %>%
  
  summarise(
    
    n_total =
      n_distinct(code_ind),
    
    .groups =
      "drop"
    
  )


###############################################################
# 19. NOMBRE D'INDIVIDUS PAR TYPE D'INFECTION
###############################################################

summary_data <- complete_data %>%
  
  filter(
    
    !is.na(infection),
    
    infection != "Missing"
    
  ) %>%
  
  group_by(
    
    visit,
    
    infection
    
  ) %>%
  
  summarise(
    
    n =
      n_distinct(code_ind),
    
    .groups =
      "drop"
    
  )


###############################################################
# 20. AJOUT DU DENOMINATEUR
###############################################################

summary_data <- summary_data %>%
  
  left_join(
    
    total_positive,
    
    by =
      "visit"
    
  )


###############################################################
# 21. CONTROLE DE COHERENCE
#
# Cette étape est essentielle.
#
# Pour chaque visite :
#
#   n <= n_total
#
# doit toujours être vrai.
#
###############################################################

invalid_rows <- summary_data %>%
  
  filter(
    
    n > n_total |
      
      n < 0 |
      
      n_total < 0 |
      
      is.na(n) |
      
      is.na(n_total)
    
  )


if(nrow(invalid_rows) > 0){
  
  cat("\n")
  cat("============================================================\n")
  cat("ERREUR DE COHERENCE DES EFFECTIFS\n")
  cat("============================================================\n")
  
  print(
    invalid_rows
  )
  
  stop(
    "\nLe nombre de cas d'un type d'infection est supérieur ",
    "au nombre total d'individus de la visite."
  )
  
}


###############################################################
# 22. CALCUL DE LA PROPORTION
###############################################################

summary_data <- summary_data %>%
  
  mutate(
    
    proportion =
      if_else(
        
        n_total > 0,
        
        n / n_total,
        
        NA_real_
        
      )
    
  )


###############################################################
# 23. FONCTION ROBUSTE POUR IC95 %
###############################################################

calculate_ci_safe <- function(
    
  positive,
  
  total
  
){
  
  #############################################################
  # Valeurs manquantes
  #############################################################
  
  if(
    
    is.na(positive) ||
    
    is.na(total)
    
  ){
    
    return(
      
      c(
        
        lower = NA_real_,
        
        upper = NA_real_
        
      )
      
    )
    
  }
  
  
  #############################################################
  # Conversion en nombres entiers
  #############################################################
  
  positive <-
    as.integer(
      round(positive)
    )
  
  
  total <-
    as.integer(
      round(total)
    )
  
  
  #############################################################
  # Cas impossible : n < 0
  #############################################################
  
  if(
    
    positive < 0 ||
    
    total < 0
    
  ){
    
    return(
      
      c(
        
        lower = NA_real_,
        
        upper = NA_real_
        
      )
      
    )
    
  }
  
  
  #############################################################
  # Cas impossible : positive > total
  #############################################################
  
  if(
    
    positive > total
    
  ){
    
    warning(
      
      paste0(
        
        "Valeur impossible détectée : positive = ",
        
        positive,
        
        " > total = ",
        
        total,
        
        ". IC mis à NA."
        
      )
      
    )
    
    
    return(
      
      c(
        
        lower = NA_real_,
        
        upper = NA_real_
        
      )
      
    )
    
  }
  
  
  #############################################################
  # Aucun individu
  #############################################################
  
  if(
    
    total == 0
    
  ){
    
    return(
      
      c(
        
        lower = NA_real_,
        
        upper = NA_real_
        
      )
      
    )
    
  }
  
  
  #############################################################
  # BINOM.TEST
  #############################################################
  
  result <- binom.test(
    
    x =
      positive,
    
    n =
      total,
    
    conf.level =
      0.95
    
  )
  
  
  #############################################################
  # RESULTAT
  #############################################################
  
  return(
    
    c(
      
      lower =
        result$conf.int[1],
      
      upper =
        result$conf.int[2]
      
    )
    
  )
  
}


###############################################################
# 24. CALCUL DES IC LIGNE PAR LIGNE
###############################################################

ci_results <- purrr::map2_dfr(
  
  summary_data$n,
  
  summary_data$n_total,
  
  ~{
    
    ci <-
      
      calculate_ci_safe(
        
        positive =
          .x,
        
        total =
          .y
        
      )
    
    
    tibble(
      
      ci_lower =
        ci["lower"],
      
      ci_upper =
        ci["upper"]
      
    )
    
  }
  
)


###############################################################
# 25. AJOUT DES IC AU TABLEAU
###############################################################

summary_data <- bind_cols(
  
  summary_data,
  
  ci_results
  
)


###############################################################
# 26. CONVERSION EN POURCENTAGE
###############################################################

summary_data <- summary_data %>%
  
  mutate(
    
    percentage =
      proportion * 100,
    
    ci_lower_percent =
      ci_lower * 100,
    
    ci_upper_percent =
      ci_upper * 100
    
  )


###############################################################
# 27. CONTROLE FINAL DES IC
###############################################################

invalid_ci <- summary_data %>%
  
  filter(
    
    !is.na(ci_lower_percent) &
      
      !is.na(ci_upper_percent) &
      
      (
        
        ci_lower_percent >
          ci_upper_percent
        
        |
          
          ci_lower_percent < 0
        
        |
          
          ci_upper_percent > 100
        
      )
    
  )


if(nrow(invalid_ci) > 0){
  
  cat("\n")
  cat("============================================================\n")
  cat("ATTENTION : IC95 % ANORMAUX\n")
  cat("============================================================\n")
  
  print(
    invalid_ci
  )
  
  stop(
    "\nDes intervalles de confiance invalides ont été détectés."
  )
  
}


###############################################################
# 28. VERIFICATION DU TABLEAU FINAL
###############################################################

cat("\n")
cat("============================================================\n")
cat("TABLEAU FINAL POUR LA FIGURE 3\n")
cat("============================================================\n")

print(
  
  summary_data %>%
    
    select(
      
      visit,
      
      infection,
      
      n,
      
      n_total,
      
      percentage,
      
      ci_lower_percent,
      
      ci_upper_percent
      
    )
  
)


###############################################################
# 29. VERIFICATION MATHEMATIQUE
#
# Pour chaque visite, la somme des proportions doit être
# approximativement égale à 100 %.
#
###############################################################

check_percent <- summary_data %>%
  
  group_by(
    
    visit
    
  ) %>%
  
  summarise(
    
    total_percentage =
      sum(
        percentage,
        na.rm = TRUE
      ),
    
    .groups =
      "drop"
    
  )


cat("\n")
cat("============================================================\n")
cat("CONTROLE DES POURCENTAGES\n")
cat("============================================================\n")

print(
  check_percent
)


###############################################################
# 30. VERIFICATION DES EFFECTIFS
###############################################################

check_n <- summary_data %>%
  
  group_by(
    
    visit
    
  ) %>%
  
  summarise(
    
    somme_n =
      sum(
        n,
        na.rm = TRUE
      ),
    
    n_total =
      first(
        n_total
      ),
    
    .groups =
      "drop"
    
  )


cat("\n")
cat("============================================================\n")
cat("CONTROLE DES EFFECTIFS\n")
cat("============================================================\n")

print(
  check_n
)


###############################################################
# 31. SAUVEGARDE
###############################################################

write_csv(
  
  summary_data %>%
    
    mutate(
      
      infection =
        as.character(
          infection
        )
      
    ),
  
  "Results/Tables/Figure_3a_TypeInfection_summary.csv"
  
)



###############################################################
# 32. ORDRE DES VISITES
###############################################################

summary_data <- summary_data %>%
  
  mutate(
    
    visit =
      factor(
        
        visit,
        
        levels =
          available_visits,
        
        labels =
          visit_labels[
            available_visits
          ],
        
        ordered = TRUE
        
      )
    
  )


###############################################################
# 33. ORDRE DES INFECTIONS
###############################################################

infection_order <- c(
  
  "Pf",
  
  "Pv",
  
  "Pm",
  
  "Po",
  
  "Mixed",
  
  "Missing"
  
)


###############################################################
# 34. DETECTION AUTOMATIQUE DES MODALITES
###############################################################

present_infections <- unique(
  
  as.character(
    summary_data$infection
  )
  
)


present_infections <-
  present_infections[
    !is.na(present_infections)
  ]


###############################################################
# 35. CONSTRUCTION DE L'ORDRE FINAL
###############################################################

ordered_infections <- c(
  
  intersect(
    infection_order,
    present_infections
  ),
  
  setdiff(
    present_infections,
    infection_order
  )
  
)


summary_data <- summary_data %>%
  
  mutate(
    
    infection =
      factor(
        
        infection,
        
        levels =
          ordered_infections
        
      )
    
  )


###############################################################
# 36. PALETTE SCIENTIFIQUE
###############################################################

infection_colors <- c(
  
  "Pf" =
    "#0072B2",
  
  "Pv" =
    "#009E73",
  
  "Pm" =
    "#D55E00",
  
  "Po" =
    "#CC79A7",
  
  "Mixed" =
    "#E69F00",
  
  "Missing" =
    "#D9D9D9"
  
)


###############################################################
# 37. COULEURS AUTOMATIQUES POUR MODALITES SUPPLEMENTAIRES
###############################################################

unknown_infections <- setdiff(
  
  present_infections,
  
  names(
    infection_colors
  )
  
)


if(length(unknown_infections) > 0){
  
  extra_colors <- setNames(
    
    grDevices::hcl.colors(
      
      length(
        unknown_infections
      ),
      
      palette =
        "Dark 3"
      
    ),
    
    unknown_infections
    
  )
  
  
  infection_colors <- c(
    
    infection_colors,
    
    extra_colors
    
  )
  
}


###############################################################
# 38. SAUVEGARDE DES STATISTIQUES
###############################################################

write_csv(
  
  summary_data %>%
    
    mutate(
      infection =
        as.character(infection)
    ),
  
  "Results/Tables/Figure_3a_TypeInfection_summary.csv"
  
)


###############################################################
# 39. AFFICHAGE DES STATISTIQUES
###############################################################

cat("\n")
cat("============================================================\n")
cat("STATISTIQUES TYPE D'INFECTION\n")
cat("============================================================\n")

print(
  summary_data
)


###############################################################
# 40. GRAPHIQUE
#
# Le graphique représente :
#
#   X = visite
#   Y = pourcentage
#   couleur = type d'infection
#
###############################################################

p <- ggplot(
  
  summary_data,
  
  aes(
    
    x = visit,
    
    y = percentage,
    
    fill = infection
    
  )
  
) +
  
  
  #############################################################
# BARRES
#############################################################

geom_col(
  
  position =
    position_dodge(
      width = 0.75
    ),
  
  width =
    0.65,
  
  color =
    "white",
  
  linewidth =
    0.25
  
) +
  
  
  #############################################################
# IC95 %
#############################################################

geom_errorbar(
  
  aes(
    
    ymin =
      ci_lower_percent,
    
    ymax =
      ci_upper_percent
    
  ),
  
  position =
    position_dodge(
      width = 0.75
    ),
  
  width =
    0.15,
  
  linewidth =
    0.55
  
) +
  
  
  #############################################################
# POURCENTAGES
#############################################################

geom_text(
  
  aes(
    
    label =
      ifelse(
        
        percentage >= 3,
        
        paste0(
          round(
            percentage,
            1
          ),
          "%"
        ),
        
        ""
        
      )
    
  ),
  
  position =
    position_dodge(
      width = 0.75
    ),
  
  vjust =
    -0.6,
  
  size =
    3.1,
  
  fontface =
    "bold"
  
) +
  
  
  #############################################################
# PALETTE
#############################################################

scale_fill_manual(
  
  values =
    infection_colors,
  
  drop =
    FALSE
  
) +
  
  
  #############################################################
# AXE Y
#############################################################

scale_y_continuous(
  
  limits =
    c(
      0,
      100
    ),
  
  breaks =
    seq(
      0,
      100,
      by = 10
    ),
  
  labels =
    function(x)
      paste0(
        x,
        "%"
      ),
  
  expand =
    expansion(
      mult =
        c(
          0,
          0.08
        )
    )
  
) +
  
  
  #############################################################
# TITRES
#############################################################

labs(
  
  title =
    "Longitudinal distribution of malaria infection types",
  
  subtitle =
    "Distribution of identified Plasmodium species across follow-up visits",
  
  x =
    NULL,
  
  y =
    "Proportion of individuals (%)",
  
  fill =
    "Infection type",
  
  caption =
    "Bars represent the proportion of individuals with an identified infection type; error bars indicate exact 95% binomial confidence intervals."
  
) +
  
  
  #############################################################
# THEME PUBLICATION
#############################################################

theme_classic(
  
  base_size =
    13
  
) +
  
  theme(
    
    plot.title =
      element_text(
        
        size =
          17,
        
        face =
          "bold",
        
        hjust =
          0
        
      ),
    
    plot.subtitle =
      element_text(
        
        size =
          11,
        
        color =
          "grey30",
        
        hjust =
          0
        
      ),
    
    axis.title.y =
      element_text(
        
        size =
          12,
        
        face =
          "bold"
        
      ),
    
    axis.text.x =
      element_text(
        
        size =
          11,
        
        face =
          "bold"
        
      ),
    
    axis.text.y =
      element_text(
        
        size =
          10
        
      ),
    
    legend.title =
      element_text(
        
        size =
          11,
        
        face =
          "bold"
        
      ),
    
    legend.text =
      element_text(
        
        size =
          10
        
      ),
    
    legend.position =
      "right",
    
    legend.key.height =
      unit(
        0.7,
        "cm"
      ),
    
    plot.caption =
      element_text(
        
        size =
          9,
        
        color =
          "grey40",
        
        hjust =
          0
        
      ),
    
    panel.grid.major.y =
      element_line(
        
        linewidth =
          0.2,
        
        color =
          "grey90"
        
      ),
    
    panel.grid.minor =
      element_blank(),
    
    plot.margin =
      margin(
        
        15,
        
        15,
        
        15,
        
        15
        
      )
    
  )


###############################################################
# 41. EXPORT PDF
###############################################################

pdf_file <-
  
  "Results/Figures/PDF/Figure_3a_TypeInfection_Longitudinal.pdf"


ggsave(
  
  filename =
    pdf_file,
  
  plot =
    p,
  
  width =
    10,
  
  height =
    7,
  
  units =
    "in",
  
  device =
    cairo_pdf
  
)


###############################################################
# 42. EXPORT SVG
###############################################################

svg_file <-
  
  "Results/Figures/SVG/Figure_3a_TypeInfection_Longitudinal.svg"


ggsave(
  
  filename =
    svg_file,
  
  plot =
    p,
  
  width =
    10,
  
  height =
    7,
  
  units =
    "in",
  
  device =
    svglite::svglite
  
)


###############################################################
# 43. EXPORT TIFF 600 DPI
###############################################################

tiff_file <-
  
  "Results/Figures/TIFF/Figure_3a_TypeInfection_Longitudinal.tiff"


ggsave(
  
  filename =
    tiff_file,
  
  plot =
    p,
  
  width =
    10,
  
  height =
    7,
  
  units =
    "in",
  
  dpi =
    600,
  
  compression =
    "lzw"
  
)


###############################################################
# 44. MESSAGE FINAL
###############################################################

cat("\n")
cat("============================================================\n")
cat("FIGURE 3a - TYPE D'INFECTION\n")
cat("============================================================\n")

cat(
  "Visites analysées : ",
  paste(
    available_visits,
    collapse = " -> "
  ),
  "\n",
  sep = ""
)

cat(
  "Types détectés : ",
  paste(
    present_infections,
    collapse = ", "
  ),
  "\n",
  sep = ""
)

cat("\nFichiers créés :\n")

cat(
  "PDF  : ",
  pdf_file,
  "\n",
  sep = ""
)

cat(
  "SVG  : ",
  svg_file,
  "\n",
  sep = ""
)

cat(
  "TIFF : ",
  tiff_file,
  "\n",
  sep = ""
)

cat(
  "CSV  : Results/Tables/Figure_3a_TypeInfection_summary.csv\n"
)

cat("\n")
cat("============================================================\n")
cat("FIGURE 3a TERMINEE AVEC SUCCES\n")
cat("============================================================\n")
```
