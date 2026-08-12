```r
###############################################################
# =============================================================
# 03_Figure3_TypeInfection_Longitudinal.R
#
# FIGURE 3
#
# Distribution longitudinale du statut qPCR et des types
# d'infection chez tous les individus testés.
#
# =============================================================
#
# STRUCTURE :
#
# TOUS LES INDIVIDUS TESTES
#       |
#       +---- Negative
#       |
#       +---- Positive
#              |
#              +---- Pf
#              +---- Pv
#              +---- Pm
#              +---- Po
#              +---- Mixed
#
# =============================================================
#
# VARIABLE PRINCIPALE :
#
#   q_pcr_result
#   type_infection
#
# IDENTIFIANT :
#
#   code_ind
#
# VISITE :
#
#   C1, C2, C3, C4, C5
#
# =============================================================
#
# SORTIES :
#
#   PDF
#   SVG
#   TIFF 600 dpi
#   CSV
#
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
  
  "q_pcr_result",
  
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
        
      ),
    
    q_pcr_result =
      
      suppressWarnings(
        
        as.numeric(q_pcr_result)
        
      )
    
  )


###############################################################
# 7. NORMALISATION DES VALEURS MANQUANTES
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
        
      ),
    
    type_infection =
      
      na_if(
        
        type_infection,
        
        "NULL"
        
      )
    
  )


###############################################################
# 8. EXTRACTION AUTOMATIQUE DE LA VISITE
#
# Exemple :
#
# C1_MSS1-001 -> C1
# C2_MSS1-001 -> C2
# C3_MSS1-001 -> C3
# C4_MSS1-001 -> C4
# C5_MSS1-001 -> C5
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
# 9. VISITES ATTENDUES
###############################################################

visit_order <- c(
  
  "C1",
  
  "C2",
  
  "C3",
  
  "C4",
  
  "C5"
  
)


###############################################################
# 10. DETECTION DES VISITES DISPONIBLES
###############################################################

available_visits <- intersect(
  
  visit_order,
  
  unique(
    
    data$visit
    
  )
  
)


if(length(available_visits) == 0){
  
  stop(
    
    "\nAucune visite C1-C5 n'a été trouvée dans code_sample."
    
  )
  
}


###############################################################
# 11. LABELS DES VISITES
###############################################################

visit_labels <- c(
  
  C1 = "Inclusion",
  
  C2 = "Visit 2",
  
  C3 = "Visit 3",
  
  C4 = "Visit 4",
  
  C5 = "Visit 5"
  
)


###############################################################
# 12. VERIFICATION DES VALEURS qPCR
###############################################################

cat("\n")
cat("============================================================\n")
cat("VALEURS qPCR DETECTEES\n")
cat("============================================================\n")

print(
  
  data %>%
    
    count(
      
      q_pcr_result,
      
      sort = TRUE
      
    )
  
)


###############################################################
# 13. CREATION DU STATUT qPCR
#
# 1 = Positive
# 0 = Negative
# NA = Non testé / résultat manquant
#
###############################################################

data <- data %>%
  
  mutate(
    
    qpcr_status = case_when(
      
      q_pcr_result == 1 ~
        
        "Positive",
      
      q_pcr_result == 0 ~
        
        "Negative",
      
      TRUE ~
        
        "Missing"
      
    )
    
  )


###############################################################
# 14. NORMALISATION DE type_infection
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
          
        ) ~
        
        "Pf",
      
      
      str_to_lower(type_infection) %in%
        
        c(
          
          "pv",
          
          "p. vivax",
          
          "p vivax",
          
          "plasmodium vivax"
          
        ) ~
        
        "Pv",
      
      
      str_to_lower(type_infection) %in%
        
        c(
          
          "pm",
          
          "p. malariae",
          
          "p malariae",
          
          "plasmodium malariae"
          
        ) ~
        
        "Pm",
      
      
      str_to_lower(type_infection) %in%
        
        c(
          
          "po",
          
          "p. ovale",
          
          "p ovale",
          
          "plasmodium ovale"
          
        ) ~
        
        "Po",
      
      
      str_to_lower(type_infection) %in%
        
        c(
          
          "mixed",
          
          "mixte",
          
          "mixed infection",
          
          "infection mixte"
          
        ) ~
        
        "Mixed",
      
      
      is.na(type_infection) ~
        
        NA_character_,
      
      
      TRUE ~
        
        type_infection
      
    )
    
  )


###############################################################
# 15. FONCTION DE RESOLUTION D'UNE VISITE
#
# Cette fonction est utilisée lorsqu'un individu possède
# plusieurs lignes pour la même visite.
#
###############################################################

resolve_status <- function(
    
  qpcr,
  
  infection
  
){
  
  
  #############################################################
  # Nettoyage
  #############################################################
  
  qpcr <- qpcr[!is.na(qpcr)]
  
  infection <- infection[
    
    !is.na(infection) &
      
      infection != ""
    
  ]
  
  
  #############################################################
  # CAS 1 : qPCR POSITIVE
  #############################################################
  
  if(
    
    any(
      
      qpcr == "Positive"
      
    )
    
  ){
    
    ###########################################################
    # Plusieurs espèces détectées
    ###########################################################
    
    species <- unique(
      
      infection[
        
        infection %in%
          
          c(
            
            "Pf",
            
            "Pv",
            
            "Pm",
            
            "Po"
            
          )
        
      ]
      
    )
    
    
    if(length(species) >= 2){
      
      return("Mixed")
      
    }
    
    
    ###########################################################
    # Une seule espèce
    ###########################################################
    
    if(length(species) == 1){
      
      return(species[1])
      
    }
    
    
    ###########################################################
    # qPCR positive mais type inconnu
    ###########################################################
    
    return("Positive_unknown")
    
  }
  
  
  #############################################################
  # CAS 2 : qPCR NEGATIVE
  #############################################################
  
  if(
    
    any(
      
      qpcr == "Negative"
      
    )
    
  ){
    
    return("Negative")
    
  }
  
  
  #############################################################
  # CAS 3 : RESULTAT MANQUANT
  #############################################################
  
  return("Missing")
  
}


###############################################################
# 16. UNE LIGNE = UN INDIVIDU × UNE VISITE
###############################################################

long_data <- data %>%
  
  select(
    
    code_ind,
    
    visit,
    
    qpcr_status,
    
    infection_clean
    
  ) %>%
  
  group_by(
    
    code_ind,
    
    visit
    
  ) %>%
  
  summarise(
    
    final_status =
      
      resolve_status(
        
        qpcr_status,
        
        infection_clean
        
      ),
    
    .groups =
      
      "drop"
    
  )


###############################################################
# 17. VERIFICATION DES RESULTATS INDIVIDUELS
###############################################################

cat("\n")
cat("============================================================\n")
cat("DISTRIBUTION INDIVIDU × VISITE\n")
cat("============================================================\n")

print(
  
  long_data %>%
    
    count(
      
      visit,
      
      final_status
      
    )
  
)


###############################################################
# 18. CREATION DE LA GRILLE COMPLETE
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
    
    final_status =
      
      replace_na(
        
        final_status,
        
        "Missing"
        
      )
    
  )


###############################################################
# 19. DENOMINATEUR : TOUS LES INDIVIDUS TESTES
#
# Ici :
#
#   Positive + Negative
#
# uniquement.
#
# Les Missing ne sont PAS inclus dans le dénominateur.
#
###############################################################

tested_data <- complete_data %>%
  
  filter(
    
    final_status != "Missing"
    
  )


###############################################################
# 20. STATISTIQUES PAR VISITE ET STATUT
###############################################################

summary_data <- tested_data %>%
  
  group_by(
    
    visit,
    
    final_status
    
  ) %>%
  
  summarise(
    
    n =
      
      n_distinct(
        
        code_ind
        
      ),
    
    .groups =
      
      "drop"
    
  )


###############################################################
# 21. DENOMINATEUR TOTAL PAR VISITE
###############################################################

denominator_data <- tested_data %>%
  
  group_by(
    
    visit
    
  ) %>%
  
  summarise(
    
    n_total =
      
      n_distinct(
        
        code_ind
        
      ),
    
    .groups =
      
      "drop"
    
  )


###############################################################
# 22. AJOUT DU DENOMINATEUR
###############################################################

summary_data <- summary_data %>%
  
  left_join(
    
    denominator_data,
    
    by = "visit"
    
  )


###############################################################
# 23. CONTROLE DES EFFECTIFS
###############################################################

check_counts <- summary_data %>%
  
  group_by(
    
    visit
    
  ) %>%
  
  summarise(
    
    sum_n =
      
      sum(
        
        n
        
      ),
    
    n_total =
      
      first(
        
        n_total
        
      ),
    
    difference =
      
      n_total - sum_n,
    
    .groups =
      
      "drop"
    
  )


cat("\n")
cat("============================================================\n")
cat("CONTROLE DES EFFECTIFS\n")
cat("============================================================\n")

print(
  
  check_counts
  
)


###############################################################
# 24. CONTROLE STRICT
###############################################################

if(
  
  any(
    
    check_counts$difference != 0
    
  )
  
){
  
  stop(
    
    paste0(
      
      "\nERREUR : les effectifs des catégories ne correspondent ",
      
      "pas au nombre total d'individus testés."
      
    )
    
  )
  
}


###############################################################
# 25. CALCUL DES POURCENTAGES
###############################################################

summary_data <- summary_data %>%
  
  mutate(
    
    percentage =
      
      100 *
      
      n /
      
      n_total
    
  )


###############################################################
# 26. IC95 % POUR CHAQUE CATEGORIE
#
# Les IC sont calculés uniquement pour les catégories
# présentes dans les individus testés.
#
###############################################################

calculate_ci_safe <- function(
    
  positive,
  
  total
  
){
  
  positive <-
    
    as.integer(
      
      positive
      
    )
  
  
  total <-
    
    as.integer(
      
      total
      
    )
  
  
  #############################################################
  # Contrôles
  #############################################################
  
  if(
    
    is.na(positive) ||
    
    is.na(total) ||
    
    total <= 0 ||
    
    positive < 0 ||
    
    positive > total
    
  ){
    
    return(
      
      c(
        
        lower = NA_real_,
        
        upper = NA_real_
        
      )
      
    )
    
  }
  
  
  #############################################################
  # IC EXACT BINOMIAL
  #############################################################
  
  result <- binom.test(
    
    x =
      
      positive,
    
    n =
      
      total,
    
    conf.level =
      
      0.95
    
  )
  
  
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
# 27. CALCUL DES IC LIGNE PAR LIGNE
###############################################################

ci_results <- purrr::map2_dfr(
  
  summary_data$n,
  
  summary_data$n_total,
  
  function(
    
    positive,
    
    total
    
  ){
    
    ci <-
      
      calculate_ci_safe(
        
        positive,
        
        total
        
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
# 28. AJOUT DES IC
###############################################################

summary_data <- bind_cols(
  
  summary_data,
  
  ci_results
  
)


###############################################################
# 29. CONVERSION DES IC EN POURCENTAGE
###############################################################

summary_data <- summary_data %>%
  
  mutate(
    
    ci_lower_percent =
      
      ci_lower *
      
      100,
    
    ci_upper_percent =
      
      ci_upper *
      
      100
    
  )


###############################################################
# 30. ORDRE DES CATEGORIES
###############################################################

status_order <- c(
  
  "Negative",
  
  "Pf",
  
  "Pv",
  
  "Pm",
  
  "Po",
  
  "Mixed",
  
  "Positive_unknown"
  
)


###############################################################
# 31. DETECTION DES CATEGORIES PRESENTES
###############################################################

present_status <- unique(
  
  summary_data$final_status
  
)


present_status <-
  
  present_status[
    
    !is.na(
      
      present_status
      
    )
    
  ]


ordered_status <- c(
  
  intersect(
    
    status_order,
    
    present_status
    
  ),
  
  setdiff(
    
    present_status,
    
    status_order
    
  )
  
)


###############################################################
# 32. FACTEURS
###############################################################

summary_data <- summary_data %>%
  
  mutate(
    
    final_status =
      
      factor(
        
        final_status,
        
        levels =
          
          ordered_status
        
      ),
    
    visit =
      
      factor(
        
        visit,
        
        levels =
          
          available_visits,
        
        labels =
          
          visit_labels[
            
            available_visits
            
          ],
        
        ordered =
          
          TRUE
        
      )
    
  )


###############################################################
# 33. PALETTE SCIENTIFIQUE
###############################################################

status_colors <- c(
  
  "Negative" =
    
    "#BDBDBD",
  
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
  
  "Positive_unknown" =
    
    "#7F7F7F"
  
)


###############################################################
# 34. PALETTE AUTOMATIQUE POUR EVENTUELLES MODALITES
# SUPPLEMENTAIRES
###############################################################

unknown_status <- setdiff(
  
  present_status,
  
  names(
    
    status_colors
    
  )
  
)


if(length(unknown_status) > 0){
  
  extra_colors <-
    
    setNames(
      
      grDevices::hcl.colors(
        
        length(
          
          unknown_status
          
        ),
        
        palette =
          
          "Dark 3"
        
      ),
      
      unknown_status
      
    )
  
  
  status_colors <- c(
    
    status_colors,
    
    extra_colors
    
  )
  
}


###############################################################
# 35. TABLEAU FINAL
###############################################################

final_table <- summary_data %>%
  
  mutate(
    
    final_status =
      
      as.character(
        
        final_status
        
      ),
    
    visit =
      
      as.character(
        
        visit
        
      )
    
  ) %>%
  
  select(
    
    visit,
    
    final_status,
    
    n,
    
    n_total,
    
    percentage,
    
    ci_lower_percent,
    
    ci_upper_percent
    
  )


###############################################################
# 36. AFFICHAGE
###############################################################

cat("\n")
cat("============================================================\n")
cat("TABLEAU FINAL - FIGURE 3b\n")
cat("============================================================\n")

print(
  
  final_table
  
)


###############################################################
# 37. SAUVEGARDE DU TABLEAU
###############################################################

write_csv(
  
  final_table,
  
  "Results/Tables/Figure_3b_TypeInfection_Longitudinal_summary.csv"
  
)


###############################################################
# 38. CREATION DU GRAPHIQUE
#
# BARRES EMPILÉES
#
# Chaque barre = 100 % des individus testés
#
###############################################################

p <- ggplot(
  
  summary_data,
  
  aes(
    
    x = visit,
    
    y = percentage,
    
    fill = final_status
    
  )
  
) +
  
  
  #############################################################
# BARRES 100 %
#############################################################

geom_col(
  
  position =
    
    "stack",
  
  width =
    
    0.68,
  
  color =
    
    "white",
  
  linewidth =
    
    0.25
  
) +
  
  
  #############################################################
# ETIQUETTES
#
# Affichées uniquement pour les catégories >= 5 %
#############################################################

geom_text(
  
  aes(
    
    label =
      
      ifelse(
        
        percentage >= 5,
        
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
    
    position_stack(
      
      vjust =
        
        0.5
      
    ),
  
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
    
    status_colors,
  
  breaks =
    
    ordered_status,
  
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
      
      by =
        
        10
      
    ),
  
  labels =
    
    function(x){
      
      paste0(
        
        x,
        
        "%"
        
      )
      
    },
  
  expand =
    
    expansion(
      
      mult =
        
        c(
          
          0,
          
          0.02
          
        )
      
    )
  
) +
  
  
  #############################################################
# TITRES
#############################################################

labs(
  
  title =
    
    "Longitudinal distribution of malaria infection status",
  
  subtitle =
    
    "All individuals with an interpretable qPCR result at each visit",
  
  x =
    
    NULL,
  
  y =
    
    "Individuals tested (%)",
  
  fill =
    
    "Infection status",
  
  caption =
    
    paste0(
      
      "Negative: qPCR-negative individuals; Pf, Pv, Pm and Po: single-species infections; ",
      
      "Mixed: ≥2 Plasmodium species detected. "
      
    )
  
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
        
        0.65,
        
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
# 39. EXPORT PDF
###############################################################

pdf_file <-
  
  "Results/Figures/PDF/Figure_3b_TypeInfection_Longitudinal.pdf"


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
# 40. EXPORT SVG
###############################################################

svg_file <-
  
  "Results/Figures/SVG/Figure_3b_TypeInfection_Longitudinal.svg"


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
# 41. EXPORT TIFF 600 DPI
###############################################################

tiff_file <-
  
  "Results/Figures/TIFF/Figure_3b_TypeInfection_Longitudinal.tiff"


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
# 42. AFFICHAGE
###############################################################

print(p)


###############################################################
# 43. RESUME FINAL
###############################################################

cat("\n")
cat("============================================================\n")
cat("FIGURE 3 TERMINEE AVEC SUCCES\n")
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
  
  "Catégories détectées : ",
  
  paste(
    
    present_status,
    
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
  
  "CSV  : Results/Tables/Figure_3b_TypeInfection_Longitudinal_summary.csv\n"
  
)


cat("\n")
cat("============================================================\n")
```
