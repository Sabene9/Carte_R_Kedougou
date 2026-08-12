###############################################################
# =============================================================
# 05_Figure5_Longitudinal_Infection_Trajectories.R
#
# REPRESENTATION LONGITUDINALE INDIVIDUELLE
#
# Adaptation de la figure scientifique fournie par l'utilisateur
#
# =============================================================
#
# PANNEAU A :
#   qPCR-positive / Infectious
#
# PANNEAU B :
#   qPCR-negative / Uninfectious
#
# POUR CHAQUE INDIVIDU :
#
#   code_ind
#       |
#       +--- C1
#       +--- C2
#       +--- C3
#       +--- C4
#       +--- C5
#
# =============================================================
#
# VARIABLES UTILISEES :
#
# code_ind
# code_sample
# age
# periods
# q_pcr_result
# type_infection
#
# =============================================================
#
# SORTIES :
#
# PDF
# SVG
# TIFF 600 dpi
# CSV des données utilisées
#
###############################################################


###############################################################
# 1. PACKAGES
###############################################################

required_packages <- c(
  
  "tidyverse",
  "readr",
  "janitor",
  "lubridate",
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
# 2. FICHIER D'ENTREE
###############################################################

data_file <- "Book1.csv"


if(!file.exists(data_file)){
  
  stop(
    paste0(
      "\nFichier introuvable : ",
      data_file,
      "\n\n",
      "Placez Book1.csv dans le dossier de travail R ",
      "ou modifiez data_file."
    )
  )
  
}


###############################################################
# 3. DOSSIERS DE SORTIE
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
# 4. IMPORTATION
###############################################################

data <- read_csv(
  
  data_file,
  
  show_col_types = FALSE
  
)


###############################################################
# 5. NORMALISATION DES NOMS DE COLONNES
###############################################################

names(data) <- janitor::make_clean_names(
  names(data)
)


###############################################################
# 6. VERIFICATION DES COLONNES
###############################################################

required_columns <- c(
  
  "code_ind",
  "code_sample",
  "age",
  "periods",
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
      
      "\n====================================================\n",
      "COLONNES MANQUANTES\n",
      "====================================================\n",
      
      paste(
        missing_columns,
        collapse = ", "
      ),
      
      "\n\nColonnes disponibles :\n",
      
      paste(
        names(data),
        collapse = ", "
      )
      
    )
    
  )
  
}


###############################################################
# 7. NETTOYAGE DES VARIABLES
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
    
    periods =
      str_trim(
        as.character(periods)
      ),
    
    type_infection =
      str_trim(
        as.character(type_infection)
      ),
    
    age =
      suppressWarnings(
        as.numeric(age)
      ),
    
    q_pcr_result =
      suppressWarnings(
        as.numeric(q_pcr_result)
      )
    
  )


###############################################################
# 8. NETTOYAGE DES VALEURS MANQUANTES
###############################################################

data <- data %>%
  
  mutate(
    
    code_ind =
      na_if(
        code_ind,
        ""
      ),
    
    code_sample =
      na_if(
        code_sample,
        ""
      ),
    
    periods =
      na_if(
        periods,
        ""
      ),
    
    type_infection =
      na_if(
        type_infection,
        ""
      ),
    
    type_infection =
      na_if(
        type_infection,
        "NA"
      )
    
  )


###############################################################
# 9. EXTRACTION DE LA VISITE
#
# C1_MSS1-001 -> C1
# C2_MSS1-001 -> C2
# etc.
###############################################################

data <- data %>%
  
  mutate(
    
    visit =
      str_extract(
        code_sample,
        "^C[0-9]+"
      )
    
  )


###############################################################
# 10. ORDRE DES VISITES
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


if(length(available_visits) == 0){
  
  stop(
    
    "\nAucune visite C1-C5 n'a été détectée dans code_sample."
    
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
# 12. PARSING AUTOMATIQUE DE LA DATE
#
# Exemple :
#
# 03 - 17_12_2023
#
# devient :
#
# 17-12-2023
#
# Nous utilisons ici la date de fin de la période.
#
###############################################################

parse_collection_date <- function(x){
  
  x <- as.character(x)
  
  x <- str_replace_all(
    x,
    "_",
    "-"
  )
  
  x <- str_replace_all(
    x,
    "–",
    "-"
  )
  
  x <- str_trim(x)
  
  
  extracted_date <- str_extract(
    
    x,
    
    "\\d{1,2}[-/]\\d{1,2}[-/]\\d{4}$"
    
  )
  
  
  result <- suppressWarnings(
    
    lubridate::dmy(
      extracted_date
    )
    
  )
  
  
  return(result)
  
}


data <- data %>%
  
  mutate(
    
    collection_date =
      parse_collection_date(
        periods
      )
    
  )


###############################################################
# 13. VERIFICATION DES DATES
###############################################################

cat("\n")
cat("============================================================\n")
cat("VERIFICATION DES DATES\n")
cat("============================================================\n")


cat(
  "Dates correctement extraites : ",
  sum(!is.na(data$collection_date)),
  " / ",
  nrow(data),
  "\n",
  sep = ""
)


cat(
  "Dates non reconnues : ",
  sum(is.na(data$collection_date)),
  "\n",
  sep = ""
)


cat("\nExemples :\n")


print(
  
  data %>%
    
    select(
      code_sample,
      periods,
      collection_date
    ) %>%
    
    distinct() %>%
    
    head(20)
  
)


###############################################################
# 14. NORMALISATION DE type_infection
###############################################################

data <- data %>%
  
  mutate(
    
    infection_type = case_when(
      
      
      #########################################################
      # Pf
      #########################################################
      
      str_to_lower(type_infection) %in%
        
        c(
          "pf",
          "p. falciparum",
          "p falciparum",
          "plasmodium falciparum"
        )
      
      ~
        
        "Pf",
      
      
      #########################################################
      # Pv
      #########################################################
      
      str_to_lower(type_infection) %in%
        
        c(
          "pv",
          "p. vivax",
          "p vivax",
          "plasmodium vivax"
        )
      
      ~
        
        "Pv",
      
      
      #########################################################
      # Pm
      #########################################################
      
      str_to_lower(type_infection) %in%
        
        c(
          "pm",
          "p. malariae",
          "p malariae",
          "plasmodium malariae"
        )
      
      ~
        
        "Pm",
      
      
      #########################################################
      # Po
      #########################################################
      
      str_to_lower(type_infection) %in%
        
        c(
          "po",
          "p. ovale",
          "p ovale",
          "plasmodium ovale"
        )
      
      ~
        
        "Po",
      
      
      #########################################################
      # MIXED
      #########################################################
      
      str_detect(
        str_to_lower(
          type_infection
        ),
        "mixed|mixte|\\+|/"
      )
      
      ~
        
        "Mixed",
      
      
      #########################################################
      # NA
      #########################################################
      
      is.na(type_infection)
      
      ~
        
        NA_character_,
      
      
      #########################################################
      # AUTRES MODALITES
      #########################################################
      
      TRUE
      
      ~
        
        type_infection
      
    )
    
  )


###############################################################
# 15. AFFICHAGE DES MODALITES REELLES
###############################################################

cat("\n")
cat("============================================================\n")
cat("MODALITES DE type_infection\n")
cat("============================================================\n")


print(
  
  data %>%
    
    count(
      infection_type,
      sort = TRUE
    )
  
)


###############################################################
# 16. CREATION DU STATUT qPCR
###############################################################

data <- data %>%
  
  mutate(
    
    qpcr_status = case_when(
      
      q_pcr_result == 1
      ~
        "Positive",
      
      q_pcr_result == 0
      ~
        "Negative",
      
      TRUE
      ~
        "Missing"
      
    )
    
  )


###############################################################
# 17. DEFINITION DU GROUPE PRINCIPAL
#
# IMPORTANT :
#
# Infectious  = qPCR positive
# Uninfectious = qPCR negative
#
###############################################################

data <- data %>%
  
  mutate(
    
    panel = case_when(
      
      q_pcr_result == 1
      ~
        "Infectious",
      
      #q_pcr_result == 0
      #~
        #"Uninfectious",
      
      TRUE
      ~
        "Missing"
      
    )
    
  )


###############################################################
# 18. CREATION DU STATUT VISUEL
###############################################################

data <- data %>%
  
  mutate(
    
    visual_status = case_when(
      
      q_pcr_result == 0
      ~
        "Negative",
      
      q_pcr_result == 1 &
        infection_type == "Pf"
      ~
        "Pf",
      
      q_pcr_result == 1 &
        infection_type == "Pv"
      ~
        "Pv",
      
      q_pcr_result == 1 &
        infection_type == "Pm"
      ~
        "Pm",
      
      q_pcr_result == 1 &
        infection_type == "Po"
      ~
        "Po",
      
      q_pcr_result == 1 &
        infection_type == "Mixed"
      ~
        "Mixed",
      
      q_pcr_result == 1 &
        is.na(infection_type)
      ~
        "Positive_unknown",
      
      TRUE
      ~
        "Missing"
      
    )
    
  )


###############################################################
# 19. CONTROLE DU STATUT
###############################################################

cat("\n")
cat("============================================================\n")
cat("DISTRIBUTION DU STATUT VISUEL\n")
cat("============================================================\n")


print(
  
  data %>%
    
    count(
      panel,
      visual_status,
      sort = TRUE
    )
  
)


###############################################################
# 20. AGE INDIVIDUEL
#
# On utilise l'âge disponible à la première collecte.
#
###############################################################

age_individual <- data %>%
  
  group_by(
    code_ind
  ) %>%
  
  summarise(
    
    age_individual =
      
      if(
        all(is.na(age))
      ){
        
        NA_real_
        
      } else {
        
        first(
          
          age[
            !is.na(age)
          ]
          
        )
        
      },
    
    .groups = "drop"
    
  )


###############################################################
# 21. NOMBRE TOTAL DE COLLECTES PAR INDIVIDU
###############################################################

total_collection <- data %>%
  
  filter(
    !is.na(code_sample)
  ) %>%
  
  group_by(
    code_ind
  ) %>%
  
  summarise(
    
    total_col =
      n_distinct(
        code_sample
      ),
    
    .groups = "drop"
    
  )


###############################################################
# 22. PREPARATION DES DONNEES
###############################################################

plot_data <- data %>%
  
  left_join(
    
    age_individual,
    
    by = "code_ind"
    
  ) %>%
  
  left_join(
    
    total_collection,
    
    by = "code_ind"
    
  )


###############################################################
# 23. EXCLUSION DES qPCR MANQUANTS
###############################################################

excluded_data <- plot_data %>%
  
  filter(
    panel == "Missing"
  )


plot_data <- plot_data %>%
  
  filter(
    panel != "Missing"
  )


###############################################################
# 24. SAUVEGARDE DES DONNEES EXCLUES
###############################################################

write_csv(
  
  excluded_data,
  
  "Results/Tables/Figure_5_Excluded_qPCR_missing.csv"
  
)


###############################################################
# 25. VERIFICATION DES DONNEES DISPONIBLES
###############################################################

cat("\n")
cat("============================================================\n")
cat("DONNEES DE LA FIGURE 5\n")
cat("============================================================\n")


cat(
  "Individus : ",
  n_distinct(plot_data$code_ind),
  "\n",
  sep = ""
)


cat(
  "Observations : ",
  nrow(plot_data),
  "\n",
  sep = ""
)


cat(
  "Infectious : ",
  n_distinct(
    plot_data$code_ind[
      plot_data$panel == "Infectious"
    ]
  ),
  "\n",
  sep = ""
)


#cat(
  #"Uninfectious : ",
  #n_distinct(
    #plot_data$code_ind[
    #  plot_data$panel == "Uninfectious"
   # ]
  #),
  #"\n",
 # sep = ""
#)


###############################################################
# 26. ORDRE DES INDIVIDUS
#
# Chaque panneau possède son propre ordre vertical.
#
# On trie principalement par âge puis code_ind.
###############################################################

individual_order <- plot_data %>%
  
  distinct(
    
    panel,
    code_ind,
    age_individual,
    total_col
    
  ) %>%
  
  arrange(
    
    panel,
    desc(age_individual),
    code_ind
    
  ) %>%
  
  group_by(
    panel
  ) %>%
  
  mutate(
    
    row_id =
      row_number()
    
  ) %>%
  
  ungroup()


###############################################################
# 27. AJOUT DE LA POSITION VERTICALE
###############################################################

plot_data <- plot_data %>%
  
  left_join(
    
    individual_order %>%
      
      select(
        panel,
        code_ind,
        row_id
      ),
    
    by = c(
      "panel",
      "code_ind"
    )
    
  )


###############################################################
# 28. TABLE DES LABELS D'AGE
###############################################################

age_labels <- individual_order %>%
  
  mutate(
    
    age_label =
      
      ifelse(
        
        is.na(age_individual),
        
        "NA",
        
        format(
          round(
            age_individual,
            1
          ),
          trim = TRUE
        )
        
      )
    
  )


###############################################################
# 29. FACTEUR DU PANNEAU
###############################################################

plot_data <- plot_data %>%
  
  mutate(
    
    panel =
      factor(
        
        panel,
        
        levels = c(
          "Infectious"#,
          #"Uninfectious"
        )
        
      )
    
  )


###############################################################
# 30. PALETTE
###############################################################

infection_colors <- c(
  
  "Negative" =
    "#FFFFFF",
  
  "Pf" =
    "#D95F5F",
  
  "Pv" =
    "#69B7D6",
  
  "Pm" =
    "#8DA0CB",
  
  "Po" =
    "#66C2A5",
  
  "Mixed" =
    "#E6A57E",
  
  "Positive_unknown" =
    "#B8B8B8"
  
)


###############################################################
# 31. COULEUR DES CONTOURS
###############################################################

infection_border <- c(
  
  "Negative" =
    "#526A73",
  
  "Pf" =
    "#B84A4A",
  
  "Pv" =
    "#009FC2",
  
  "Pm" =
    "#667A91",
  
  "Po" =
    "#398F76",
  
  "Mixed" =
    "#B96E43",
  
  "Positive_unknown" =
    "#777777"
  
)


###############################################################
# 32. CREATION DE LA VARIABLE SHAPE
###############################################################

plot_data <- plot_data %>%
  
  mutate(
    
    point_shape = case_when(
      
      visual_status == "Negative"
      ~
        0,
      
      TRUE
      ~
        22
      
    )
    
  )


###############################################################
# 33. TAILLE DES POINTS
#
# Plus l'individu possède de collectes,
# plus le symbole est légèrement grand.
###############################################################

plot_data <- plot_data %>%
  
  mutate(
    
    point_size =
      
      scales::rescale(
        
        total_col,
        
        to = c(
          2.8,
          5.0
        ),
        
        from = range(
          total_col,
          na.rm = TRUE
        )
        
      )
    
  )


###############################################################
# 34. CAS PARTICULIER :
# SI TOUS LES INDIVIDUS ONT LE MEME NOMBRE DE COLLECTES
###############################################################

if(
  
  length(
    
    unique(
      plot_data$total_col
    )
    
  ) == 1
  
){
  
  plot_data$point_size <- 4
  
}


###############################################################
# 35. DONNEES POUR LES LABELS "TOTAL COL"
###############################################################

right_labels <- individual_order %>%
  
  mutate(
    
    panel =
      factor(
        
        panel,
        
        levels = c(
          "Infectious"#,
          #"Uninfectious"
        )
        
      )
    
  )


###############################################################
# 36. DONNEES POUR LES LIGNES DE REFERENCE
###############################################################

# Une ligne verticale pour chaque date de collecte
# unique.


collection_dates <- plot_data %>%
  
  filter(
    !is.na(collection_date)
  ) %>%
  
  distinct(
    collection_date
  ) %>%
  
  arrange(
    collection_date
  )


###############################################################
# 37. GRAPHIQUE PRINCIPAL
###############################################################

p <- ggplot(
  
  plot_data,
  
  aes(
    
    x = collection_date,
    
    y = row_id
    
  )
  
) +
  
  
  #############################################################
# LIGNES VERTICALES DISCRETES
#############################################################

geom_vline(
  
  data =
    collection_dates,
  
  aes(
    xintercept =
      as.numeric(
        collection_date
      )
  ),
  
  inherit.aes = FALSE,
  
  linewidth =
    0.25,
  
  linetype =
    "dashed",
  
  alpha =
    0.35
  
) +
  
  
  #############################################################
# POINTS
#############################################################

geom_point(
  
  aes(
    
    shape =
      point_shape,
    
    size =
      point_size,
    
    fill =
      visual_status,
    
    colour =
      visual_status
    
  ),
  
  stroke =
    0.9,
  
  alpha =
    0.95
  
) +
  
  
  #############################################################
# PALETTE DE REMPLISSAGE
#############################################################

scale_fill_manual(
  
  values =
    infection_colors,
  
  breaks =
    c(
      "Negative",
      "Pf",
      "Pv",
      "Pm",
      "Po",
      "Mixed",
      "Positive_unknown"
    ),
  
  labels =
    c(
      
      "Negative",
      "P. falciparum",
      "P. vivax",
      "P. malariae",
      "P. ovale",
      "Mixed infection",
      "Positive, species unknown"
      
    ),
  
  drop =
    FALSE
  
) +
  
  
  #############################################################
# PALETTE DES CONTOURS
#############################################################

scale_colour_manual(
  
  values =
    infection_border,
  
  breaks =
    c(
      "Negative",
      "Pf",
      "Pv",
      "Pm",
      "Po",
      "Mixed",
      "Positive_unknown"
    ),
  
  labels =
    c(
      
      "Negative",
      "P. falciparum",
      "P. vivax",
      "P. malariae",
      "P. ovale",
      "Mixed infection",
      "Positive, species unknown"
      
    ),
  
  drop =
    FALSE
  
) +
  
  
  #############################################################
# FORMES
#############################################################

scale_shape_identity(
  
  guide =
    "none"
  
) +
  
  
  #############################################################
# TAILLE
#############################################################

scale_size_identity(
  
  guide =
    "none"
  
) +
  
  
  #############################################################
# AXE X
#############################################################

scale_x_date(
  
  date_breaks =
    "3 months",
  
  date_labels =
    "%b\n%Y",
  
  expand =
    expansion(
      mult =
        c(
          0.03,
          0.10
        )
    )
  
) +
  
  
  #############################################################
# AXE Y
#############################################################

scale_y_continuous(
  
  breaks =
    
    age_labels$row_id,
  
  labels =
    
    age_labels$age_label,
  
  expand =
    expansion(
      mult =
        c(
          0.015,
          0.015
        )
    )
  
) +
  
  
  #############################################################
# PANNEAUX
#############################################################

facet_grid(
  
  panel ~ .,
  
  scales =
    "free_y",
  
  space =
    "free_y",
  
  labeller =
    
    labeller(
      
      panel =
        
        c(
          
          Infectious =
            "A  Infectious"#,
          
          #Uninfectious =
           # "B  Uninfectious"
          
        )
      
    )
  
) +
  
  
  #############################################################
# TITRES
#############################################################

labs(
  
  title =
    "Longitudinal individual malaria infection profiles",
  
  subtitle =
    "Each symbol represents one collection; individuals are followed across study visits",
  
  x =
    NULL,
  
  y =
    "Patient's age (years)",
  
  fill =
    "Infection type",
  
  colour =
    "Infection type"
  
) +
  
  
  #############################################################
# THEME
#############################################################

theme_classic(
  
  base_size =
    12
  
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
          10.5,
        
        colour =
          "grey30"
        
      ),
    
    axis.title.x =
      
      element_text(
        
        size =
          12,
        
        face =
          "bold"
        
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
          9,
        
        colour =
          "black"
        
      ),
    
    axis.text.y =
      
      element_text(
        
        size =
          7,
        
        colour =
          "black"
        
      ),
    
    axis.ticks =
      
      element_line(
        
        linewidth =
          0.5
        
      ),
    
    strip.background =
      
      element_blank(),
    
    strip.text =
      
      element_text(
        
        size =
          13,
        
        face =
          "bold",
        
        hjust =
          0
        
      ),
    
    panel.grid =
      
      element_blank(),
    
    legend.position =
      "bottom",
    
    legend.title =
      
      element_text(
        
        face =
          "bold"
        
      ),
    
    legend.text =
      
      element_text(
        
        size =
          9
        
      ),
    
    legend.key =
      
      element_blank(),
    
    legend.margin =
      
      margin(
        0,
        0,
        0,
        0
      ),
    
    plot.margin =
      
      margin(
        10,
        45,
        10,
        10
      )
    
  )


###############################################################
# 38. AJOUT DU TEXTE "TOTAL COL"
#
# Le nombre de collectes est affiché à droite de chaque ligne.
###############################################################

p <- p +
  
  geom_text(
    
    data =
      right_labels,
    
    aes(
      
      x =
        Inf,
      
      y =
        row_id,
      
      label =
        total_col
      
    ),
    
    inherit.aes =
      FALSE,
    
    hjust =
      -0.35,
    
    size =
      2.8,
    
    colour =
      "black"
    
  )


###############################################################
# 39. TITRE DE L'AXE DROIT
#
# Comme l'axe Y est discret/individuel, ggplot2 ne permet pas
# d'utiliser proprement sec_axis() ici.
#
# Nous ajoutons donc un label manuel.
###############################################################

p <- p +
  
  annotate(
    
    "text",
    
    x =
      Inf,
    
    y =
      Inf,
    
    label =
      "Total Col",
    
    hjust =
      -0.25,
    
    vjust =
      -0.8,
    
    fontface =
      "bold",
    
    size =
      3.5
    
  )


###############################################################
# 40. EXPORT PDF
###############################################################

n_rows_infectious <-
  
  n_distinct(
    
    plot_data$code_ind[
      
      plot_data$panel ==
        "Infectious"
      
    ]
    
  )


#n_rows_uninfectious <-
 # 
  #n_distinct(
   # 
    #plot_data$code_ind[
     # 
      #plot_data$panel ==
       # "Uninfectious"
      
    #]
    
  #)


n_rows_total <-
  
  n_rows_infectious #+
  #n_rows_uninfectious


###############################################################
# HAUTEUR AUTOMATIQUE
###############################################################

figure_height <-
  
  max(
    
    8,
    
    min(
      
      45,
      
      n_rows_total *
        0.075
      
    )
    
  )


figure_width <- 12


###############################################################
# 41. EXPORT PDF
###############################################################

pdf_file <-
  
  "Results/Figures/PDF/Figure_5_Longitudinal_Infection_Trajectories.pdf"


ggsave(
  
  filename =
    pdf_file,
  
  plot =
    p,
  
  width =
    figure_width,
  
  height =
    figure_height,
  
  units =
    "in",
  
  device =
    cairo_pdf
)


###############################################################
# 42. EXPORT SVG
###############################################################

svg_file <-
  
  "Results/Figures/SVG/Figure_5_Longitudinal_Infection_Trajectories.svg"


ggsave(
  
  filename =
    svg_file,
  
  plot =
    p,
  
  width =
    figure_width,
  
  height =
    figure_height,
  
  units =
    "in",
  
  device =
    svglite::svglite
)


###############################################################
# 43. EXPORT TIFF 600 DPI
###############################################################

tiff_file <-
  
  "Results/Figures/TIFF/Figure_5_Longitudinal_Infection_Trajectories.tiff"


ggsave(
  
  filename =
    tiff_file,
  
  plot =
    p,
  
  width =
    figure_width,
  
  height =
    figure_height,
  
  units =
    "in",
  
  dpi =
    600,
  
  compression =
    "lzw"
)


###############################################################
# 44. EXPORT DES DONNEES UTILISEES
###############################################################

write_csv(
  
  plot_data,
  
  "Results/Tables/Figure_5_Longitudinal_Infection_Trajectories_data.csv"
  
)


###############################################################
# 45. TABLEAU RESUME
###############################################################

summary_table <- plot_data %>%
  
  group_by(
    
    panel,
    
    visual_status
    
  ) %>%
  
  summarise(
    
    n_observations =
      n(),
    
    n_individuals =
      n_distinct(
        code_ind
      ),
    
    .groups =
      "drop"
    
  )


write_csv(
  
  summary_table,
  
  "Results/Tables/Figure_5_Longitudinal_Infection_Trajectories_summary.csv"
  
)


###############################################################
# 46. AFFICHAGE
###############################################################

print(p)


###############################################################
# 47. RESUME
###############################################################

cat("\n")
cat("============================================================\n")
cat("FIGURE 5 TERMINEE\n")
cat("============================================================\n")


cat(
  "\nNombre total d'individus : ",
  n_distinct(plot_data$code_ind),
  "\n",
  sep = ""
)


cat(
  "Individus Infectious : ",
  n_rows_infectious,
  "\n",
  sep = ""
)


cat(
  "Individus Uninfectious : ",
  n_rows_uninfectious,
  "\n",
  sep = ""
)


cat(
  "Nombre total d'observations : ",
  nrow(plot_data),
  "\n",
  sep = ""
)


cat(
  "\nPDF : ",
  pdf_file,
  "\n",
  sep = ""
)


cat(
  "SVG : ",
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
  "\nDonnées : ",
  "Results/Tables/Figure_5_Longitudinal_Infection_Trajectories_data.csv",
  "\n",
  sep = ""
)


cat("\n")
cat("============================================================\n")