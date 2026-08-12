```r
###############################################################
# =============================================================
# PARTIE 5
# 04_Figure4_Individual_Infection_Heatmap.R
#
# HEATMAP LONGITUDINALE INDIVIDUELLE
#
# Chaque ligne = 1 individu (code_ind)
# Chaque colonne = 1 visite
#
# Statuts :
#   Negative
#   Pf
#   Pv
#   Pm
#   Po
#   Mixed
#   Positive_unknown
#   Missing
#
# OBJECTIF :
#
# Visualiser directement les changements de statut d'infection
# chez les mêmes individus au cours du suivi longitudinal.
#
# =============================================================
###############################################################


###############################################################
# 1. PACKAGES
###############################################################

required_packages <- c(
  
  "tidyverse",
  "readr",
  "janitor",
  "ggplot2",
  "scales"
  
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
# 2. DOSSIERS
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
# 3. IMPORTATION
###############################################################

data_file <-
  
  "Results/CleanData/Book1_clean.csv"


if(!file.exists(data_file)){
  
  stop(
    
    paste0(
      
      "\nFichier introuvable : ",
      
      data_file
      
    )
    
  )
  
}


data <- read_csv(
  
  data_file,
  
  show_col_types = FALSE
  
)


###############################################################
# 4. NORMALISATION DES NOMS
###############################################################

names(data) <-
  
  janitor::make_clean_names(
    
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


missing_columns <-
  
  setdiff(
    
    required_columns,
    
    names(data)
    
  )


if(length(missing_columns) > 0){
  
  stop(
    
    paste0(
      
      "\nColonnes manquantes : ",
      
      paste(
        
        missing_columns,
        
        collapse = ", "
        
      )
      
    )
    
  )
  
}


###############################################################
# 6. NETTOYAGE
###############################################################

data <- data %>%
  
  mutate(
    
    code_ind =
      
      str_trim(
        
        as.character(
          
          code_ind
          
        )
        
      ),
    
    code_sample =
      
      str_trim(
        
        as.character(
          
          code_sample
          
        )
        
      ),
    
    type_infection =
      
      str_trim(
        
        as.character(
          
          type_infection
          
        )
        
      ),
    
    q_pcr_result =
      
      suppressWarnings(
        
        as.numeric(
          
          q_pcr_result
          
        )
        
      )
    
  )


###############################################################
# 7. EXTRACTION DE LA VISITE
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
# 8. ORDRE DES VISITES
###############################################################

visit_order <- c(
  
  "C1",
  
  "C2",
  
  "C3",
  
  "C4",
  
  "C5"
  
)


available_visits <-
  
  intersect(
    
    visit_order,
    
    unique(
      
      data$visit
      
    )
    
  )


if(length(available_visits) == 0){
  
  stop(
    
    "\nAucune visite C1-C5 détectée."
    
  )
  
}


###############################################################
# 9. NORMALISATION DE type_infection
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
# 10. STATUT qPCR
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
# 11. FONCTION DE RESOLUTION DU STATUT
###############################################################

resolve_status <- function(
    
  qpcr,
  
  infection
  
){
  
  qpcr <-
    
    qpcr[
      
      !is.na(qpcr)
      
    ]
  
  
  infection <-
    
    infection[
      
      !is.na(infection) &
        
        infection != ""
      
    ]
  
  
  #############################################################
  # POSITIF
  #############################################################
  
  if(
    
    any(
      
      qpcr == "Positive"
      
    )
    
  ){
    
    species <-
      
      unique(
        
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
    
    
    ###########################################################
    # INFECTION MIXTE
    ###########################################################
    
    if(
      
      length(species) >= 2
      
    ){
      
      return(
        
        "Mixed"
        
      )
      
    }
    
    
    ###########################################################
    # INFECTION MONO-SPECIFIQUE
    ###########################################################
    
    if(
      
      length(species) == 1
      
    ){
      
      return(
        
        species[1]
        
      )
      
    }
    
    
    ###########################################################
    # POSITIF SANS ESPECE
    ###########################################################
    
    return(
      
      "Positive_unknown"
      
    )
    
  }
  
  
  #############################################################
  # NEGATIF
  #############################################################
  
  if(
    
    any(
      
      qpcr == "Negative"
      
    )
    
  ){
    
    return(
      
      "Negative"
      
    )
    
  }
  
  
  #############################################################
  # MANQUANT
  #############################################################
  
  return(
    
    "Missing"
    
  )
  
}


###############################################################
# 12. UNE LIGNE PAR INDIVIDU ET VISITE
###############################################################

individual_status <- data %>%
  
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
    
    status =
      
      resolve_status(
        
        qpcr_status,
        
        infection_clean
        
      ),
    
    .groups =
      
      "drop"
    
  )


###############################################################
# 13. GRILLE COMPLETE
###############################################################

heatmap_data <- expand_grid(
  
  code_ind =
    
    unique(
      
      data$code_ind
      
    ),
  
  visit =
    
    available_visits
  
) %>%
  
  left_join(
    
    individual_status,
    
    by = c(
      
      "code_ind",
      
      "visit"
      
    )
    
  ) %>%
  
  mutate(
    
    status =
      
      replace_na(
        
        status,
        
        "Missing"
        
      )
    
  )


###############################################################
# 14. ORDRE DES INDIVIDUS
#
# On place d'abord les individus ayant au moins une infection
# positive.
#
###############################################################

positive_ids <- heatmap_data %>%
  
  filter(
    
    status %in%
      
      c(
        
        "Pf",
        
        "Pv",
        
        "Pm",
        
        "Po",
        
        "Mixed",
        
        "Positive_unknown"
        
      )
    
  ) %>%
  
  distinct(
    
    code_ind
    
  ) %>%
  
  pull(
    
    code_ind
    
  )


negative_ids <- heatmap_data %>%
  
  filter(
    
    code_ind %in%
      
      setdiff(
        
        unique(
          
          heatmap_data$code_ind
          
        ),
        
        positive_ids
        
      )
    
  ) %>%
  
  distinct(
    
    code_ind
    
  ) %>%
  
  pull(
    
    code_ind
    
  )


ordered_ids <- c(
  
  positive_ids,
  
  negative_ids
  
)


###############################################################
# 15. FACTEURS
###############################################################

heatmap_data <- heatmap_data %>%
  
  mutate(
    
    code_ind =
      
      factor(
        
        code_ind,
        
        levels =
          
          rev(
            
            ordered_ids
            
          )
        
      ),
    
    visit =
      
      factor(
        
        visit,
        
        levels =
          
          available_visits
        
      )
    
  )


###############################################################
# 16. ORDRE DES STATUTS
###############################################################

status_levels <- c(
  
  "Negative",
  
  "Pf",
  
  "Pv",
  
  "Pm",
  
  "Po",
  
  "Mixed",
  
  "Positive_unknown",
  
  "Missing"
  
)


heatmap_data <- heatmap_data %>%
  
  mutate(
    
    status =
      
      factor(
        
        status,
        
        levels =
          
          status_levels
        
      )
    
  )


###############################################################
# 17. PALETTE
###############################################################

status_colors <- c(
  
  "Negative" =
    
    "#D9D9D9",
  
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
    
    "#7F7F7F",
  
  "Missing" =
    
    "#FFFFFF"
  
)


###############################################################
# 18. VERIFICATION DES MODALITES
###############################################################

observed_status <-
  
  unique(
    
    as.character(
      
      heatmap_data$status
      
    )
    
  )


observed_status <-
  
  observed_status[
    
    !is.na(
      
      observed_status
      
    )
    
  ]


unknown_status <-
  
  setdiff(
    
    observed_status,
    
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
  
  
  status_colors <-
    
    c(
      
      status_colors,
      
      extra_colors
      
    )
  
}


###############################################################
# 19. TABLEAU DE CONTROLE
###############################################################

control_table <- heatmap_data %>%
  
  count(
    
    visit,
    
    status
    
  )


cat("\n")
cat("============================================================\n")
cat("CONTROLE DE LA HEATMAP\n")
cat("============================================================\n")

print(
  
  control_table
  
)


###############################################################
# 20. SAUVEGARDE DES DONNEES
###############################################################

write_csv(
  
  heatmap_data %>%
    
    mutate(
      
      code_ind =
        
        as.character(
          
          code_ind
          
        ),
      
      visit =
        
        as.character(
          
          visit
          
        ),
      
      status =
        
        as.character(
          
          status
          
        )
      
    ),
  
  "Results/Tables/Figure_4_Individual_Infection_Heatmap_data.csv"
  
)


###############################################################
# 21. CREATION DE LA HEATMAP
###############################################################

p <- ggplot(
  
  heatmap_data,
  
  aes(
    
    x = visit,
    
    y = code_ind,
    
    fill = status
    
  )
  
) +
  
  
  #############################################################
# CELLULES
#############################################################

geom_tile(
  
  color =
    
    "white",
  
  linewidth =
    
    0.25
  
) +
  
  
  #############################################################
# PALETTE
#############################################################

scale_fill_manual(
  
  values =
    
    status_colors,
  
  drop =
    
    FALSE,
  
  na.value =
    
    "white"
  
) +
  
  
  #############################################################
# AXES
#############################################################

scale_x_discrete(
  
  labels =
    
    c(
      
      C1 = "Inclusion",
      
      C2 = "Visit 2",
      
      C3 = "Visit 3",
      
      C4 = "Visit 4",
      
      C5 = "Visit 5"
      
    )
  
) +
  
  
  #############################################################
# TITRES
#############################################################

labs(
  
  title =
    
    "Individual longitudinal malaria infection profiles",
  
  subtitle =
    
    "Each row represents one individual followed across study visits",
  
  x =
    
    "Collection visit",
  
  y =
    
    "Individual",
  
  fill =
    
    "Infection status",
  
  caption =
    
    paste0(
      
      "Negative = qPCR-negative; Pf/Pv/Pm/Po = single-species infection; ",
      
      "Mixed = ≥2 Plasmodium species; Missing = no interpretable result."
      
    )
  
) +
  
  
  #############################################################
# THEME
#############################################################

theme_minimal(
  
  base_size =
    
    11
  
) +
  
  theme(
    
    plot.title =
      
      element_text(
        
        size =
          
          16,
        
        face =
          
          "bold"
        
      ),
    
    plot.subtitle =
      
      element_text(
        
        size =
          
          11,
        
        color =
          
          "grey30"
        
      ),
    
    axis.title =
      
      element_text(
        
        face =
          
          "bold"
        
      ),
    
    axis.text.x =
      
      element_text(
        
        size =
          
          10,
        
        face =
          
          "bold"
        
      ),
    
    axis.text.y =
      
      element_text(
        
        size =
          
          4
        
      ),
    
    panel.grid =
      
      element_blank(),
    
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
    
    legend.position =
      
      "right",
    
    plot.caption =
      
      element_text(
        
        size =
          
          8,
        
        color =
          
          "grey40",
        
        hjust =
          
          0
        
      ),
    
    plot.margin =
      
      margin(
        
        15,
        
        15,
        
        15,
        
        15
        
      )
    
  )


###############################################################
# 22. ADAPTATION AUTOMATIQUE DE LA HAUTEUR
#
# Plus il y a d'individus, plus la figure sera haute.
#
###############################################################

n_individuals <-
  
  n_distinct(
    
    heatmap_data$code_ind
    
  )


figure_height <-
  
  max(
    
    7,
    
    min(
      
      30,
      
      n_individuals *
        
        0.055
      
    )
    
  )


###############################################################
# 23. EXPORT PDF
###############################################################

pdf_file <-
  
  "Results/Figures/PDF/Figure_4_Individual_Infection_Heatmap.pdf"


ggsave(
  
  filename =
    
    pdf_file,
  
  plot =
    
    p,
  
  width =
    
    10,
  
  height =
    
    figure_height,
  
  units =
    
    "in",
  
  device =
    
    cairo_pdf
  
)


###############################################################
# 24. EXPORT SVG
###############################################################

svg_file <-
  
  "Results/Figures/SVG/Figure_4_Individual_Infection_Heatmap.svg"


ggsave(
  
  filename =
    
    svg_file,
  
  plot =
    
    p,
  
  width =
    
    10,
  
  height =
    
    figure_height,
  
  units =
    
    "in",
  
  device =
    
    svglite::svglite
  
)


###############################################################
# 25. EXPORT TIFF 600 DPI
###############################################################

tiff_file <-
  
  "Results/Figures/TIFF/Figure_4_Individual_Infection_Heatmap.tiff"


ggsave(
  
  filename =
    
    tiff_file,
  
  plot =
    
    p,
  
  width =
    
    10,
  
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
# 26. AFFICHAGE
###############################################################

print(p)


###############################################################
# 27. RESUME FINAL
###############################################################

cat("\n")
cat("============================================================\n")
cat("FIGURE 4 TERMINEE\n")
cat("============================================================\n")

cat(
  
  "Nombre d'individus : ",
  
  n_individuals,
  
  "\n",
  
  sep = ""
  
)


cat(
  
  "Nombre de visites : ",
  
  length(
    
    available_visits
    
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
  
  "CSV  : Results/Tables/Figure_4_Individual_Infection_Heatmap_data.csv\n"
  
)

cat("\n")
cat("============================================================\n")
```
