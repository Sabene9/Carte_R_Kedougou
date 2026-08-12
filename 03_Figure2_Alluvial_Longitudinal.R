```r
###############################################################
# =============================================================
# 03_Figure2_Alluvial_Longitudinal.R
#
# DIAGRAMME ALLUVIAL LONGITUDINAL
#
# Objectif :
#   Visualiser l'évolution du statut d'infection des mêmes
#   individus entre C1, C2, C3, C4 et C5.
#
# Identifiant :
#   code_ind
#
# Exemple :
#
# MSS1-001
#   C1 -> Negative
#   C2 -> Negative
#   C3 -> Pf
#   C4 -> Negative
#   C5 -> Missing
#
# Sorties :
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
  "ggalluvial",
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
# 4. NORMALISATION DES NOMS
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
# 8. VERIFICATION DES VISITES
###############################################################

if(all(is.na(data$visit))){
  
  stop(
    "\nAucune visite n'a pu être extraite de code_sample."
  )
  
}


###############################################################
# 9. ORDRE DES VISITES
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


if(length(available_visits) < 2){
  
  stop(
    "\nIl faut au moins deux visites pour construire un diagramme alluvial."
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
# 11. CREATION DU STATUT D'INFECTION
###############################################################

data <- data %>%
  
  mutate(
    
    infection = case_when(
      
      q_pcr_result == 0 ~
        "Negative",
      
      q_pcr_result == 1 &
        !is.na(type_infection) &
        type_infection != "" ~
        type_infection,
      
      q_pcr_result == 1 &
        (
          is.na(type_infection) |
            type_infection == ""
        ) ~
        "Positive",
      
      TRUE ~
        "Missing"
      
    )
    
  )


###############################################################
# 12. NORMALISATION DES INFECTIONS
###############################################################

data <- data %>%
  
  mutate(
    
    infection = case_when(
      
      str_to_lower(infection) %in%
        c(
          "negative",
          "negatif",
          "négatif",
          "neg",
          "0"
        ) ~ "Negative",
      
      str_to_lower(infection) %in%
        c(
          "pf",
          "p. falciparum",
          "p falciparum",
          "plasmodium falciparum"
        ) ~ "Pf",
      
      str_to_lower(infection) %in%
        c(
          "pv",
          "p. vivax",
          "p vivax",
          "plasmodium vivax"
        ) ~ "Pv",
      
      str_to_lower(infection) %in%
        c(
          "pm",
          "p. malariae",
          "p malariae",
          "plasmodium malariae"
        ) ~ "Pm",
      
      str_to_lower(infection) %in%
        c(
          "po",
          "p. ovale",
          "p ovale",
          "plasmodium ovale"
        ) ~ "Po",
      
      str_to_lower(infection) %in%
        c(
          "mixed",
          "mixte",
          "mixed infection",
          "infection mixte"
        ) ~ "Mixed",
      
      TRUE ~ infection
      
    )
    
  )


###############################################################
# 13. RESOLUTION DES DOUBLONS
###############################################################

resolve_infection <- function(x){
  
  x <- unique(
    x[
      !is.na(x) &
        x != ""
    ]
  )
  
  
  if(length(x) == 0){
    
    return("Missing")
    
  }
  
  
  if(length(x) == 1){
    
    return(x)
    
  }
  
  
  positive_species <- intersect(
    
    x,
    
    c(
      "Pf",
      "Pv",
      "Pm",
      "Po",
      "Mixed",
      "Positive"
    )
    
  )
  
  
  if(length(positive_species) > 1){
    
    return("Mixed")
    
  }
  
  
  if(length(positive_species) == 1){
    
    return(positive_species)
    
  }
  
  
  return(x[1])
  
}


###############################################################
# 14. UNE LIGNE = UN INDIVIDU × UNE VISITE
###############################################################

long_data <- data %>%
  
  select(
    code_ind,
    visit,
    infection
  ) %>%
  
  group_by(
    code_ind,
    visit
  ) %>%
  
  summarise(
    
    infection =
      resolve_infection(
        infection
      ),
    
    .groups = "drop"
    
  )


###############################################################
# 15. GRILLE COMPLETE
###############################################################

complete_data <- tidyr::expand_grid(
  
  code_ind =
    unique(
      long_data$code_ind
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
# 16. VERIFICATION DU NOMBRE D'INDIVIDUS
###############################################################

n_individuals <- n_distinct(
  complete_data$code_ind
)


cat("\n")
cat("============================================================\n")
cat("CONTROLE DES DONNEES\n")
cat("============================================================\n")

cat(
  "Nombre d'individus : ",
  n_individuals,
  "\n",
  sep = ""
)

cat(
  "Nombre de visites : ",
  length(available_visits),
  "\n",
  sep = ""
)

cat(
  "Visites : ",
  paste(
    available_visits,
    collapse = " -> "
  ),
  "\n",
  sep = ""
)


###############################################################
# 17. TABLEAU LARGE
###############################################################

wide_data <- complete_data %>%
  
  pivot_wider(
    
    id_cols = code_ind,
    
    names_from = visit,
    
    values_from = infection
    
  )


###############################################################
# 18. ORDRE DES COLONNES
###############################################################

wide_data <- wide_data %>%
  
  select(
    
    code_ind,
    
    all_of(
      available_visits
    )
    
  )


###############################################################
# 19. SAUVEGARDE DU TABLEAU LARGE
###############################################################

write_csv(
  
  wide_data,
  
  "Results/Tables/Figure_2_Alluvial_wide.csv"
  
)


###############################################################
# 20. TRANSFORMATION EN FORMAT LODES
#
# C'est ici que nous réglons définitivement le problème
# rencontré avec geom_alluvium().
#
# Le format lodes contient explicitement :
#
#   x
#   stratum
#   alluvium
#
###############################################################

lodes_data <- complete_data %>%
  
  mutate(
    
    visit =
      factor(
        visit,
        levels = available_visits,
        labels = visit_labels[
          available_visits
        ],
        ordered = TRUE
      )
    
  ) %>%
  
  rename(
    
    alluvium = code_ind,
    
    stratum = infection,
    
    x = visit
    
  )


###############################################################
# 21. VERIFICATION DU FORMAT LODES
###############################################################

required_lodes_columns <- c(
  "x",
  "stratum",
  "alluvium"
)


if(!all(
  required_lodes_columns %in%
  names(lodes_data)
)){
  
  stop(
    "\nLe format lodes n'a pas été correctement créé."
  )
  
}


###############################################################
# 22. FACTEUR DU STATUT
###############################################################

infection_order <- c(
  "Negative",
  "Pf",
  "Pv",
  "Pm",
  "Po",
  "Mixed",
  "Positive",
  "Missing"
)


lodes_data <- lodes_data %>%
  
  mutate(
    
    stratum =
      factor(
        stratum,
        levels = infection_order
      )
    
  )


###############################################################
# 23. PALETTE PRINCIPALE
###############################################################

infection_colors <- c(
  
  "Negative" = "#BDBDBD",
  
  "Pf" = "#0072B2",
  
  "Pv" = "#009E73",
  
  "Pm" = "#CC79A7",
  
  "Po" = "#E69F00",
  
  "Mixed" = "#D55E00",
  
  "Positive" = "#56B4E9",
  
  "Missing" = "#F2F2F2"
  
)


###############################################################
# 24. DETECTION DES MODALITES INCONNUES
###############################################################

present_infections <- unique(
  as.character(
    lodes_data$stratum
  )
)


present_infections <-
  present_infections[
    !is.na(present_infections)
  ]


unknown_infections <- setdiff(
  
  present_infections,
  
  names(
    infection_colors
  )
  
)


###############################################################
# 25. COULEURS AUTOMATIQUES
###############################################################

if(length(unknown_infections) > 0){
  
  extra_colors <- setNames(
    
    grDevices::hcl.colors(
      
      length(
        unknown_infections
      ),
      
      palette = "Dark 3"
      
    ),
    
    unknown_infections
    
  )
  
  
  infection_colors <- c(
    
    infection_colors,
    
    extra_colors
    
  )
  
}


###############################################################
# 26. SAUVEGARDE DE LA PALETTE
###############################################################

palette_table <- tibble(
  
  infection =
    names(
      infection_colors
    ),
  
  color =
    unname(
      infection_colors
    )
  
)


write_csv(
  
  palette_table,
  
  "Results/Tables/Figure_2_Alluvial_palette.csv"
  
)


###############################################################
# 27. CREATION DU GRAPHIQUE
#
# IMPORTANT :
#
# Nous utilisons maintenant :
#
#   x
#   stratum
#   alluvium
#
# directement.
#
###############################################################

p <- ggplot(
  
  lodes_data,
  
  aes(
    
    x = x,
    
    stratum = stratum,
    
    alluvium = alluvium,
    
    y = 1,
    
    fill = stratum
    
  )
  
)


###############################################################
# 28. FLUX
###############################################################

p <- p +
  
  geom_alluvium(
    
    alpha = 0.55,
    
    width = 0.12,
    
    color = NA,
    
    knot.pos = 0.35
    
  )


###############################################################
# 29. STRATES
###############################################################

p <- p +
  
  geom_stratum(
    
    width = 0.12,
    
    color = "white",
    
    linewidth = 0.35
    
  )


###############################################################
# 30. ETIQUETTES
###############################################################

p <- p +
  
  geom_text(
    
    stat = "stratum",
    
    aes(
      
      label = paste0(
        
        after_stat(stratum),
        
        "(n=",
        
        after_stat(count),
        
        ")"
        
      )
      
    ),
    
    size = 3.2,
    
    lineheight = 0.9,
    
    color = "black"
    
  )


###############################################################
# 31. PALETTE
###############################################################

p <- p +
  
  scale_fill_manual(
    
    values =
      infection_colors,
    
    drop = FALSE
    
  )


###############################################################
# 32. TITRES
###############################################################

p <- p +
  
  labs(
    
    title =
      "Longitudinal dynamics of malaria infection",
    
    subtitle =
      paste0(
        
        n_individuals,
        
        " individuals followed across ",
        
        length(
          available_visits
        ),
        
        " visits"
        
      ),
    
    x = NULL,
    
    y = "Number of individuals",
    
    fill = "Infection status"
    
  )


###############################################################
# 33. THEME PUBLICATION
###############################################################

p <- p +
  
  theme_classic(
    
    base_size = 13
    
  ) +
  
  theme(
    
    plot.title =
      element_text(
        size = 17,
        face = "bold",
        hjust = 0
      ),
    
    plot.subtitle =
      element_text(
        size = 11,
        color = "grey30",
        hjust = 0
      ),
    
    axis.title.y =
      element_text(
        size = 12,
        face = "bold"
      ),
    
    axis.text.x =
      element_text(
        size = 11,
        face = "bold"
      ),
    
    axis.text.y =
      element_text(
        size = 10
      ),
    
    legend.title =
      element_text(
        size = 11,
        face = "bold"
      ),
    
    legend.text =
      element_text(
        size = 10
      ),
    
    legend.position =
      "right",
    
    panel.grid.major.y =
      element_line(
        linewidth = 0.2,
        color = "grey90"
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
# 34. EXPORT PDF
###############################################################

pdf_file <-
  
  "Results/Figures/PDF/Figure_2_Alluvial_Longitudinal.pdf"


ggsave(
  
  filename = pdf_file,
  
  plot = p,
  
  width = 13,
  
  height = 8,
  
  units = "in",
  
  device = cairo_pdf
  
)


###############################################################
# 35. EXPORT SVG
###############################################################

svg_file <-
  
  "Results/Figures/SVG/Figure_2_Alluvial_Longitudinal.svg"


ggsave(
  
  filename = svg_file,
  
  plot = p,
  
  width = 13,
  
  height = 8,
  
  units = "in",
  
  device = svglite::svglite
  
)


###############################################################
# 36. EXPORT TIFF 600 DPI
###############################################################

tiff_file <-
  
  "Results/Figures/TIFF/Figure_2_Alluvial_Longitudinal.tiff"


ggsave(
  
  filename = tiff_file,
  
  plot = p,
  
  width = 13,
  
  height = 8,
  
  units = "in",
  
  dpi = 600,
  
  compression = "lzw"
  
)


###############################################################
# 37. AFFICHAGE
###############################################################

print(p)


###############################################################
# 38. CONTROLE FINAL
###############################################################

cat("\n")
cat("============================================================\n")
cat("FIGURE 2 - ALLUVIAL LONGITUDINAL\n")
cat("============================================================\n")

cat(
  "Individus : ",
  n_individuals,
  "\n",
  sep = ""
)

cat(
  "Visites : ",
  paste(
    available_visits,
    collapse = " -> "
  ),
  "\n",
  sep = ""
)

cat(
  "Modalités : ",
  paste(
    present_infections,
    collapse = ", "
  ),
  "\n",
  sep = ""
)

cat("\nFichiers :\n")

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
  "CSV  : Results/Tables/Figure_2_Alluvial_wide.csv\n"
)

cat("\n")
cat("============================================================\n")
cat("FIGURE 2 TERMINEE AVEC SUCCES\n")
cat("============================================================\n")
```
