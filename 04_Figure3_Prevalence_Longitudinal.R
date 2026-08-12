```r
###############################################################
# =============================================================
# 04_Figure3_Prevalence_Longitudinal.R
#
# FIGURE 3
# Positivité qPCR longitudinale par visite
#
# OBJECTIF :
#   Montrer l'évolution de la positivité qPCR entre C1 et C5.
#
# VARIABLES :
#
#   code_ind
#   code_sample
#   q_pcr_result
#
# VISITES :
#   C1 = Inclusion
#   C2 = Visit 2
#   C3 = Visit 3
#   C4 = Visit 4
#   C5 = Visit 5
#
# FIGURE :
#   - proportion positive
#   - IC95 %
#   - nombre testé (n)
#   - nombre positif (positive)
#
# SORTIES :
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
# 5. VERIFICATION
###############################################################

required_columns <- c(
  "code_ind",
  "code_sample",
  "q_pcr_result"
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
    
    q_pcr_result =
      suppressWarnings(
        as.numeric(q_pcr_result)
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
# 8. VISITES DISPONIBLES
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
    "\nAucune visite C1-C5 n'a été trouvée."
  )
  
}


###############################################################
# 9. LABELS
###############################################################

visit_labels <- c(
  C1 = "Inclusion",
  C2 = "Visit 2",
  C3 = "Visit 3",
  C4 = "Visit 4",
  C5 = "Visit 5"
)


###############################################################
# 10. CREATION DU STATUT qPCR
###############################################################

data <- data %>%
  
  mutate(
    
    qPCR_status = case_when(
      
      q_pcr_result == 1 ~
        "Positive",
      
      q_pcr_result == 0 ~
        "Negative",
      
      TRUE ~
        "Missing"
      
    )
    
  )


###############################################################
# 11. RESOLUTION DES DOUBLONS
#
# Une personne peut théoriquement avoir plusieurs lignes
# pour la même visite.
#
# Règle :
#
#   au moins un résultat positif -> Positive
#   sinon au moins un négatif     -> Negative
#   sinon                         -> Missing
###############################################################

resolve_qpcr <- function(x){
  
  x <- x[
    !is.na(x)
  ]
  
  
  if(length(x) == 0){
    
    return("Missing")
    
  }
  
  
  if(any(x == "Positive")){
    
    return("Positive")
    
  }
  
  
  if(any(x == "Negative")){
    
    return("Negative")
    
  }
  
  
  return("Missing")
  
}


###############################################################
# 12. UNE LIGNE = UN INDIVIDU × UNE VISITE
###############################################################

long_data <- data %>%
  
  select(
    code_ind,
    visit,
    qPCR_status
  ) %>%
  
  group_by(
    code_ind,
    visit
  ) %>%
  
  summarise(
    
    qPCR_status =
      resolve_qpcr(
        qPCR_status
      ),
    
    .groups = "drop"
    
  )


###############################################################
# 13. CREATION DE LA GRILLE COMPLETE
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
    
    qPCR_status =
      replace_na(
        qPCR_status,
        "Missing"
      )
    
  )


###############################################################
# 14. STATISTIQUES PAR VISITE
###############################################################

summary_data <- complete_data %>%
  
  group_by(
    visit
  ) %>%
  
  summarise(
    
    n_total =
      sum(
        qPCR_status != "Missing"
      ),
    
    n_positive =
      sum(
        qPCR_status == "Positive"
      ),
    
    n_negative =
      sum(
        qPCR_status == "Negative"
      ),
    
    n_missing =
      sum(
        qPCR_status == "Missing"
      ),
    
    .groups = "drop"
    
  )


###############################################################
# 15. PROPORTION POSITIVE
###############################################################

summary_data <- summary_data %>%
  
  mutate(
    
    positivity =
      if_else(
        n_total > 0,
        n_positive / n_total,
        NA_real_
      )
    
  )


###############################################################
# 16. IC95 % BINOMIAL EXACT
###############################################################

calculate_ci <- function(
    positive,
    total
){
  
  if(
    is.na(total) ||
    total == 0
  ){
    
    return(
      c(
        lower = NA_real_,
        upper = NA_real_
      )
    )
    
  }
  
  
  result <- binom.test(
    
    positive,
    
    total,
    
    conf.level = 0.95
    
  )
  
  
  c(
    
    lower =
      result$conf.int[1],
    
    upper =
      result$conf.int[2]
    
  )
  
}


ci_values <- t(
  
  mapply(
    
    calculate_ci,
    
    summary_data$n_positive,
    
    summary_data$n_total
    
  )
  
)


summary_data$ci_lower <-
  ci_values[, "lower"]


summary_data$ci_upper <-
  ci_values[, "upper"]


###############################################################
# 17. POURCENTAGES
###############################################################

summary_data <- summary_data %>%
  
  mutate(
    
    positivity_percent =
      positivity * 100,
    
    ci_lower_percent =
      ci_lower * 100,
    
    ci_upper_percent =
      ci_upper * 100
    
  )


###############################################################
# 18. ORDRE DES VISITES
###############################################################

summary_data <- summary_data %>%
  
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
    
  )


###############################################################
# 19. SAUVEGARDE DES RESULTATS
###############################################################

write_csv(
  
  summary_data,
  
  "Results/Tables/Figure_3_qPCR_positivity_summary.csv"
  
)


###############################################################
# 20. AFFICHAGE DES STATISTIQUES
###############################################################

cat("\n")
cat("============================================================\n")
cat("FIGURE 3 - POSITIVITE qPCR\n")
cat("============================================================\n")

print(summary_data)


###############################################################
# 21. CREATION DU TEXTE n
###############################################################

summary_data <- summary_data %>%
  
  mutate(
    
    label_n =
      paste0(
        "n = ",
        n_total
      ),
    
    label_positive =
      paste0(
        n_positive,
        "/",
        n_total
      )
    
  )


###############################################################
# 22. GRAPHIQUE
###############################################################

p <- ggplot(
  
  summary_data,
  
  aes(
    x = visit,
    y = positivity_percent,
    group = 1
  )
  
) +
  
  
  #############################################################
# IC95 %
#############################################################

geom_errorbar(
  
  aes(
    
    ymin = ci_lower_percent,
    
    ymax = ci_upper_percent
    
  ),
  
  width = 0.12,
  
  linewidth = 0.7
  
) +
  
  
  #############################################################
# LIGNE
#############################################################

geom_line(
  
  linewidth = 0.9
  
) +
  
  
  #############################################################
# POINTS
#############################################################

geom_point(
  
  size = 4,
  
  shape = 21,
  
  fill = "white",
  
  stroke = 1.2
  
) +
  
  
  #############################################################
# ETIQUETTES DE POSITIVITE
#############################################################

geom_text(
  
  aes(
    
    label =
      paste0(
        sprintf(
          "%.1f",
          positivity_percent
        ),
        "%"
      )
    
  ),
  
  vjust = -1.3,
  
  size = 4,
  
  fontface = "bold"
  
) +
  
  
  #############################################################
# EFFECTIFS
#############################################################

geom_text(
  
  aes(
    
    label =
      paste0(
        "n=",
        n_total
      )
    
  ),
  
  vjust = 2.5,
  
  size = 3.5
  
) +
  
  
  #############################################################
# AXE Y
#############################################################

scale_y_continuous(
  
  limits = c(
    0,
    max(
      100,
      max(
        summary_data$ci_upper_percent,
        na.rm = TRUE
      ) + 10
    )
  ),
  
  breaks = seq(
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
      mult = c(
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
    "Longitudinal qPCR positivity",
  
  subtitle =
    "Proportion of individuals with a positive qPCR result",
  
  x = NULL,
  
  y =
    "qPCR positivity",
  
  caption =
    "Points represent proportions; error bars indicate exact 95% binomial confidence intervals."
  
) +
  
  
  #############################################################
# THEME
#############################################################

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
    
    plot.caption =
      element_text(
        size = 9,
        color = "grey40",
        hjust = 0
      ),
    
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
# 23. EXPORT PDF
###############################################################

pdf_file <-
  
  "Results/Figures/PDF/Figure_3_qPCR_positivity_Longitudinal.pdf"


ggsave(
  
  filename =
    pdf_file,
  
  plot =
    p,
  
  width =
    9,
  
  height =
    7,
  
  units =
    "in",
  
  device =
    cairo_pdf
  
)


###############################################################
# 24. EXPORT SVG
###############################################################

svg_file <-
  
  "Results/Figures/SVG/Figure_3_qPCR_positivity_Longitudinal.svg"


ggsave(
  
  filename =
    svg_file,
  
  plot =
    p,
  
  width =
    9,
  
  height =
    7,
  
  units =
    "in",
  
  device =
    svglite::svglite
  
)


###############################################################
# 25. EXPORT TIFF 600 DPI
###############################################################

tiff_file <-
  
  "Results/Figures/TIFF/Figure_3_qPCR_positivity_Longitudinal.tiff"


ggsave(
  
  filename =
    tiff_file,
  
  plot =
    p,
  
  width =
    9,
  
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
# 26. AFFICHAGE
###############################################################

print(p)


###############################################################
# 27. MESSAGE FINAL
###############################################################

cat("\n")
cat("============================================================\n")
cat("FIGURE 3 TERMINEE AVEC SUCCES\n")
cat("============================================================\n")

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
  "CSV  : Results/Tables/Figure_3_qPCR_positivity_summary.csv\n"
)

cat("\n")
cat("============================================================\n")
```
