```r
###############################################################
# PROJECT : Longitudinal malaria analysis
# FILE    : 02_Figure1_Heatmap.R
#
# FIGURE 1
# Heatmap longitudinale des individus et des infections
#
# OBJECTIF :
#   - 1 ligne = 1 individu (code_ind)
#   - 1 colonne = 1 période de collecte
#   - couleur = statut/type d'infection
#   - annotations = sexe, âge, village, zone, structure de santé
#
# SOURCE :
#   Results/CleanData/Book1_clean.csv
#
# SORTIES :
#   Results/Figures/PDF/Figure_1_Heatmap.pdf
#   Results/Figures/SVG/Figure_1_Heatmap.svg
#   Results/Figures/TIFF/Figure_1_Heatmap.tiff
#
# IMPORTANT :
#   Exécuter 01_Import_Cleaning.R avant ce script.
###############################################################


###############################################################
# 1. PACKAGES
###############################################################

required_packages <- c(
  "tidyverse",
  "readr",
  "stringr",
  "janitor",
  "ComplexHeatmap",
  "circlize",
  "grid",
  "svglite",
  "scales"
)


###############################################################
# 2. INSTALLATION AUTOMATIQUE DES PACKAGES MANQUANTS
###############################################################

installed_packages <- rownames(installed.packages())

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


###############################################################
# 3. CHARGEMENT DES PACKAGES
###############################################################

invisible(
  lapply(
    required_packages,
    library,
    character.only = TRUE
  )
)


###############################################################
# 4. CREATION DES DOSSIERS DE SORTIE
###############################################################

output_dirs <- c(
  
  "Results",
  
  "Results/Figures",
  
  "Results/Figures/PDF",
  
  "Results/Figures/SVG",
  
  "Results/Figures/TIFF",
  
  "Results/Tables",
  
  "Results/Logs"
  
)


for(dir in output_dirs){
  
  if(!dir.exists(dir)){
    
    dir.create(
      dir,
      recursive = TRUE,
      showWarnings = FALSE
    )
    
  }
  
}


###############################################################
# 5. IMPORTATION DES DONNEES
###############################################################

data_file <- "Results/CleanData/Book1_clean.csv"


if(!file.exists(data_file)){
  
  stop(
    paste0(
      "\nLe fichier suivant est introuvable :\n",
      data_file,
      "\n\n",
      "Veuillez exécuter 01_Import_Cleaning.R avant ce script."
    )
  )
  
}


data <- read_csv(
  data_file,
  show_col_types = FALSE
)


###############################################################
# 6. NORMALISATION DES NOMS DE COLONNES
###############################################################

names(data) <- janitor::make_clean_names(
  names(data)
)


###############################################################
# 7. VERIFICATION DES COLONNES OBLIGATOIRES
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
      "\nColonnes obligatoires manquantes :\n",
      paste(
        missing_columns,
        collapse = ", "
      )
    )
  )
  
}


###############################################################
# 8. NETTOYAGE DES VARIABLES PRINCIPALES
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
# 9. RECONSTRUCTION DE LA VISITE
#
# code_sample :
#
# C1_MSS1-001
# C2_MSS1-001
# C3_MSS1-001
# C4_MSS1-001
# C5_MSS1-001
#
# devient :
#
# C1
# C2
# C3
# C4
# C5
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
# 10. VERIFICATION DES VISITES
###############################################################

if(all(is.na(data$visit))){
  
  stop(
    paste0(
      "\nImpossible d'extraire les visites depuis code_sample.\n",
      "Exemple attendu : C1_MSS1-001"
    )
  )
  
}


###############################################################
# 11. LABELS DES VISITES
#
# Vous pourrez modifier les noms si vous connaissez
# les véritables dates/semaines de suivi.
###############################################################

visit_levels <- c(
  
  "C1",
  "C2",
  "C3",
  "C4",
  "C5"
  
)


visit_labels <- c(
  
  C1 = "Inclusion",
  C2 = "Visit 2",
  C3 = "Visit 3",
  C4 = "Visit 4",
  C5 = "Visit 5"
  
)


###############################################################
# 12. APPLICATION DE L'ORDRE DES VISITES
###############################################################

available_visits <- intersect(
  visit_levels,
  unique(data$visit)
)


data <- data %>%
  
  mutate(
    
    visit =
      factor(
        visit,
        levels = available_visits,
        ordered = TRUE
      )
    
  )


###############################################################
# 13. CREATION DU STATUT D'INFECTION
#
# q_pcr_result :
#
# 0 = négatif
# 1 = positif
#
# Lorsque q_pcr_result = 0 et type_infection = NA :
#       infection = Negative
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
        (is.na(type_infection) |
           type_infection == "") ~
        "Positive",
      
      TRUE ~
        "Missing"
      
    )
    
  )


###############################################################
# 14. NORMALISATION DES NOMS D'INFECTION
#
# Cette étape permet de gérer différentes écritures.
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
        ) ~
        "Negative",
      
      str_to_lower(infection) %in%
        c(
          "pf",
          "p. falciparum",
          "p falciparum",
          "plasmodium falciparum"
        ) ~
        "Pf",
      
      str_to_lower(infection) %in%
        c(
          "pv",
          "p. vivax",
          "p vivax",
          "plasmodium vivax"
        ) ~
        "Pv",
      
      str_to_lower(infection) %in%
        c(
          "pm",
          "p. malariae",
          "p malariae",
          "plasmodium malariae"
        ) ~
        "Pm",
      
      str_to_lower(infection) %in%
        c(
          "po",
          "p. ovale",
          "p ovale",
          "plasmodium ovale"
        ) ~
        "Po",
      
      str_to_lower(infection) %in%
        c(
          "mixed",
          "mixte",
          "mixed infection",
          "infection mixte"
        ) ~
        "Mixed",
      
      TRUE ~
        infection
      
    )
    
  )


###############################################################
# 15. VERIFICATION DES MODALITES
###############################################################

cat("\n")
cat("============================================\n")
cat("MODALITES D'INFECTION\n")
cat("============================================\n")

print(
  sort(
    unique(
      data$infection
    )
  )
)


cat("\n")
cat("============================================\n")
cat("NOMBRE D'OBSERVATIONS PAR VISITE\n")
cat("============================================\n")

print(
  table(
    data$visit,
    useNA = "ifany"
  )
)


###############################################################
# 16. CREATION DE LA TABLE LONGITUDINALE
#
# IMPORTANT :
# L'identifiant est code_ind et non code_sample.
###############################################################

longitudinal <- data %>%
  
  select(
    
    code_ind,
    
    code_sample,
    
    visit,
    
    infection,
    
    any_of(
      c(
        "sex",
        "age",
        "health_structure"
      )
    )
    
  ) %>%
  
  distinct()


###############################################################
# 17. VERIFICATION DES DOUBLONS
#
# Un individu doit idéalement avoir une observation
# par visite.
###############################################################

duplicates <- longitudinal %>%
  
  count(
    code_ind,
    visit,
    name = "n"
  ) %>%
  
  filter(
    n > 1
  )


if(nrow(duplicates) > 0){
  
  warning(
    paste0(
      "\nATTENTION : ",
      nrow(duplicates),
      " combinaison(s) code_ind/visit ",
      "apparaissent plusieurs fois.\n",
      "La première valeur sera conservée pour la heatmap."
    )
  )
  
}


###############################################################
# 18. RESOLUTION DES DOUBLONS
#
# Pour la heatmap :
# 1 individu × 1 visite = 1 cellule
###############################################################

heat_long <- longitudinal %>%
  
  group_by(
    code_ind,
    visit
  ) %>%
  
  summarise(
    
    infection = {
      
      values <- unique(
        infection[
          !is.na(infection)
        ]
      )
      
      if(length(values) == 0){
        
        "Missing"
        
      } else if(length(values) == 1){
        
        values[1]
        
      } else {
        
        paste(
          values,
          collapse = " / "
        )
        
      }
      
    },
    
    .groups = "drop"
    
  )


###############################################################
# 19. CREATION DE LA MATRICE
###############################################################

heat_wide <- heat_long %>%
  
  mutate(
    visit =
      as.character(visit)
  ) %>%
  
  pivot_wider(
    
    names_from = visit,
    
    values_from = infection,
    
    values_fill = "Missing"
    
  )


###############################################################
# 20. IDENTIFIANTS EN NOMS DE LIGNES
###############################################################

rownames_heatmap <- heat_wide$code_ind


heat_matrix <- heat_wide %>%
  
  select(
    -code_ind
  )


heat_matrix <- as.matrix(
  heat_matrix
)


rownames(
  heat_matrix
) <- rownames_heatmap


###############################################################
# 21. ORDRE DES COLONNES
###############################################################

available_columns <- intersect(
  
  available_visits,
  
  colnames(heat_matrix)
  
)


heat_matrix <- heat_matrix[
  ,
  available_columns,
  drop = FALSE
]


###############################################################
# 22. ORDRE DES INDIVIDUS
#
# Les individus sont classés selon leur état à l'inclusion.
# Cela facilite la lecture de la figure.
###############################################################

if("C1" %in% colnames(heat_matrix)){
  
  order_vector <- order(
    
    factor(
      heat_matrix[, "C1"],
      levels = c(
        "Negative",
        "Pf",
        "Pv",
        "Pm",
        "Po",
        "Mixed",
        "Positive",
        "Missing"
      )
    ),
    
    na.last = TRUE
    
  )
  
  heat_matrix <- heat_matrix[
    order_vector,
    ,
    drop = FALSE
  ]
  
}


###############################################################
# 23. DETECTION AUTOMATIQUE DES MODALITES
###############################################################

infection_levels <- unique(
  as.vector(
    heat_matrix
  )
)


infection_levels <- infection_levels[
  !is.na(infection_levels)
]


###############################################################
# 24. PALETTE SCIENTIFIQUE
#
# Palette sobre inspirée de palettes utilisées
# dans les publications scientifiques.
###############################################################

base_infection_colors <- c(
  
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
# 25. COULEURS POUR MODALITES NON PREVUES
###############################################################

unknown_levels <- setdiff(
  
  infection_levels,
  
  names(base_infection_colors)
  
)


if(length(unknown_levels) > 0){
  
  additional_colors <- setNames(
    
    grDevices::hcl.colors(
      length(unknown_levels),
      palette = "Dark 3"
    ),
    
    unknown_levels
    
  )
  
  base_infection_colors <- c(
    
    base_infection_colors,
    
    additional_colors
    
  )
  
}


infection_colors <- base_infection_colors[
  infection_levels
]


###############################################################
# 26. PREPARATION DES ANNOTATIONS
###############################################################

annotation_candidates <- c(
  
  "sex",
  
  "age",
  
  "health_structure"
  
)


annotation_columns <- intersect(
  
  annotation_candidates,
  
  names(data)
  
)


###############################################################
# 27. TABLE DES ANNOTATIONS
#
# Une seule ligne par individu.
###############################################################

if(length(annotation_columns) > 0){
  
  annotations <- data %>%
    
    select(
      
      code_ind,
      
      all_of(annotation_columns)
      
    ) %>%
    
    distinct(
      code_ind,
      .keep_all = TRUE
    )
  
} else {
  
  annotations <- tibble(
    code_ind = character()
  )
  
}


###############################################################
# 28. ALIGNEMENT DES ANNOTATIONS
###############################################################

if(nrow(annotations) > 0){
  
  annotations <- annotations[
    match(
      rownames(heat_matrix),
      annotations$code_ind
    ),
    ,
    drop = FALSE
  ]
  
}


###############################################################
# 29. SUPPRESSION DE code_ind
###############################################################

if("code_ind" %in% names(annotations)){
  
  annotations <- annotations %>%
    
    select(
      -code_ind
    )
  
}


###############################################################
# 30. SUPPRESSION DES COLONNES ENTIEREMENT VIDES
###############################################################

if(ncol(annotations) > 0){
  
  annotations <- annotations %>%
    
    select(
      where(
        ~ !all(is.na(.))
      )
    )
  
}


###############################################################
# 31. SUPPRESSION DES COLONNES CONSTANTES
#
# Une annotation avec une seule modalité n'apporte
# aucune information visuelle.
###############################################################

if(ncol(annotations) > 0){
  
  annotations <- annotations %>%
    
    select(
      
      where(
        ~ dplyr::n_distinct(
          .,
          na.rm = TRUE
        ) > 1
      )
      
    )
  
}


###############################################################
# 32. CONVERSION DES VARIABLES TEXTUELLES EN FACTEURS
###############################################################

if(ncol(annotations) > 0){
  
  annotations <- annotations %>%
    
    mutate(
      
      across(
        where(is.character),
        as.factor
      )
      
    )
  
}


###############################################################
# 33. PALETTE DES ANNOTATIONS
###############################################################

annotation_colors <- list()


###############################################################
# 34. FONCTION DE GENERATION DE PALETTE CATEGORIELLE
###############################################################

make_categorical_palette <- function(x){
  
  x <- as.character(x)
  
  x <- x[
    !is.na(x)
  ]
  
  levels_x <- unique(x)
  
  if(length(levels_x) == 0){
    
    return(NULL)
    
  }
  
  colors <- grDevices::hcl.colors(
    
    length(levels_x),
    
    palette = "Dark 3"
    
  )
  
  names(colors) <- levels_x
  
  return(colors)
  
}


###############################################################
# 35. PALETTE SEXE
###############################################################

if("sex" %in% names(annotations)){
  
  annotation_colors$sex <-
    
    make_categorical_palette(
      annotations$sex
    )
  
}


###############################################################
# 36. PALETTE VILLAGE
###############################################################

#if("village" %in% names(annotations)){
  
  #annotation_colors$village <-
    
    #make_categorical_palette(
    #  annotations$village
    #)
  
#}


###############################################################
# 37. PALETTE ZONE
###############################################################

#if("zone" %in% names(annotations)){
  
  #annotation_colors$zone <-
    
   # make_categorical_palette(
     # annotations$zone
    #)
  
#}


###############################################################
# 38. PALETTE STRUCTURE DE SANTE
###############################################################

if("health_structure" %in% names(annotations)){
  
  annotation_colors$health_structure <-
    
    make_categorical_palette(
      annotations$health_structure
    )
  
}


###############################################################
# 39. PALETTE AGE
###############################################################

if("age" %in% names(annotations)){
  
  age_values <- annotations$age
  
  age_values <- age_values[
    is.finite(age_values)
  ]
  
  if(length(age_values) > 1){
    
    age_min <- min(
      age_values,
      na.rm = TRUE
    )
    
    age_max <- max(
      age_values,
      na.rm = TRUE
    )
    
    if(age_min < age_max){
      
      annotation_colors$age <-
        
        circlize::colorRamp2(
          
          c(
            age_min,
            median(
              age_values,
              na.rm = TRUE
            ),
            age_max
          ),
          
          c(
            "#F7FBFF",
            "#6BAED6",
            "#08306B"
          )
          
        )
      
    }
    
  }
  
}


###############################################################
# 40. CONSTRUCTION DES ANNOTATIONS
###############################################################

row_annotation <- NULL


if(ncol(annotations) > 0){
  
  valid_annotation_colors <-
    
    annotation_colors[
      names(annotation_colors) %in%
        names(annotations)
    ]
  
  
  row_annotation <-
    
    rowAnnotation(
      
      df = annotations,
      
      col = valid_annotation_colors,
      
      na_col = "#FFFFFF",
      
      annotation_name_gp = gpar(
        fontsize = 10
      ),
      
      annotation_name_side = "top",
      
      simple_anno_size = unit(
        5,
        "mm"
      )
      
    )
  
}


###############################################################
# 41. PARAMETRES D'AFFICHAGE
###############################################################

n_individuals <- nrow(
  heat_matrix
)

n_visits <- ncol(
  heat_matrix
)


###############################################################
# 42. TAILLE DES CELLULES
###############################################################

cell_height <- ifelse(
  
  n_individuals <= 50,
  
  5,
  
  ifelse(
    n_individuals <= 150,
    3,
    1.5
  )
  
)


cell_width <- ifelse(
  
  n_visits <= 5,
  
  18,
  
  15
  
)


###############################################################
# 43. CREATION DE LA HEATMAP
###############################################################

ht <- Heatmap(
  
  heat_matrix,
  
  name = "Infection",
  
  col = infection_colors,
  
  na_col = "#FFFFFF",
  
  cluster_rows = FALSE,
  
  cluster_columns = FALSE,
  
  show_row_names = FALSE,
  
  show_column_names = TRUE,
  
  rect_gp = gpar(
    col = "white",
    lwd = 0.5
  ),
  
  column_names_gp = gpar(
    
    fontsize = 12,
    
    fontface = "bold"
    
  ),
  
  column_labels = {
    
    labels <- colnames(
      heat_matrix
    )
    
    labels <- ifelse(
      
      labels %in%
        names(visit_labels),
      
      visit_labels[labels],
      
      labels
      
    )
    
    labels
    
  },
  
  column_title = paste0(
    
    "Longitudinal infection status",
    
    "\n",
    
    n_individuals,
    
    " individuals"
    
  ),
  
  column_title_gp = gpar(
    
    fontsize = 16,
    
    fontface = "bold"
    
  ),
  
  column_title_side = "top",
  
  row_title = NULL,
  
  heatmap_legend_param = list(
    
    title = "Infection",
    
    title_gp = gpar(
      
      fontsize = 12,
      
      fontface = "bold"
      
    ),
    
    labels_gp = gpar(
      
      fontsize = 10
      
    ),
    
    grid_height = unit(
      5,
      "mm"
    ),
    
    grid_width = unit(
      5,
      "mm"
    )
    
  )
  
)


###############################################################
# 44. COMBINAISON HEATMAP + ANNOTATION
###############################################################

if(!is.null(row_annotation)){
  
  final_heatmap <-
    
    ht +
    
    row_annotation
  
} else {
  
  final_heatmap <- ht
  
}


###############################################################
# 45. FONCTION DE DESSIN
###############################################################

draw_heatmap <- function(){
  
  draw(
    
    final_heatmap,
    
    heatmap_legend_side = "right",
    
    annotation_legend_side = "right",
    
    merge_legends = FALSE,
    
    padding = unit(
      c(
        10,
        10,
        10,
        10
      ),
      "mm"
    )
    
  )
  
}


###############################################################
# 46. EXPORT PDF
###############################################################

pdf_file <-
  
  "Results/Figures/PDF/Figure_1_Heatmap.pdf"


pdf(
  
  pdf_file,
  
  width = 12,
  
  height = 10,
  
  useDingbats = FALSE
  
)


draw_heatmap()


dev.off()


###############################################################
# 47. EXPORT SVG
###############################################################

svg_file <-
  
  "Results/Figures/SVG/Figure_1_Heatmap.svg"


svglite::svglite(
  
  svg_file,
  
  width = 12,
  
  height = 10
  
)


draw_heatmap()


dev.off()


###############################################################
# 48. EXPORT TIFF 600 DPI
###############################################################

tiff_file <-
  
  "Results/Figures/TIFF/Figure_1_Heatmap.tiff"


tiff(
  
  tiff_file,
  
  width = 12,
  
  height = 10,
  
  units = "in",
  
  res = 600,
  
  compression = "lzw"
  
)


draw_heatmap()


dev.off()


###############################################################
# 49. SAUVEGARDE DE LA MATRICE
###############################################################

heatmap_export <- as.data.frame(
  heat_matrix
)


heatmap_export <- heatmap_export %>%
  
  tibble::rownames_to_column(
    "code_ind"
  )


write_csv(
  
  heatmap_export,
  
  "Results/Tables/Figure_1_Heatmap_matrix.csv"
  
)


###############################################################
# 50. SAUVEGARDE DES MODALITES
###############################################################

write_csv(
  
  tibble(
    
    infection = names(
      infection_colors
    ),
    
    color = unname(
      infection_colors
    )
    
  ),
  
  "Results/Tables/Figure_1_Infection_palette.csv"
  
)