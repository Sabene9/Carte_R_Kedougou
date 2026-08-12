###############################################################
# PROJECT : Longitudinal malaria analysis
# FILE    : 01_Import_Cleaning.R
# AUTHOR  : Sabene
# PURPOSE : Importation, nettoyage et préparation des données
###############################################################

##############################
# 1. PACKAGES
##############################

packages <- c(
  "tidyverse",
  "readr",
  "janitor",
  "lubridate",
  "forcats",
  "stringr",
  "scales",
  "ggplot2",
  "svglite",
  "ragg",
  "patchwork",
  "cowplot",
  "ggthemes",
  "viridis",
  "RColorBrewer",
  "ComplexHeatmap",
  "circlize",
  "ggalluvial",
  "ComplexUpset",
  "sf",
  "ggspatial",
  "here"
)

installed <- packages %in% rownames(installed.packages())

if(any(!installed)){
  install.packages(packages[!installed])
}

invisible(lapply(packages, library,
                 character.only = TRUE))

###############################################################
# 2. CREATION DES DOSSIERS
###############################################################

dir.create("Results",showWarnings=FALSE)

dir.create("Results/Figures",showWarnings=FALSE)

dir.create("Results/Figures/PDF",showWarnings=FALSE)

dir.create("Results/Figures/SVG",showWarnings=FALSE)

dir.create("Results/Figures/TIFF",showWarnings=FALSE)

dir.create("Results/Tables",showWarnings=FALSE)

dir.create("Results/CleanData",showWarnings=FALSE)

dir.create("Results/Logs",showWarnings=FALSE)


###############################################################
# 3. IMPORTATION
###############################################################

data <- read_csv(
  "Book1.csv",
  show_col_types = FALSE,
  na = c("", "NA", ".", "-", "NULL")
)

###############################################################
# 4. NETTOYAGE DES NOMS DE COLONNES
###############################################################

data <- data %>%
  clean_names()


###############################################################
# 5. COLONNES OBLIGATOIRES
###############################################################

required <- c(
  "code_sample",
  "collection",
  "type_infection",
  "q_pcr_result"
)

missing <- setdiff(required,names(data))

if(length(missing)>0){
  
  stop(
    paste(
      "Colonnes manquantes :",
      paste(missing,collapse=", ")
    )
  )
  
}

###############################################################
# 6. APERCU
###############################################################

cat("\n")

cat("---------------------------------\n")

cat("Nombre de lignes :",nrow(data),"\n")

cat("Nombre de colonnes :",ncol(data),"\n")

cat("---------------------------------\n")

glimpse(data)

###############################################################
# 7. DOUBLONS
###############################################################

data <- data %>%
  distinct()

###############################################################
# 8. TRIM
###############################################################

data <- data %>%
  mutate(across(where(is.character),
                str_trim))

###############################################################
# 9. MAJUSCULES/MINUSCULES
###############################################################

data <- data %>%
  mutate(
    
    type_infection=str_to_title(type_infection),
    
    qpcr_result=str_to_title(q_pcr_result),
    
    collection=str_to_title(collection)
    
  )


###############################################################
# 10. ORDRE DES COLLECTIONS
###############################################################

###############################################################
# Reconstruction des visites
###############################################################

data <- data %>%
  mutate(
    visit = stringr::str_extract(code_sample, "^C[0-9]+")
  )

visit_labels <- c(
  C1 = "Inclusion",
  C2 = "Visit_2",
  C3 = "Visit_3",
  C4 = "Visit_4",
  C5 = "Visit_5"
)

data <- data %>%
  mutate(
    collection = recode(visit, !!!visit_labels)
  )

data$collection <- factor(
  data$collection,
  levels = visit_labels,
  ordered = TRUE
)
###############################################################
# 11. ESPECES
###############################################################

species <- c("pf","pv","pm","po")

for(i in species){
  
  if(i %in% names(data)){
    
    data[[i]] <- factor(
      
      data[[i]],
      
      levels=c(0,1),
      
      labels=c("Absent","Present")
      
    )
    
  }
  
}

###############################################################
# 12. QPCR
###############################################################

data$qpcr_result <- factor(
  
  data$q_pcr_result,
  
  levels=c(
    
    "Negative",
    
    "Positive"
    
  )
  
)

###############################################################
# 13. TYPE D'INFECTION
###############################################################

###############################################################
# Infection
###############################################################

data <- data %>%
  mutate(
    infection = case_when(
      
      q_pcr_result == 0 ~ "Negative",
      
      is.na(type_infection) &
        q_pcr_result == 1 ~ "Positive",
      
      TRUE ~ type_infection
      
    )
  )

data$infection <- factor(data$infection)

###############################################################
# 14. DONNEES NETTOYEES
###############################################################

write_csv(
  
  data,
  
  "Results/CleanData/Book1_clean.csv"
  
)

###############################################################
# 15. PALETTE PUBLICATION
###############################################################

infection_palette <- c(
  
  "Negative"="#BDBDBD",
  
  "Pf"="#0072B2",
  
  "Pv"="#009E73",
  
  "Pm"="#CC79A7",
  
  "Po"="#E69F00",
  
  "Mixed"="#D55E00"
  
)


###############################################################
# 16. THEME PUBLICATION
###############################################################

theme_publication <- function(){

theme_classic(base_size = 14)+

theme(

plot.title=
element_text(
size=18,
face="bold",
hjust=.5
),

plot.subtitle=
element_text(
size=13
),

axis.title=
element_text(
face="bold",
size=14
),

axis.text=
element_text(
size=12,
colour="black"
),

legend.title=
element_text(
face="bold",
size=13
),

legend.text=
element_text(
size=12
),

strip.background=
element_rect(
fill="grey90",
colour=NA
),

strip.text=
element_text(
face="bold"
)

)

}

###############################################################
# 17. EXPORT
###############################################################

export_figure <- function(
    plot,
    name,
    width=8,
    height=6){
  
  ggsave(
    
    paste0("Results/Figures/PDF/",name,".pdf"),
    
    plot,
    
    width=width,
    
    height=height
    
  )
  
  ggsave(
    
    paste0("Results/Figures/SVG/",name,".svg"),
    
    plot,
    
    width=width,
    
    height=height,
    
    device=svglite::svglite
    
  )
  
  ggsave(
    
    paste0("Results/Figures/TIFF/",name,".tiff"),
    
    plot,
    
    width=width,
    
    height=height,
    
    dpi=600,
    
    compression="lzw"
    
  )
  
}
