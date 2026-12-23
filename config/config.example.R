# ############################################################
# CONFIGURAÇÃO LOCAL — copiar para config/config.R e ajustar
# config/config.R (contém caminhos locais)
# ############################################################

project_dir <- normalizePath(".")
data_dir    <- file.path(project_dir, "data")
output_dir  <- file.path(project_dir, "output")

# Ficheiros exportados do REDCap (colocar em data/)
source1 <- file.path(data_dir, "CRFDECENTRALIZATIONC_DATA.csv")  # cohort
source2 <- file.path(data_dir, "CRFDECENTRALIZATIONM_DATA.csv")  # main study