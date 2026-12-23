# ############################################################
# 00 — SETUP: pacotes, configuração, direCtórios
# ############################################################

rm(list = ls(all = TRUE))
graphics.off()

suppressPackageStartupMessages({
  library(tidyverse)
  library(readxl)
  library(lubridate)
  library(openxlsx)
  library(conflicted)
})
conflicts_prefer(dplyr::filter())

# Carregar configuração local
config_file <- file.path("config", "config.R")
if (!file.exists(config_file)) {
  stop("Crie config/config.R a partir de config.R")
}
source(config_file)

dir.create(output_dir, showWarnings = FALSE, recursive = TRUE)
setwd(project_dir)

message("Setup concluído. Working directory: ", getwd())