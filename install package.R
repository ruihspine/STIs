install.packages(c("tidyverse", "readxl", "tidyr", 
                   "broom","segmented","ggsci","ggpubr",
                   "rnaturalearth", "rnaturalearthdata", "sf", "mapdata"))


install.packages("BAPC", repos="http://R-Forge.R-project.org")

install.packages("INLA",repos=c(getOption("repos"),INLA="https://inla.r-inla-download.org/R/stable"), dep=TRUE)