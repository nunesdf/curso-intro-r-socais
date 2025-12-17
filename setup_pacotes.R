

##==================setup_minimo===========================================

install.packages("learnr")

#### Lista de pacotes####
# ADICIONADO "viridis" à lista
list.packages <-  c("RColorBrewer", "rstudioapi", "jsonlite", "wk", "magrittr", "TH.data", "estimability",
                    "modeltools", "farver", "fs", "vctrs", "giscoR", "typed", "topicmodels", "janitor",
                    "htmltools", "forcats", "curl", "s2", "KernSmooth", "htmlwidgets", "sandwich",
                    "emmeans", "zoo", "lubridate", "lifecycle", "pkgconfig", "Matrix", "R6", "fastmap",
                    "snakecase", "digest", "colorspace", "patchwork", "maplegend", "gtsummary", "labeling",
                    "timechange", "gdata", "httr", "polyclip", "mgcv", "compiler", "gargle", "proxy", "bit64",
                    "withr", "viridis", "DBI", "ggforce", "Rttf2pt1", "MASS", "base", "rappdirs", "stats",
                    "classInt", "scatterplot3d", "gtools", "flashClust", "tools", "units", "dotenv",
                    "extrafontdb", "FactoMineR", "glue", "graphics", "nlme", "gridtext", "grid",
                    "sf", "cluster", "LDAvis", "generics", "gtable", "countrycode", "tzdb", "class", "tidyr",
                    "data.table", "hms", "xml2", "utf8", "ggrepel", "geobr", "pillar", "stringr", "vroom",
                    "splines", "bigrquery", "dplyr", "ggtext", "mapsf", "tweenr", "lattice", "survival",
                    "bit", "tidyselect", "tm", "knitr", "basedosdados", "gridExtra", "NLP", "stats4", "xfun",
                    "datasets", "factoextra", "DT", "stringi", "evaluate", "codetools", "wordcloud", "extrafont",
                    "tibble", "multcompView", "cli", "arrow", "xtable", "gmodels", "munsell", "Rcpp", "dbplyr",
                    "utils", "coda", "parallel", "leaps", "ggplot2", "readr", "assertthat", "methods", "slam",
                    "ggthemes", "viridisLite", "mvtnorm", "scales", "grDevices", "e1071", "purrr", "crayon",
                    "writexl", "rlang", "multcomp","dplyr", "stringr", "readxl", "ggplot2", "quanteda", "igraph",
                    "ggraph", "stopwords", "tm", "Xplortext", "FactoMineR", "explor","yaml","rsconnect",
                    "reticulate", "spacyr", "stringi", "quanteda.textplots", "RColorBrewer","shiny","learnr",
                    "tidytext", "ggspatial", "rnaturalearthdata","pandoc","readr","dplyr",
                    "readxl","rnaturalearth")

# Identificação dos pacotes não instalados
new.packages <- list.packages[!(list.packages %in% installed.packages()[,"Package"])]

#instalação dos pacotes ausentes
if(length(new.packages)) install.packages(new.packages)
