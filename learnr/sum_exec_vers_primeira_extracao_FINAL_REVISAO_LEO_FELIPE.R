##gráficos e tabelas produto CFP##

#estabelecer diretório

setwd()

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
                    "ggraph", "stopwords", "tm", "Xplortext", "FactoMineR", "explor",
                    "reticulate", "spacyr", "stringi", "quanteda.textplots", "RColorBrewer",
                    "tidytext", "ggspatial", "rnaturalearthdata", "rnaturalearth")

# Identificação dos pacotes não instalados
new.packages <- list.packages[!(list.packages %in% installed.packages()[,"Package"])]

#instalação dos pacotes ausentes
if(length(new.packages)) install.packages(new.packages)



#Carregar bibliotecas
library(readr)      # Importar importação de arquivos de texto (como CSV, TSV)
library(dplyr)      # Manipulação de dados manipulação de dados: filter(), select(), mutate(), summarize() e arrange()
library(stringr)    # Manipulação de caracteres(strings), como extração, substituição e formatação
library(ggplot2)    # Funcionalidades diversas para Gráficos
library(ggthemes)    # Temas ggplot
library(scales)     # escalas para mapas
library(geobr)      # para mapas com coordenadas (não roda no sedap)
library(ggrepel)    # Evita sobreposição de texto em gráficos
library(FactoMineR) # Análise geométrica de dados (ACP, ACM)
library(factoextra) # Visualização de resultados do FactoMineR
library(forcats)    # Manipulação de variáveis tipo "factor"
library(knitr)      # Representação amigável de tabelas no console
library(tibble)     # estruturação de dataframes
library(tidyr)      # Organização primária e limpeza de dados
library(lubridate)  # manipulação de datas e horas
library(gmodels)    # Ferramentas para tabelas de contingência
library(extrafont)  # Fontes do Windows para gráficos
library(stats)      # Funções diversas
library(gtsummary)  #Estilos de tabelas para publicação
library(janitor)    # visualização de tabelas no console
library(vroom)      #Lidar com grandes datasets com importação controlada
library(arrow)      #trabalhar com datasets em formato parquet
library(magrittr)  #ceci n'est pas une pipe
library(sf)       #criação de objetos simple features para mapas
# library(geobr) # Removido duplicado
library(patchwork)# para inset_element
library(rnaturalearth)# shape mundo (para inset)
library(rnaturalearthdata)# shape mundo (para inset),  https://CRAN.R-project.org/package=rnaturalearthdata
library(ggspatial)# escala e norte
library(RColorBrewer) # ADICIONADO (estava na sua lista)
library(viridis) # ADICIONADO (novo)
library(svglite) #ADCIONADO (salvar figuras em formato vetorizáveis)
library(grDevices) #ADICIONADO (salvar objetos em PDF)


#-----------------------------------------------------------------------#
# Função para salvar gráficos com dimensões personalizadas
#-----------------------------------------------------------------------#

salvar_grafico <- function(plot_object,
                           file_name,
                           plot_type,
                           path = "graficos_output",
                           formats = c("svg", "png", "pdf"),
                           dpi = 500) {

  # Cria o diretório de saída se ele não existir
  if (!dir.exists(path)) {
    dir.create(path, recursive = TRUE)
  }

  # --- Identificação do tipo de gráfico para definir as dimensões ---
  # Unidade de medida: polegadas ("in"), que é ótima para publicações (DPI = 300)

  dimensions <- dplyr::case_when(
    # Gráficos de linha/ponto com facetas (largos)
    plot_type == "padrao_facetado" ~ list(width = 12, height = 8),
    # Mapas únicos (geralmente mais quadrados)
    plot_type == "mapa_unico" ~ list(width = 8, height = 8.5),
    plot_type == "padrao_unico_emp" ~ list(width = 10, height = 6.5),
    # Mapas com facetas (precisam de mais espaço)
    plot_type == "mapa_facetado" ~ list(width = 12, height = 10),
    # Boxplots (geralmente mais altos)
    plot_type == "boxplot" ~ list(width = 11, height = 8),
    # Gráficos combinados na horizontal (bem largos)
    plot_type == "combinado_horizontal" ~ list(width = 20, height = 8),
    # Gráfico de dispersão com facetas
    plot_type == "dispersao_facetado" ~ list(width = 12, height = 9),
    plot_type == "facetado_largo" ~ list(width = 17, height = 8), # <-- Largura aumentada
    # Dimensões padrão para qualquer outro tipo não especificado
    TRUE                          ~ list(width = 9, height = 6.5)
  )

#criação de objeto altura e largura para simplificar função (modificação)
width <- dimensions$width
height <- dimensions$height

# normaliza formatos pedidos (modificação)
valid_fmt <- c("png", "svg", "pdf")
formats <- match.arg(tolower(formats), choices = valid_fmt, several.ok = TRUE)


# mensagem para confirmar salvamento em cada formato (modificação)
for (fmt in formats) {
  out_file <- file.path(path, paste0(file_name, ".", fmt))
  message(sprintf("Salvando '%s' (%s) [L=%g in, A=%g in] ...", out_file, plot_type, width, height))

# escolhe device apropriado (modificação)
dev <- switch(fmt,
              png = "png",
              svg = "svg",# precisa do pacote svglite (adicionado na lista de bibliotecas)
              pdf = "pdf")

ggplot2::ggsave(filename = out_file,
                plot = plot_object,
                device = dev,
                width  = width,
                height = height,
                units = "in",
                dpi = 500,
                bg = "white")}
invisible(TRUE)
}

# --- Objeto de tema padrão para consistência ---

tema_padrao <- theme_minimal(base_size = 12) +
  theme(plot.title = element_text(face = "bold", hjust = 0.5),
        axis.title = element_text(face= "plain"),
        plot.subtitle = element_text(size = 10, face = "italic", hjust = 0.5),
        strip.text = element_text(face = "bold", size = 11), # Títulos das facetas
        legend.title = element_text(face = "bold"))


# --- INÍCIO DO NOVO BLOCO: PADRÃO GLOBAL DE CORES VIRIDIS ---

# 1. Criamos funções que retornam a sua escala viridis desejada
#    (Note que o 'name' foi removido para que a legenda seja automática)

padrao_fill_viridis <- function(...) {
  ggplot2::scale_fill_viridis_d(option = "viridis",
                                begin = 0,
                                end = 1.0,
                                direction = -1,
                                alpha = 0.8,
                                ...  # O "..." permite passar outros argumentos (como o título da legenda)
  )
}

padrao_color_viridis <- function(...) {
  ggplot2::scale_color_viridis_d(option = "viridis",
                                 begin = 0,
                                 end = 1.0,
                                 direction = -1,
                                 alpha = 0.8,
                                 ...
  )
}

# 2. Definimos essas funções como o padrão global do ggplot2
options(ggplot2.discrete.fill = padrao_fill_viridis,
        ggplot2.discrete.colour = padrao_color_viridis)

# --- FIM DO NOVO BLOCO ---


####carregar datasets####

####carregar datasets####

#docente
mock_docente_final <- readRDS("C:/censup_novo_demo/censup_demo/mock_docente_final.rds")
#censup_rais
mock_censup_rais <- readRDS("C:/censup_novo_demo/censup_demo/mock_censup_rais.rds")
#censup_rais_enade
mock_enade_censup_rais <- readRDS("C:/censup_novo_demo/censup_demo/mock_enade_censup_rais.rds")
#censup_curso
mock_sup_curso <- readRDS("C:/censup_novo_demo/censup_demo/mock_sup_curso.rds")

tibble::glimpse(mock_sup_curso)


####Bloco I – aspectos quantitativos e qualitativos das instituições formadoras e de seus cursos Dinâmica de oferta####


#Figura 1 - evolução no número de cursos e turmas por ano de criação e categoria administrativa da IES
str(mock_sup_curso)

glimpse(mock_)
#remover NA e converter coluna ano para numerico
mock_sup_curso <- mock_sup_curso %>% tidyr::drop_na(tp_categoria_administrativa, ano_criacao)
mock_sup_curso <- mock_sup_curso  %>% dplyr::mutate(ano_criacao = as.numeric(ano_criacao))
colSums(is.na(mock_sup_curso))

#converter para numérico
tibble::glimpse(mock_sup_curso)
mock_sup_curso <- mock_sup_curso %>%
  dplyr::mutate(across(in_integral:in_noturno, as.numeric))

#somar colunas para determinar número de turmas por curso
mock_sup_curso <- mock_sup_curso %>%
  dplyr::mutate(num_turmas_curso = rowSums(select(.,in_integral:in_noturno),
                                           na.rm = TRUE))


#combinar categorias administrativas
mock_sup_curso <- mock_sup_curso %>%
  dplyr::mutate(tp_categoria_administrativa_2 =
                  ifelse(tp_categoria_administrativa %in% c(2,3),2,#pública(outras)
                         tp_categoria_administrativa))

mock_sup_curso <- mock_sup_curso %>%
  dplyr::mutate(tp_categoria_administrativa_2 =
                  ifelse(tp_categoria_administrativa_2 == 7,4,#especial -> privadas sem fins
                         tp_categoria_administrativa_2))

#estabelecer fatores para mapeamento do gráfico
mock_sup_curso %>% count(tp_categoria_administrativa_2, sort = TRUE) %>%
  dplyr::mutate(percentual = n / sum(n) * 100,
                n_acumulado = cumsum(n),
                pct_acumulado = cumsum(percentual))

#fator para categoria administrativa
mock_sup_curso <- mock_sup_curso %>%
  dplyr::mutate(tp_categoria_administrativa_fct = factor(tp_categoria_administrativa_2,
                                                         levels = c(2,1,5,4),
                                                         labels = c("Públicas(outras)",
                                                                    "Pública Federal",
                                                                    "Privada com fins lucrativos",
                                                                    "Privada sem fins lucrativos")))

#gerar dataframe do acumulado de cursos
df_acumulado <- mock_sup_curso %>%
  dplyr::group_by(ano_criacao, tp_categoria_administrativa_fct) %>% #agrupar por categoria e ano
  dplyr::summarise(num_turmas = sum(num_turmas_curso),
                   num_cursos = n(), .groups = 'drop') %>% #contar numero de cursos pelo numero de casos
  dplyr::arrange(tp_categoria_administrativa_fct) %>% #organizar por categoria
  dplyr::group_by(tp_categoria_administrativa_fct) %>% #agrupar por categoria
  dplyr::mutate(turmas_acumulado = cumsum(num_turmas),
                cursos_acumulados = cumsum(num_cursos)) %>%  # criar coluna de acumulados pelo agrupamento tp_categoria_administrativa
  ungroup()

#pivotar
df_long_acumulado <- df_acumulado %>%
  pivot_longer(cols = c(cursos_acumulados, turmas_acumulado),
               names_to = "tipo", values_to = "n_acumulado")


#verificar NA's para não da erro no mapeamento do gráfico
glimpse(df_long_acumulado)
colSums(is.na(df_long_acumulado))
df_long_acumulado <- df_long_acumulado %>%
  dplyr::mutate(ano_criacao = as.integer(ano_criacao))

#ordenar fatores
df_long_acumulado <- df_long_acumulado %>%
  dplyr::mutate(tipo =
                  factor(x = tipo,
                         levels = c("turmas_acumulado", "cursos_acumulados"), # ordem desejada
                         labels = c("Turmas acumuladas", "Cursos acumulados")))# rótulos mostrados


#gráfico
grafico_acum_turmas <- df_long_acumulado %>%
  ggplot2::ggplot(aes(x = ano_criacao, y = n_acumulado,
                      color = tipo)) +
  ggplot2::guides(color = "none", linetype = "none") +
  ggplot2::geom_point(size = 2.2, shape = 18, alpha = 0.9) +
  ggplot2::geom_line(linewidth = 1) +
  # facet grid: linhas = categoria adm., colunas = tipo
  ggplot2::facet_grid(rows = vars(tipo),
                      cols  = vars(tp_categoria_administrativa_fct),
                      scales = "fixed", as.table = FALSE, shrink = FALSE,
                      switch = "both")+
  ggplot2::scale_x_continuous(breaks = seq(1960L, 2024L, by = 5L)) +
  scale_y_continuous( breaks = seq(0L, 700L, by = 100L),
                      labels = scales::label_number(accuracy = 1)) +
  ggplot2::labs(x = "Ano do censo",
                y = "Acumulado (turmas e cursos)",
                caption = "Fonte: microdados do Censo da Educação Superior | Elaboração: Evakub") +
   tema_padrao +
  ggplot2::scale_color_viridis_d(option = "viridis", begin = 0, end = 1, direction = -1, alpha = 0.8,
                        name = "Tipo",
                        labels = c("cursos_acumulados" = "Cursos acumulados",
                                   "turmas_acumulado" = "Turmas acumuladas")) +
  ggplot2::theme(legend.position = "bottom",
                 legend.justification = "center",
                 axis.text.x = element_text(size = 7),
                 panel.spacing = unit(1, "lines"),
                 panel.widths = unit(15, "in"), #ajuste do espaçamento dos paineis
                 panel.heights = unit(7, "in"),
                 panel.spacing.y =  unit(0.5, "in")) #ajuste específico para y



salvar_grafico(grafico_acum_turmas, "fig_I_01_acumulado_turmas_cursos", "facetado_largo")

#gráfico com wrap para número de cursos por periodo por ano de autorização
#gerar dataframe do acumulado de cursos
df_acumulado_cursos <- mock_sup_curso %>%
  dplyr::group_by(tp_categoria_administrativa_fct, ano_criacao) %>% #agrupar por categoria e ano
  dplyr::summarise(num_Cursos = n(), .groups = 'drop') %>% #contar numero de cursos pelo numero de casos
  dplyr::arrange(tp_categoria_administrativa_fct, ano_criacao) %>% #organizar por categoria -> ano
  dplyr::group_by(tp_categoria_administrativa_fct) %>% #agrupar por categoria
  dplyr::mutate(cursos_acumulados = cumsum(num_Cursos)) %>%  # criar coluna de acumulados pelo agrupamento tp_categoria_administrativa
  ungroup()

glimpse(df_acumulado_cursos)


#Figura 3 - mapa do número de cursos por unidade da federação e categoria administrativa
#criar coluna co_uf
mock_sup_curso <- mock_sup_curso %>%
  dplyr::mutate(co_uf_curso = (trunc(co_municipio/100000))) #separa os dois primeiros digitos(co_uf)

#gerar dataframe do acumulado de cursos por municipio
df_acumulado_mapa_mun <- mock_sup_curso %>%
  dplyr::group_by(co_municipio) %>% #agrupar por categoria e ano
  dplyr::summarise(num_cursos = n(), .groups = 'drop',
                   num_turmas = sum(num_turmas_curso)) %>%
  ungroup()


#gerar dataframe do acumulado de cursos por co_uf
df_acumulado_mapa_uf <- mock_sup_curso %>%
  dplyr::group_by(co_uf_curso) %>% #agrupar por categoria e ano
  dplyr::summarise(num_cursos = n(), .groups = 'drop',
                   num_turmas = sum(num_turmas_curso)) %>%
  ungroup()


#tabela SIDRA com população por UF com ensino médio completo para eventuais cálculos de razão
#Tabela_10061 <- read_excel("Tabela 10061 (2).xlsx",
                           #col_names = c("Cód" = "cod_uf",
                                         #"Unidade da Federação" = "uf_nome",
                                         #"Total" = "pop_total_uf",
                                         #"Médio completo e superior incompleto" = "total_em_sup_inc"),
                           #col_types = c("cod_uf" = "numeric",
                                         #"uf_nome" = "text",
                                         #"pop_total_uf" = "numeric",
                                         #"total_em_sup_inc"= "numeric"),
                           #skip = 1)
#glimpse(Tabela_10061)
#warnings(Tabela_10061)


# Dados de coordenadas espaciais a nível de UF
coordenadas_uf <- geobr::read_state(year = 2020, showProgress = FALSE) #pode não funcionar se tiver usando rede pública
coordenadas_mun <- geobr::read_municipality(year = 2020,showProgress = FALSE)

#fazer o join para mapa com pontos de superfície dos municipios
mapa_tbl_mun <- df_acumulado_mapa_mun %>%
  dplyr::left_join(coordenadas_mun, by = c("co_municipio" = "code_muni"),
                   copy = FALSE)

#fazer o join para mapa de bolha dos estados
mapa_tbl_uf <- df_acumulado_mapa_uf %>%
  dplyr::left_join(coordenadas_uf, by = c("co_uf_curso" = "code_state"),
                   copy = FALSE)

#converter para sf
mapa_tbl_mun <- sf::st_as_sf(mapa_tbl_mun)
mapa_tbl_uf <- sf::st_as_sf(mapa_tbl_uf)
#estabelecer geometria para plotagem
sf::st_geometry(mapa_tbl_mun)
sf::st_geometry(mapa_tbl_uf)
#checar
class(mapa_tbl_mun)
#checar
class(mapa_tbl_uf)

#criar north_arrow
seta_n <-  ggspatial::north_arrow_orienteering(line_width = 1,
                                             line_col = "black",
                                             fill = c("white", "black"),
                                             text_col = "black",
                                             text_family = "sans",
                                             text_face = NULL,
                                             text_size = 10,
                                             text_angle = 0)




#fazer o join para mapa de bolha dos estados
#mapa_tbl_uf <- mapa_tbl_uf %>%
  #dplyr::left_join(Tabela_10061, by = c("co_uf_curso" = "cod_uf"),
                   #copy = FALSE)


#mapa_tbl_uf <- mapa_tbl_uf %>%
  #dplyr::mutate(razao_pop_curso = total_em_sup_inc/num_cursos,
                #razao_pop_curso_lbl = number(razao_pop_curso, big.mark = ".", decimal.mark = ",", accuracy = 1),
                #razao_pop_curso_txt = paste("1/", razao_pop_curso_lbl),
                #razao_pop_turma = total_em_sup_inc/num_turmas,
                #razao_pop_turma_lbl = number(razao_pop_turma, big.mark = ".", decimal.mark = ",", accuracy = 1),
                #razao_pop_turma_txt = paste("1/", razao_pop_turma_lbl))
#carregar shape com contorno do brazil para garantir contorno do mapa em todas as facetas
br <- geobr::read_country(year = 2020)

#estabelecer pontos de superfície para mapeamento dos municipios
muni_pts <- mapa_tbl_mun %>% sf::st_point_on_surface()
ibrary(lubridate)
# ordens: dia (%d), mês abreviado inglês (%b), ano 2 dígitos (%y), depois hora:min:seg
# Observação: como é %y (2 dígitos), lubridate também faz suposição de século.
parse_year <- function(x) {
  dt <- parse_date_time(x, orders = "d%b%y:H!M!S", locale = "C") # 'C' usa meses em inglês
  year(dt)
}

parse_year(stamps)


#Mapa com pontos pontos de superficie para municipios (ignorar mensagem de salvamento)
mapa_superficie_cursos <- ggplot() +
  ggspatial::geom_sf(data = coordenadas_uf, fill = alpha("grey30", 0.1)) +
  ggspatial::geom_sf(data = muni_pts, shape = 16, size = 3,
                     fill = "red", color = "red", alpha = 0.7, stroke = 0.2) + # Cor hard-coded mantida
  #rótulo com código IBGE
  geom_sf_text(data = mapa_tbl_mun, aes(label = num_turmas),
               size = 3.5, family = "sans", check_overlap = TRUE) +
  ggspatial::annotation_north_arrow(location = "tr",#top-right
                                    style = seta_n,
                                    height = unit(0.9, "cm"),
                                    width = unit(0.9, "cm"),
                                    pad_x = unit(3.5, "cm"),
                                    pad_y = unit(1.8, "cm")) +
  coord_sf() +
  ggplot2::labs(title = "Distribuição geográfica dos cursos de psicologia",
                subtitle = "contagem por município | alguns municípios sem plotagem para evitar sobreposição",
                caption = "Fonte: microdados do Censo da Educação Superior | Elaboração: Evakub") +
  tema_padrao +
  ggplot2::theme(legend.position = c(0.2, 0.2),
                 axis.text.y = element_blank(),
                 axis.text.x = element_blank(),
                 axis.title = element_blank(),
                 panel.grid = element_blank())


salvar_grafico(mapa_superficie_cursos, "fig_I_03a_mapa_superficie_cursos", "mapa_unico")





# 5. Mapa de proporção com número de cursos sem legenda
mapa_tbl_uf_com_coords <- mapa_tbl_uf %>%
  dplyr::mutate(  # 1. Cria uma nova coluna com a geometria do centroide
    geometry_centroid = sf::st_centroid(geom),
    # 2. Extrai a coordenada X do centroide
    X = sf::st_coordinates(geometry_centroid)[, 1],
    # 3. Extrai a coordenada Y do centroide
    Y = sf::st_coordinates(geometry_centroid)[, 2])



glimpse(mapa_tbl_uf_com_coords)
# ATENÇÃO: Começa usando o NOVO dataframe 'mapa_tbl_uf_com_coords'
mapa_prop_num_cursos <- mapa_tbl_uf_com_coords %>% ggplot() +

  # Camada 1: O fundo do mapa (polígonos dos estados)
  # Usamos a geometria original (polígonos)
  ggspatial::geom_sf(fill = "grey92", color = alpha("grey20", 0.8),
                     inherit.aes = FALSE) +

  # Camada 2: As BOLHAS (usando a nova geometria de centroide)
  ggplot2::geom_sf(
    data = mapa_tbl_uf_com_coords,
    aes(geometry = geometry_centroid, size = num_cursos), # <-- MUITO IMPORTANTE
    shape = 21,
    fill = alpha("cyan", 0.2), # Cor hard-coded mantida
    color = "grey20",
    show.legend = FALSE,
    inherit.aes = FALSE ) +
    # Camada 3: Os RÓTULOS (usando ggrepel com as colunas X e Y)
  ggrepel::geom_text_repel(data = mapa_tbl_uf_com_coords,
                           aes(x = X, y = Y, label = num_cursos), # <-- A MUDANÇA PRINCIPAL
                           size = 3.5,
                           family = "sans",
                           force = 0.5, # Força para "empurrar" o rótulo
                           nudge_y = 0.4,# Um empurrão inicial para cima
                           bg.color = "white",# Cria o "halo" branco
                           bg.r = unit(0.1, "lines"), # Tamanho do "halo"
    inherit.aes = FALSE) +
    # O resto do seu código (escalas, seta norte, rótulos, tema)
  ggplot2::scale_size(range = c(1, 20),
                      breaks = scales::breaks_width(30, offset = 50),
                      labels = scales::label_comma(big.mark = ".",
                                                   decimal.mark = ",")) +
  ggspatial::annotation_north_arrow(location = "tr",
                                    style = seta_n,
                                    height = unit(0.9, "cm"),
                                    width = unit(0.9, "cm"),
                                    pad_x = unit(3.5, "cm"),
                                    pad_y = unit(1.8, "cm")) +
  ggplot2::labs(title = "Distribuição geográfica dos cursos de psicologia",
                subtitle = "contagem por UF | tamanho das bolhas representação proporção (SP maior RR menor)",
                caption = "Fonte: microdados do Censo da Educação Superior | Elaboração: Evakub") +
  tema_padrao +
  ggplot2::theme(legend.position = c(0.2, 0.2),
                 axis.text.y = element_blank(),
                 axis.text.x = element_blank(),
                 axis.title = element_blank(),
                 panel.grid = element_blank())

salvar_grafico(mapa_prop_num_cursos, "fig_I_03a_mapa_num_cursos", "mapa_unico")


#Figura 4 - mapa do número de turmas por unidade da federação
#mapa facetado (turmas~cursos)
#gerar dataframe do acumulado de cursos e turmas
df_acumulado_turmas_cursos <- mock_sup_curso %>%
  dplyr::group_by(co_uf_curso) %>% #agrupar p
  dplyr::summarise(num_turmas = sum(num_turmas_curso),
                   num_cursos = n(),.groups = 'drop')

#pivotar
mapa_turmas_cursos <- df_acumulado_turmas_cursos %>%
  select(co_uf_curso, num_cursos, num_turmas) %>%
  tidyr::pivot_longer(cols = c(num_cursos, num_turmas),
                      names_to = "tipo", values_to = "n")


#fazer o join para mapa de bolha dos estados
mapa_tbl_turmas_cursos <- mapa_turmas_cursos %>%
  dplyr::left_join(coordenadas_uf, by = c("co_uf_curso" = "code_state"),
                   copy = FALSE)

#converter para sf
mapa_tbl_turmas_cursos <- sf::st_as_sf(mapa_tbl_turmas_cursos)
#estabelecer geometria para plotagem
sf::st_geometry(mapa_tbl_turmas_cursos)
#checar
class(mapa_tbl_turmas_cursos)
glimpse(mapa_tbl_turmas_cursos)

#Preparação coordenadas
mapa_tbl_turmas_cursos_com_coords <- mapa_tbl_turmas_cursos %>%
  dplyr::mutate(geometry_centroid = sf::st_centroid(geom),
                X = sf::st_coordinates(geometry_centroid)[, 1],
                Y = sf::st_coordinates(geometry_centroid)[, 2])

# Define o objeto do gráfico e inicia o ggplot
mapafaceta_prop_num_cursos_turmas <- mapa_tbl_turmas_cursos_com_coords %>%
  ggplot() +
  # Camada 1: O fundo do mapa (polígonos dos estados)
  # Usa a geometria original 'geom'
  ggplot2::geom_sf(aes(geometry = geom), # Especifica a geometria original
                   fill = "grey30",
                   alpha =0.1,
                   color = "grey30",
                   show.legend = FALSE, inherit.aes = FALSE) + # Adicionado para segurança
  # Camada 2: As BOLHAS (APENAS UMA CAMADA)
  # Usa a nova 'geometry_centroid' e a coluna 'n'
  ggplot2::geom_sf( data = mapa_tbl_turmas_cursos_com_coords,
                    aes(geometry = geometry_centroid, size = n), # Usa o centroide
                    shape = 21,
                    fill = "cyan", # Cor hard-coded mantida
                    alpha = 0.2,
                    color = "grey20",
                    show.legend = FALSE,inherit.aes = FALSE) +
  # Camada 3: Os RÓTULOS (usando ggrepel com X e Y)
  ggrepel::geom_text_repel(data = mapa_tbl_turmas_cursos_com_coords,
                           aes(x = X, y = Y, label = n), # Usa X e Y
                           size = 3.5,
                           family = "sans",
                           force = 0.5,
                           bg.color = "white",
                           bg.r = unit(0.1, "lines"),inherit.aes = FALSE) +
  # O 'facet_wrap' divide o mapa em "num_cursos" e "num_turmas"
  ggplot2::facet_wrap(~tipo, scales = "fixed",
                      labeller = as_labeller(c("num_cursos" = "Número de Cursos",
                                               "num_turmas" = "Número de Turmas"))) +
  # Escalas de tamanho – serão combinadas se não usar `guides()` corretamente
  ggplot2::scale_size(name = "Proporção", range = c(1, 23),
                      breaks = scales::breaks_width(60, offset = 40),
                      labels = scales::label_comma(big.mark = ".", decimal.mark = ",")) +
  #anotação de seta de direção norte
  ggspatial::annotation_north_arrow(location = "tr",#top-left
                                    style = seta_n,
                                    height = unit(0.9, "cm"),
                                    width = unit(0.9, "cm"),
                                    pad_x = unit(2, "cm"),
                                    pad_y = unit(0.01, "cm")) +
  ggplot2::labs(size = "Tamanho proporcional (cursos e turmas)",
                title = "Distribuição geográfica dos cursos e turmas de Psicologia",
                subtitle = "Diferença entre as bolhas no segundo mapa representa diferença cursos/turmas",
                caption = "Fonte: microdados do Censo da Educação Superior | Elaboração: Evakub") +
  tema_padrao +
  ggplot2::theme(legend.position = c(0.05, 0.3), # Posição: 18% da esquerda, 40% de baixo
                  legend.justification = c("left", "center"), # "Âncora" da legenda
                  legend.key.size = unit(0.8, "cm"),
                  axis.text.y = element_blank(),
                  axis.text.x = element_blank(),
                  axis.title = element_blank(),
                  panel.grid = element_blank(),
                  legend.title.position = "top")

salvar_grafico(mapafaceta_prop_num_cursos_turmas, "fig_I_04b_mapa_facetado_cursos_turmas", "mapa_facetado")


#Figura 5 - mapa facetado (turmas~cursos) do número de turmas por unidade da federação e categoria administrativa

# 1. Gerar o dataframe base (agrupado por UF e Categoria ADM)
# (Este era o bloco que estava perdido na "Figura 5b")
df_acumulado_mapa_adm <- mock_sup_curso %>%
  dplyr::group_by(co_uf_curso, tp_categoria_administrativa_fct) %>%
  dplyr::summarise(num_cursos = n(), .groups = 'drop',
                   num_turmas = sum(num_turmas_curso)) %>%
  ungroup()

# 2. Fazer o join com as coordenadas
mapa_tbl_adm <- df_acumulado_mapa_adm %>%
  dplyr::left_join(coordenadas_uf, by = c("co_uf_curso" = "code_state"),
                   copy = FALSE)

# 3. Converter para sf
mapa_tbl_adm <- sf::st_as_sf(mapa_tbl_adm)

# 4. Preparar coordenadas X e Y para ggrepel (usando 'geom')
mapa_tbl_adm_com_coords <- mapa_tbl_adm %>%
  dplyr::mutate(geometry_centroid = sf::st_centroid(geom),
                X = sf::st_coordinates(geometry_centroid)[, 1],
                Y = sf::st_coordinates(geometry_centroid)[, 2])


# 5a Mapa de proporção do número de turmas com shape por estados com contagem
# ATENÇÃO: Começa com 'br' e usa o NOVO 'mapa_tbl_adm_com_coords'
mapa_facetado_turmas_adm <- br %>% ggplot() +
  # Camada 1: Fundo branco do Brasil
  ggspatial::geom_sf(fill = "white", color = "grey20", alpha = 0.8) +
# Camada 2: Fundo cinza claro dos estados (para preencher as facetas)
  # Usa a geometria original 'geom'
  ggspatial::geom_sf(data = mapa_tbl_adm_com_coords,
                     aes(geometry = geom, fill = tp_categoria_administrativa_fct),
                     color = "grey20", alpha = 0.8,
                     show.legend = FALSE) +
  # Manual scale para o fundo cinza (substitui o alpha() que dava erro)
  # MANTIDO: Isso é para o fundo do mapa, não para os dados.
  ggplot2::scale_fill_manual(values = c("Públicas(outras)" = "grey90",
                                        "Pública Federal" = "grey90",
                                        "Privada com fins lucrativos" = "grey90",
                                        "Privada sem fins lucrativos" = "grey90"))+
  # Camada 3: As BOLHAS (para TURMAS)
  ggplot2::geom_sf(data = mapa_tbl_adm_com_coords,
                   aes(geometry = geometry_centroid, size = num_turmas),
                   shape = 21,
                   fill = "cyan", # Cor hard-coded mantida
                   alpha = 0.2,
                   color = "grey20",
                   show.legend = FALSE) +
  # Camada 4: Os RÓTULOS (para TURMAS)
  ggrepel::geom_text_repel(data = mapa_tbl_adm_com_coords,
                           aes(x = X, y = Y, label = num_turmas),
                           size = 3.5, family = "sans",
                           bg.color = "white", bg.r = unit(0.1, "lines")) +
  # Escalas de tamanho – serão combinadas se não usar `guides()` corretamente
  ggplot2::scale_size(name = "Proporção", range = c(1, 23),
                      breaks = scales::breaks_width(60, offset = 40),
                      labels = scales::label_comma(big.mark = ".", decimal.mark = ",")) +
  ggplot2::facet_wrap(~tp_categoria_administrativa_fct) + #faceta por categoria administrativa
  #anotação de seta de direção norte
  ggspatial::annotation_north_arrow(location = "tr",#top-left
                                    style = seta_n,
                                    height = unit(0.9, "cm"),
                                    width = unit(0.9, "cm"),
                                    pad_x = unit(2, "cm"),
                                    pad_y = unit(0.01, "cm")) +
  ggplot2::labs(title = "Distribuição geográfica do número de turmas por UF e categoria administrativa da IES",
                caption = "Fonte: microdados do Censo da Educação Superior | Elaboração: Evakub") +
  tema_padrao +
  ggplot2::theme(legend.position = "bottom",
                 axis.text.y = element_blank(),
                 axis.text.x = element_blank(),
                 axis.title = element_blank(),
                 panel.grid = element_blank(),
                 legend.title.position = "top",
                 legend.direction = "horizontal")


salvar_grafico(mapagrid_prop_num_turmas_adm, "fig_I_05a__mapa_facetado_turmas_adm", "mapa_facetado")


# 5b Mapa de proporção do número de cursos com shape por estados com contagem

#gerar dataframe do acumulado de cursos por co_uf
tibble::glimpse(mock_sup_curso)
df_acumulado_mapa <- mock_sup_curso %>%
  dplyr::group_by(co_uf_curso, tp_categoria_administrativa_fct) %>% #agrupar por categoria e ano
  dplyr::summarise(num_cursos = n(), .groups = 'drop',
                   num_turmas = sum(num_turmas_curso)) %>% ungroup()
# Dados de coordenadas espaciais a nível de UF
# coordenadas_uf <- geobr::read_state(year = 2020, showProgress = FALSE) # Já carregado
# coordenadas_mun <- geobr::read_municipality(year = 2020,showProgress = FALSE) # Já carregado

#fazer o join para mapa de bolha dos estados
mapa_tbl <- df_acumulado_mapa %>%
  dplyr::left_join(coordenadas_uf, by = c("co_uf_curso" = "code_state"),
                   copy = FALSE)

#converter para sf
mapa_tbl <- sf::st_as_sf(mapa_tbl)
#estabelecer geometria para plotagem
sf::st_geometry(mapa_tbl)
#checar
class(mapa_tbl)
# 5b Mapa de proporção do número de CURSOS com shape por estados com contagem -teste
# ATENÇÃO: Começa com 'br' e usa o 'mapa_tbl_adm_com_coords' que JÁ EXISTE
mapagrid_prop_num_cursos_adm <- br %>% ggplot() +
  # Camada 1: Fundo branco do Brasil
  ggspatial::geom_sf(fill = "white", color = "grey20", alpha = 0.8) +
  # Camada 2: Fundo cinza claro dos estados (usa 'geom' e dados '_com_coords')
  ggspatial::geom_sf(data = mapa_tbl_adm_com_coords,
                     aes(geometry = geom, fill = tp_categoria_administrativa_fct),
                     color = "grey20", alpha = 0.8,
                     show.legend = FALSE) +
  # Manual scale para o fundo cinza (evita erro do 'alpha()')
  # MANTIDO: Isso é para o fundo do mapa, não para os dados.
  ggplot2::scale_fill_manual(values = c("Públicas(outras)" = "grey90",
                                        "Pública Federal" = "grey90",
                                        "Privada com fins lucrativos" = "grey90",
                                        "Privada sem fins lucrativos" = "grey90")) +
  # Camada 3: As BOLHAS (para CURSOS, usa 'geometry_centroid')
  ggplot2::geom_sf(data = mapa_tbl_adm_com_coords,
                   aes(geometry = geometry_centroid, size = num_cursos),
                   shape = 21,
                   fill = "cyan", # Cor hard-coded mantida
                   alpha = 0.2,
                   color = "grey20",
                   show.legend = FALSE) +
  # Camada 4: Os RÓTULOS (A SUA CORREÇÃO)
  # Substitui geom_sf_text por ggrepel::geom_text_repel
  ggrepel::geom_text_repel(data = mapa_tbl_adm_com_coords,
                           aes(x = X, y = Y, label = num_cursos),
                           size = 3.5, family = "sans",
                           bg.color = "white", bg.r = unit(0.1, "lines")) + # <-- O "fundinho branco"
  # O resto do seu código (escalas, facetas, seta, etc.)
  ggplot2::scale_size(name = "Proporção", range = c(1, 23),
                      breaks = scales::breaks_width(60, offset = 40),
                      labels = scales::label_comma(big.mark = ".", decimal.mark = ",")) +

  ggplot2::facet_wrap(~tp_categoria_administrativa_fct) +
  ggspatial::annotation_north_arrow(location = "tr",
                                    style = seta_n,
                                    height = unit(0.9, "cm"), width = unit(0.9, "cm"),
                                    pad_x = unit(2, "cm"), pad_y = unit(0.01, "cm")) +
  ggplot2::labs(title = "Distribuição geográfica do número de CURSOS por UF e categoria administrativa da IES",
                caption = "Fonte: microdados do Censo da Educação Superior | Elaboração: Evakub") +
  tema_padrao +
  ggplot2::theme(legend.position = "bottom",
                 axis.text.y = element_blank(), axis.text.x = element_blank(),
                 axis.title = element_blank(), panel.grid = element_blank(),
                 legend.title.position = "top", legend.direction = "horizontal")


salvar_grafico(mapagrid_prop_num_cursos_adm, "fig_I_05b_mapa_facetado_cursos_adm", "mapa_facetado")


#Figura 7 - boxplot e/ou gráfico de percentual de carga horária EaD e percentual de carga horária semi - presencial por tipo de categoria administrativa da IES
tibble::glimpse(mock_sup_curso)
#converter para numérico
mock_sup_curso <- mock_sup_curso %>%
  dplyr::mutate(nu_perc_carga_semi_pres = as.numeric(nu_perc_carga_semi_pres))

#transformar valores NA
mock_sup_curso <- mock_sup_curso %>%
  dplyr::mutate(nu_perc_carga_semi_pres = ifelse(is.na(nu_perc_carga_semi_pres),0,
                                                 nu_perc_carga_semi_pres))
#separar dataset para não pesar
mock_sup_curso_semi <- mock_sup_curso %>% dplyr::filter(nu_perc_carga_semi_pres > 0)

#produzir boxplot
boxplot_carga_semi_pres <- mock_sup_curso_semi %>%
  ggplot2::ggplot(aes(x = tp_categoria_administrativa_fct,
                      y = nu_perc_carga_semi_pres,
                      fill = tp_categoria_administrativa_fct)) +
  ggplot2::geom_boxplot(stat = "boxplot",
                        position = position_dodge2(padding = 3),# espaçamento entre caixas
                        width = 0.3,
                        alpha = 0.6,
                        color = "gray30",
                        outliers = TRUE,
                        outlier.colour = "grey30",
                        outlier.color = "grey30",
                        outlier.fill = NULL,
                        outlier.shape = 19,
                        outlier.size = 1.5,
                        outlier.stroke = 0.7,
                        outlier.alpha = 0.1,
                      notch = FALSE,
                        staplewidth = 0.5,
                        na.rm = TRUE,
                        orientation = "x",
                        show.legend = TRUE,inherit.aes = TRUE) +
  ggplot2::labs(title = "Carga horária semi-presencial por tipo de instituição",
                x = "Categoria Administrativa da IES", y = "Carga horária semi-presencial",
                fill = "Tipo de IES",
                caption = "Fonte: microdados do Censo da Educação Superior | Elaboração: Evakub") +
  tema_padrao +
  ggplot2::theme(axis.text.x = element_text(angle = 0, hjust = 0.5, vjust = 1),
                 legend.position = "none")

salvar_grafico(boxplot_carga_semi_pres, "fig_I_07_boxplot_carga_horaria_semipres", "boxplot")


#Figura 8 - razão do número de alunos(formados) por turma em versus da categoria administrativa da IES
#separar numero de formados

#mudar nome para não precisar alterar o código
mock_sup_curso <- censup_curso_13_23_consolidado

#verificar
tibble::glimpse(mock_sup_curso)

#combinar categorias administrativas
mock_sup_curso <- mock_sup_curso %>%
  dplyr::mutate(tp_categoria_administrativa_2 =
                  ifelse(tp_categoria_administrativa %in% c(2,3),2,#pública(outras)
                         tp_categoria_administrativa)) %>%
  dplyr::mutate(tp_categoria_administrativa_2 =
                  ifelse(tp_categoria_administrativa_2 == 7,4,#especial - privadas sem fins
                         tp_categoria_administrativa_2))

#estabelecer fatores para mapeamento do gráfico
mock_sup_curso %>% count(tp_categoria_administrativa_2, sort = TRUE) %>%
  dplyr::mutate(percentual = n / sum(n) * 100,
                n_acumulado = cumsum(n),
                pct_acumulado = cumsum(percentual))

mock_sup_curso <- mock_sup_curso %>%
  dplyr::mutate(tp_categoria_administrativa_fct = factor(tp_categoria_administrativa_2,
                                                         levels = c(2,1,5,4),
                                                         labels = c("Públicas(outras)",
                                                                    "Pública Federal",
                                                                    "Privada com fins lucrativos",
                                                                    "Privada sem fins lucrativos")))


#separar dataframe
mock_sup_curso %>% dplyr::count(nu_ano_censo)
df_turnos <- mock_sup_curso %>%
  dplyr::rowwise() %>%
  dplyr::mutate(total_vagas = qt_vg_total,
                turno_curso = paste(c(if (in_integral > 0) "Integral" else NULL,
                                      if (in_matutino > 0) "Matutino" else NULL,
                                      if (in_vespertino > 0) "Vespertino" else NULL,
                                      if (in_noturno > 0) "Noturno" else NULL),
                                    collapse = " | ")) %>%
  dplyr::filter(total_vagas > 0) %>% dplyr::ungroup() %>%
  dplyr::mutate(turno_lista = if_else(!is.na(turno_curso) & str_detect(turno_curso, "\\S"),
                                      str_split(turno_curso, "\\s*\\|\\s*"),list(NA_character_))) %>% #sperar turno pelo collapse |
  tidyr::unnest_longer(turno_lista, values_to = "turno_curso_quebrado") %>%
  dplyr::filter(!is.na(turno_curso_quebrado) & turno_curso_quebrado != "")

tibble::glimpse(df_turnos)

#trazer dataframe do sup

#usar mesma lógica para criar fator tp_am
mock_censup_rais_unq <- microdata_sup_13_23_consolidado
tibble::glimpse(mock_censup_rais_unq)

#combinar categorias administrativas
mock_censup_rais_unq <- mock_censup_rais_unq %>%
  dplyr::mutate(tp_categoria_administrativa_2 =
                  ifelse(tp_categoria_administrativa %in% c(2,3),2,#pública(outras)
                         tp_categoria_administrativa)) %>%
  dplyr::mutate(tp_categoria_administrativa_2 =
                  ifelse(tp_categoria_administrativa_2 == 7,4,#especial - privadas sem fins
                         tp_categoria_administrativa_2))

#criar fator
mock_censup_rais_unq <- mock_censup_rais_unq %>%
  dplyr::mutate(tp_categoria_administrativa_fct = factor(tp_categoria_administrativa_2,
                                                         levels = c(2,1,5,4),
                                                         labels = c("Públicas(outras)",
                                                                    "Pública Federal",
                                                                    "Privada com fins lucrativos",
                                                                    "Privada sem fins lucrativos")))


#separar dataframe
df_formados <- mock_censup_rais_unq %>%
  filter(nu_ano_censo == 2023) %>%
  dplyr::group_by(co_curso, tp_categoria_administrativa_fct) %>%
  dplyr::summarise(n_formados = sum(qt_conc), .groups = "drop")


#verificar
glimpse(mock_sup_curso)
col_join <- df_turnos %>% dplyr::select(co_curso, total_vagas)
#juntar
df_formados_turma <- dplyr::left_join(df_curso_contagem,
                                      col_join,
                                      by = c("co_curso"),
                                      keep = FALSE)


#separar razão
df_formados_turma <- df_formados_turma %>%
  dplyr::mutate(razao_formados_turma = qtd_individuos/total_vagas)#razão de sexo


df_formados_turma <- df_formados_turma %>% tidyr::drop_na()
tibble::glimpse(df_formados_turma)
#visualizar medias para intercepto de x e y
base:: round(mean(df_formados_turma$total_vagas, na.rm = TRUE))
base:: round(mean(df_formados_turma$qtd_individuos))


# 1) Defina a referência (sua vline)
x_ref <- 59

# 2) Calcule limites simétricos em log10 ao redor de x_ref
x_min <- min(df_formados_turma$qtd_individuos, na.rm = TRUE)
x_max <- max(df_formados_turma$qtd_individuos, na.rm = TRUE)

# distância máxima em log para cobrir todo o range
delta <- max(log10(x_ref) - log10(x_min),
             log10(x_max) - log10(x_ref))
print(delta)
# limites equidistantes (em log) ao redor de x_ref
x_lim <- 10^(log10(x_ref) + 0.9 * c(-delta, +delta))
print(x_lim)
# se quiser “apertar” um pouco (ex.: 90% do range), use: x_lim <- 10^(log10(x_ref) + 0.9 * c(-delta, +delta))

# 1) Defina a referência (sua vline)
y_ref <- 171

# 2) Calcule limites simétricos em log10 ao redor de x_ref
y_min <- min(df_formados_turma$total_vagas, na.rm = TRUE)
y_max <- max(df_formados_turma$total_vagas, na.rm = TRUE)

# distância máxima em log para cobrir todo o range
delta <- max(log10(y_ref) - log10(y_min),
             log10(y_max) - log10(y_ref))

print(delta)
# limites equidistantes (em log) ao redor de x_ref
y_lim <- 10^(log10(y_ref) + 0.9 * c(-delta, +delta))
print(y_lim)
# se quiser “apertar” um pouco (ex.: 90% do range), use: x_lim <- 10^(log10(x_ref) + 0.9 * c(-delta, +delta))

grafico_razao_formados_turma <- df_formados_turma %>%
  ggplot2::ggplot(aes(x = qtd_individuos, y = total_vagas)) +
  ggplot2::geom_point(stroke = 0.3, color = "#1f78b4", alpha = 0.2,
                      shape = 18, size = 4, show.legend = FALSE) +
  ggplot2::facet_wrap(~ tp_categoria_administrativa_fct, scales = "fixed",
                      ncol = 2, dir = "v") +
  ggplot2::geom_hline(aes(yintercept = 171,
                          linetype = "Mediana(vagas por curso) = 171"),
                      color = "black", linewidth = 0.4) +
  ggplot2::geom_vline(aes(xintercept = x_ref,
                          linetype = "Mediana(formados por curso) = 59"),
                      color = "black", linewidth = 0.4) +
  ggplot2::scale_linetype_manual(name = "Referência",
                                 values = c("Mediana(vagas por curso) = 171" = "dotted",
                                            "Mediana(formados por curso) = 59" = "dotted")) +
  ggplot2::scale_y_log10(expand = c(0, 0.1)) +
  ggplot2::scale_x_log10(expand = c(0, 0.1),
                         position = "bottom") +
  ggplot2::coord_cartesian(xlim = x_lim, ylim = y_lim, clip = "on") +  # << garante o mesmo “tamanho” à esq./dir. da vline
  ggplot2::labs(x = "Número de formados (log10)",
                y = "Número de vagas ofertadas (log10)",
                caption = "Fonte: microdados do Censo da Educação Superior | Elaboração: Evakub") +
  tema_padrao +
  ggplot2::theme(legend.position = "bottom",
                 legend.justification = "center",
                 axis.text.x = element_text(size = 7),
                 panel.spacing = grid::unit(1, "lines"),
                 panel.widths = grid::unit(11, "in"),
                 panel.heights = grid::unit(7, "in"),
                 panel.spacing.y = grid::unit(0.5, "in"),
                 panel.spacing.x = grid::unit(0.5, "in"))

salvar_grafico(grafico_razao_formados_turma, "fig_I_08_razao_formados_vagas", "dispersao_facetado")


#Figura 9 - razão do número vagas ofertadas/funções docentes (doutores) versus categoria administrativa da IES
tibble::glimpse(mock_sup_curso)
tibble::glimpse(mock_docente_final)
#"1. Tempo Integral com dedicação exclusiva
#2. Tempo Integral sem dedicação exclusiva
#3. Tempo Parcial
#4. Horista"



#separar docentes com regime DE
df_fun_docente_DE <- mock_docente_final %>%
  dplyr::group_by(co_curso) %>%
  summarise(n_docente_DE = sum(tp_regime_trabalho == 1),.groups = 'drop')

df_fun_docente_DE <- mock_docente_final %>%
  dplyr::filter(tp_regime_trabalho == 1 & nu_ano_censo == 2019) %>%
  dplyr::group_by(co_curso) %>%
  dplyr::summarise(n_docente_DE = n(), .groups = "drop")


#separar df numero de vagas
glimpse(mock_sup_curso)
df_num_vagas <- mock_sup_curso %>%
  dplyr::select(co_curso, tp_categoria_administrativa_fct, qt_vagas_integral,
                qt_vagas_matutino, qt_vagas_vespertino, qt_vagas_noturno, in_integral,
                in_matutino, in_vespertino, in_noturno) %>%
  dplyr::collect() %>%
  dplyr::group_by(co_curso, tp_categoria_administrativa_fct) %>%
  dplyr::rowwise() %>% #computar uma linha por vez
  dplyr::mutate(total_vagas =
                  sum(c_across(qt_vagas_integral:qt_vagas_noturno), na.rm = TRUE)) %>%
  dplyr::mutate(total_turmas =
                  sum(c_across(in_integral:in_noturno), na.rm = TRUE)) %>%
  dplyr::filter(total_vagas > 0 & total_turmas > 0)

#juntar
df_num_vagas <- df_num_vagas %>% dplyr::arrange(co_curso)
df_fun_docente_DE <- df_fun_docente_DE %>% dplyr::arrange(co_curso)

#
df_vagas_curso <- dplyr::left_join(df_num_vagas,
                                   df_fun_docente_DE,
                                   by = "co_curso",
                                   keep = FALSE)

#dropar NA's e filtrar valores zero
glimpse(df_vagas_curso)
df_vagas_curso <- df_vagas_curso %>% tidyr::drop_na(n_docente_DE)

#calcular razão
df_vagas_curso <- df_vagas_curso %>% dplyr::mutate(razao_vaga_DE = total_vagas/n_docente_DE,
                                                   razao_vagas_turma = total_vagas/total_turmas)


#visualizar medias para intercepto de x e y
base:: round(mean(df_vagas_curso$total_vagas, na.rm = TRUE))
base:: round(mean(df_vagas_curso$n_docente_DE))



# 1) Defina a referência (sua vline)
x_ref <- 63

# 2) Calcule limites simétricos em log10 ao redor de x_ref
x_min <- min(df_vagas_curso$total_vagas, na.rm = TRUE)
x_max <- max(df_vagas_curso$total_vagas, na.rm = TRUE)

# distância máxima em log para cobrir todo o range
delta <- max(log10(x_ref) - log10(x_min),
             log10(x_max) - log10(x_ref))
print(delta)
# limites equidistantes (em log) ao redor de x_ref
x_lim <- 10^(log10(x_ref) + 0.9 * c(-delta, +delta))
print(x_lim)
# se quiser “apertar” um pouco (ex.: 90% do range), use: x_lim <- 10^(log10(x_ref) + 0.9 * c(-delta, +delta))

# 1) Defina a referência (sua vline)
y_ref <- 8

# 2) Calcule limites simétricos em log10 ao redor de x_ref
y_min <- min(df_vagas_curso$n_docente_DE, na.rm = TRUE)
y_max <- max(df_vagas_curso$n_docente_DE, na.rm = TRUE)

# distância máxima em log para cobrir todo o range
delta <- max(log10(y_ref) - log10(y_min),
             log10(y_max) - log10(y_ref))

print(delta)
# limites equidistantes (em log) ao redor de x_ref
y_lim <- 10^(log10(y_ref) + 0.9* c(-delta, +delta))
print(y_lim)


#grafico razão global
grafico_razao_DE_turmas_vagas <- df_vagas_curso %>%
  ggplot2::ggplot(aes(x = razao_vagas_turma, y = razao_vaga_DE)) +
  ggplot2::geom_point(alpha = 1, stroke = 0.3, color = alpha("#1f78b4", 0.2), # Cor hard-coded mantida
                      shape = 18, size = 4) +
  ggplot2::facet_wrap(~tp_categoria_administrativa_fct, scales = "fixed",
                      ncol = 3, dir = "v")+
  ggplot2::scale_y_log10(expand = c(0, 0.1)) +
  ggplot2::scale_x_log10(expand = c(0, 0.1),
                         position = "bottom") +
  ggplot2::coord_cartesian(xlim = x_lim, ylim = y_lim, clip = "on") +  # << garante o mesmo “tamanho” à esq./dir. da vline
  # Linhas com legenda
  ggplot2::geom_hline(aes(yintercept = 8, linetype = "Mediana(docente DE) = 8"),
                      color = "black", linewidth = 0.4) +
  ggplot2::geom_vline(aes(xintercept = 63, linetype = "Mediana(vagas por turma) = 63"),
                      color = "black",linewidth = 0.4) +
  # Escalas
  ggplot2::scale_linetype_manual(name = "Referência",
                                 values = c("Mediana(docente DE) = 8" = "dotted",
                                            "Mediana(vagas por turma) = 63" = "dotted")) +
  tema_padrao +
  ggplot2::theme(legend.position = "bottom",
                 legend.justification = "center",
                 axis.text.x = element_text(size = 7),
                 panel.spacing = grid::unit(1, "lines"),
                 panel.widths = grid::unit(12, "in"),
                 panel.heights = grid::unit(7, "in"),
                 panel.spacing.y = grid::unit(0.5, "in"),
                 panel.spacing.x = grid::unit(0.5, "in"))

print(grafico_razao_DE_turmas_vagas)
salvar_grafico(grafico_razao_DE_turmas_vagas, "fig_I_09_razao_DE_turmas_vagas", "dispersao_facetado")

# --- FIM DO BLOCO I ---

####Bloco II – Perfil socieconomico, distribuição geográfica e dinâmica público versus privado no processo de formação####
#Figura 1 - mapa do número de formados por unidade da Federação (n total) e categoria administrativa

#gerar dataframe do acumulado de cursos e turmas
tibble::glimpse(mock_censup_rais)

#trazer coluna com código UF e municipio (deixar coluna separada)
colunas_uf_mun <- mock_sup_curso %>%
  dplyr::select(co_curso, co_municipio, co_uf_curso) %>%
  dplyr::distinct(co_curso, .keep_all = TRUE)

#juntar
mock_censup_rais <- mock_censup_rais %>% dplyr::arrange(co_curso)
mock_censup_rais <- mock_censup_rais %>% dplyr::left_join(colunas_uf_mun,
                                                          by = "co_curso",
                                                          keep = NULL,
                                                          relationship = "many-to-one")

# Aplicar a lógica de recodificação de categoria ao mock_censup_rais
mock_censup_rais <- mock_censup_rais %>%
  dplyr::mutate(tp_categoria_administrativa_2 =
                  ifelse(tp_categoria_administrativa %in% c(2,3),2,
                         tp_categoria_administrativa)) %>%
  dplyr::mutate(tp_categoria_administrativa_2 =
                  ifelse(tp_categoria_administrativa_2 == 7,4,
                         tp_categoria_administrativa_2))

# Criar o fator
mock_censup_rais <- mock_censup_rais %>%
  dplyr::mutate(tp_categoria_administrativa_fct = factor(tp_categoria_administrativa_2,
                                                         levels = c(2,1,5,4),
                                                         labels = c("Públicas(outras)",
                                                                    "Pública Federal",
                                                                    "Privada com fins lucrativos",
                                                                    "Privada sem fins lucrativos")))


#separar dataframe
df_acumulado_formados <- mock_censup_rais %>%
  dplyr::group_by(tp_categoria_administrativa_fct, co_uf_curso) %>% #agrupar
  dplyr::summarise(num_formados = n(),.groups = 'drop')



colSums(is.na(df_acumulado_formados))
#fazer o join para mapa de bolha dos estados
mapa_tbl_formados <- df_acumulado_formados %>%
  dplyr::left_join(coordenadas_uf, by = c("co_uf_curso" = "code_state"),
                   copy = FALSE)

#converter para sf
mapa_tbl_formados <- sf::st_as_sf(mapa_tbl_formados)

mapa_tbl_formados_com_coords <- mapa_tbl_formados %>%
  dplyr::mutate(  # Criar o "label" formatado (usando scales::number)
    num_formados_lbl = scales::number(num_formados, big.mark = ".", decimal.mark = ",", accuracy = 1),
    # Preparar centroides e coordenadas
    geometry_centroid = sf::st_centroid(geom),
    X = sf::st_coordinates(geometry_centroid)[, 1],
    Y = sf::st_coordinates(geometry_centroid)[, 2])

#carregar shape com contorno do brazil para garantir contorno do mapa em todas as facetas
# br <- geobr::read_country(year = 2020) # Já carregado no Bloco I



# Mapa com escala de calor e estados ausentes visíveis
mapagrid_formados_categoria_adm <- br %>% ggplot() +
  ggspatial::geom_sf(fill = "white", color = "grey20", alpha = 0.8) +
  ggspatial::geom_sf(data = mapa_tbl_formados_com_coords,
                     aes(geometry = geom, fill = tp_categoria_administrativa_fct),
                     color = "grey20", alpha = 0.8,
                     show.legend = FALSE) +
  # Camada 2: As BOLHAS (para CURSOS, usa 'geometry_centroid')
  ggplot2::geom_sf(data =mapa_tbl_formados_com_coords,
                   aes(geometry = geometry_centroid, size = num_formados),
                   shape = 21,
                   fill = "cyan", # Cor hard-coded mantida
                   alpha = 0.2,
                   color = "grey20",
                   show.legend = FALSE) +
  # MANTIDO: scale_fill_manual para o fundo cinza do mapa
  ggplot2::scale_fill_manual(values = c("Públicas(outras)" = "grey90",
                                        "Pública Federal" = "grey90",
                                        "Privada com fins lucrativos" = "grey90",
                                        "Privada sem fins lucrativos" = "grey90"))+
  ggrepel::geom_text_repel(data = mapa_tbl_formados_com_coords,
                           aes(x = X, y = Y, label = num_formados_lbl),
                           size = 2.5, family = "sans",
                           bg.color = "white", bg.r = unit(0.1, "lines")) +
  # O resto do seu código (escalas, facetas, seta, etc.)
  ggplot2::scale_size(name = "Proporção", range = c(1, 23),
                      breaks = scales::breaks_width(60, offset = 40),
                      labels = scales::label_comma(big.mark = ".", decimal.mark = ",")) +
  ggplot2::facet_wrap(~tp_categoria_administrativa_fct) +
  ggspatial::annotation_north_arrow(location = "tr",
                                    style = seta_n,
                                    height = unit(0.9, "cm"), width = unit(0.9, "cm"),
                                    pad_x = unit(2, "cm"), pad_y = unit(0.01, "cm")) +
  ggplot2::labs(title = "Distribuição geográfica do número de formadospor UF e categoria administrativa",
                caption = "Fonte: microdados do Censo da Educação Superior | Elaboração: Evakub") +
  tema_padrao +
  ggplot2::theme(legend.position = "bottom",
                 axis.text.y = element_blank(),
                 axis.text.x = element_blank(),
                 axis.title = element_blank(),
                 panel.grid = element_blank(),
                 legend.title.position = "top",
                 legend.direction = "horizontal")


salvar_grafico(mapagrid_formados_categoria_adm, "fig_II_01_mapa_formados_por_adm", "mapa_facetado")

#Figura 3 - boxplot da idade de quando da formatura por tipo de categoria administrativa da IES (n total)
glimpse(mock_censup_rais)

#boxplot

#verificar distribuição da idade
mock_censup_rais %>% dplyr::select(nu_idade) %>% summary()

#fazer distribuição quantílica
#nota 5
q_idade <- mock_censup_rais %>% dplyr::pull(nu_idade) %>%
  stats::quantile(probs = c(0.05, 0.95), na.rm = TRUE) #cauda e cabeça da nota 5
print(q_idade)

#filtrar
df_idade <-  mock_censup_rais %>%
  dplyr::select(tp_categoria_administrativa_fct, nu_idade) %>%
  dplyr::collect() %>%  dplyr::filter(between(nu_idade,q_idade[1], q_idade[2]))

#gráfico
boxplot_2_num_idade <- mock_censup_rais %>%
  ggplot2::ggplot(aes(x = tp_categoria_administrativa_fct, y = nu_idade,
                      fill = tp_categoria_administrativa_fct)) +
  ggplot2::geom_boxplot(stat = "boxplot",
                        outliers = TRUE,
                        outlier.colour = "grey35",
                        width = 0.3, alpha = 0.6, color = "gray30",
                        outlier.color = NULL,
                        outlier.fill = NULL,
                        outlier.shape = 19,
                        outlier.size = 1.5,
                        outlier.stroke = 0.1,
                        outlier.alpha = 0.1,
                        notch = FALSE,
                        notchwidth = 0.1,
                        staplewidth = 0.5,
                        varwidth = FALSE,
                        na.rm = TRUE,
                        orientation = "x",
                        show.legend = NA,
                        inherit.aes = TRUE) +
  ggplot2::scale_y_log10() +
  # REMOVIDO: scale_fill_manual() foi removido. Agora usará o padrão viridis global.
  ggplot2::labs(title = "Idade ao concluir a graduação por tipo de instituição",
                x = "Categoria Administrativa da IES",
                y = "Idade ao concluir",
                fill = "Tipo de IES",
                caption = "Fonte: microdados do Censo da Educação Superior | Elaboração: Evakub") +
  tema_padrao +
  ggplot2::theme(axis.text.x = element_text(angle = 0, hjust = 0.5),
                 legend.position = "none")

print(boxplot_2_num_idade)
salvar_grafico(boxplot_2_num_idade, "fig_II_03_boxplot_idade_conclusao", "boxplot")


#Figura 4 - percentual de formados, por categoria adminitrativa da IES, sexo e cor/raça
#fazer gráfico para sexo e raça

# --- INÍCIO DA CORREÇÃO ---
# O dataframe mock_censup_rais não tem dados de sexo/raça (são 100% NA).
# Vamos usar o 'mock_enade_censup_rais', que parece ter os dados corretos.

# 1. Juntar as colunas de UF (co_uf_curso) no dataframe do ENADE.
# (colunas_uf_mun foi criado no bloco da Figura 1, acima)
mock_enade_com_uf <- mock_enade_censup_rais %>%
  dplyr::left_join(colunas_uf_mun, by = c("co_curso_censup" = "co_curso")) %>%
  tidyr::drop_na(co_uf_curso) # Remove quem não tem UF

# 2. Criar o fator UF (copiado do seu código original)
mock_enade_com_uf$uf_fct <- base::factor(mock_enade_com_uf$co_uf_curso, #manter ordem númerica (norte sul)
                                         levels = c(11, 12, 13, 14, 15, 16, 17, 21, 22, 23, 24, 25, 26, 27,
                                                    28, 29, 31, 32, 33, 35, 41, 42, 43, 50, 51, 52, 53),
                                         labels=c("RO", "AC", "AM", "RR", "PA", "AP", "TO", "MA", "PI", "CE", "RN", "PB", "PE", "AL",
                                                  "SE", "BA", "MG", "ES", "RJ", "SP", "PR", "SC", "RS", "MS", "MT", "GO", "DF"))

# 3. Criar Fator de Sexo (usando 'sexo_censup' do ENADE)
mock_enade_com_uf <- mock_enade_com_uf %>%
  dplyr::mutate(sexo_fct = case_when(
    sexo_censup == 1 | sexo_censup == "1" | sexo_censup == "Feminino" ~ "Feminino",
    sexo_censup == 2 | sexo_censup == "2" | sexo_censup == "Masculino" ~ "Masculino",
    TRUE ~ "Não informado"))

# 4. Criar Fator de Raça (usando 'tp_cor_raca' do ENADE, com maiúsculas)
mock_enade_com_uf <- mock_enade_com_uf %>%
  dplyr::mutate(raca_fct = case_when(tp_cor_raca == 1 ~ "Branca",
                                     tp_cor_raca %in% c(2, 3) ~ "Negra",
                                     tp_cor_raca %in% c(4, 5) ~ "Outra",
                                     TRUE ~ "Sem informação"))
# --- FIM DA CORREÇÃO ---
#separar df_sexo (usando o NOVO dataframe e filtrando)
df_sexo <- mock_enade_com_uf %>%
  dplyr::filter(sexo_fct %in% c("Feminino", "Masculino")) %>%
  dplyr::group_by(uf_fct, sexo_fct) %>%
  dplyr::summarise(n = n(), .groups = "drop") %>%
  dplyr::group_by(uf_fct) %>%
  dplyr::mutate(percentual = n / sum(n) * 100,
                n_acumulado = cumsum(n),
                pct_acumulado = cumsum(percentual)) %>%
  dplyr::ungroup()

glimpse(df_sexo)


#Criar o gráfico de Sexo
grafico_sexo <- df_sexo %>%
  ggplot(aes(x = uf_fct, y = percentual, fill = sexo_fct)) +
  ggplot2::geom_bar(stat = "identity", position = "fill", width = 0.8) +
  ggplot2::coord_flip() +
  ggplot2::scale_y_continuous(labels = scales::percent) +
  labs(x = NULL, y = NULL, title = "Sexo", fill = "Sexo") + # Adicionado 'fill = "Sexo"'
  # REMOVIDO: scale_fill_viridis_d() explícito removido. Usará o padrão global.
  tema_padrao +
  theme(legend.position = "bottom")

print(grafico_sexo)

#separar tp_cor_raca (usando o NOVO dataframe)
df_raca <- mock_enade_com_uf %>%
  dplyr::group_by(uf_fct, raca_fct) %>%
  dplyr::summarise(n = n(), .groups = "drop") %>%
  dplyr::group_by(uf_fct) %>%
  dplyr::mutate(percentual = n / sum(n) * 100,
                n_acumulado = cumsum(n),
                pct_acumulado = cumsum(percentual),.groups = "drop")

#gerar gráfico de Cor/Raça
grafico_cor <- df_raca %>%
  ggplot(aes(x = uf_fct, y = percentual, fill = raca_fct)) +
  ggplot2::geom_bar(stat = "identity", position = "fill", width = 0.8) +
  ggplot2::coord_flip() +
  ggplot2::scale_y_continuous(labels = scales::percent) +
  ggplot2::labs(x = NULL, y = NULL, title = "Cor ou raça", fill = "Cor ou raça") + # Adicionado 'fill = "Cor ou raça"'
  # REMOVIDO: scale_fill_viridis_d() explícito removido. Usará o padrão global.
  tema_padrao +
  ggplot2::theme(legend.position = "bottom",
                 legend.title = element_blank(),
                 axis.title.y = element_blank(),
                 axis.text.y  = element_blank(),
                 axis.ticks.y = element_blank())

#printar
print(grafico_cor)

#Juntar os dois gráficos
grafico_sexo_raca <- grafico_sexo + grafico_cor + plot_layout(ncol = 2) +
  patchwork::plot_annotation(caption = "Fonte: microdados do Censo da Educação Superior | Elaboração: Evakub",
                             theme = theme(plot.caption = element_text(size = 10, face = "italic", hjust = 1)))

#printar
print(grafico_sexo_raca)
salvar_grafico(grafico_sexo_raca, "fig_II_04_perfil_sexo_raca_por_uf", "combinado_horizontal")



#Figura 5 - evolução no numero de formados por categoria administrativa da IES (n total);
##separar dataframe
glimpse(mock_censup_rais)
df_acumulado_formados <- mock_censup_rais %>%
  dplyr::group_by(nu_ano_censo, tp_categoria_administrativa_fct) %>% #agrupar p
  dplyr::summarise(num_formados = n(),.groups = 'drop')

#pivotar
df_long_acumulado_formado <- df_acumulado_formados %>%
  pivot_longer(cols = c(num_formados),
               names_to = "tipo", values_to = "n_acumulado")

#estabelecer fatores decrescentes
df_long_acumulado_formado %>% dplyr::count(tp_categoria_administrativa_fct, sort = TRUE) %>%
  dplyr::mutate(percentual = n / sum(n) * 100,
                n_acumulado = cumsum(n),
                pct_acumulado = cumsum(percentual))


#gráfico com wrap para número de turmas e cursos (período do estudo)
grafico_num_turmas_cursos <- df_long_acumulado_formado %>%
  ggplot(aes(x = nu_ano_censo, y = n_acumulado, color = tp_categoria_administrativa_fct)) +
  ggplot2::geom_point(size = 2.2, shape = 18, alpha = 0.9) +
  ggplot2::geom_line(linewidth = 1) +

  ggplot2::facet_wrap(~tp_categoria_administrativa_fct, scales = "fixed", dir = "v", ncol = 3) +
  ggplot2::scale_x_continuous(breaks = seq(2012,2019, by = 2),
                              labels = scales::label_number(accuracy = 1)) +
  ggplot2::scale_y_continuous(breaks = seq(0, 19000, by =2000),
                              labels = scales::label_number(big.mark = ".", decimal.mark = ",")) +
  ggplot2::labs(x = "Ano de formatura",
                y = "Acumulado(formados)",
                caption = "Fonte: microdados do Censo da Educação Superior | Elaboração: Evakub") +
  tema_padrao +
  theme(legend.position = "none")

print(grafico_num_turmas_cursos)
salvar_grafico(grafico_num_turmas_cursos, "fig_II_05_evolucao_formados_por_adm", "padrao_facetado")


#Figura 6 - evolução no numero de formados por categoria administrativa da IES, sexo, cor/raça, renda familiar média, tipo ecolaridade dos pais e tipo de escola no ensino médio (n consolidado);
glimpse(mock_enade_censup_rais)

#combinar categorias administrativas
mock_enade_censup_rais <- mock_enade_censup_rais %>%
  dplyr::mutate(tp_categoria_administrativa_2 =
                  ifelse(tp_categoria_administrativa %in% c(2,3),2,#pública(outras)
                         tp_categoria_administrativa)) %>%
  dplyr::mutate(tp_categoria_administrativa_2 =
                  ifelse(tp_categoria_administrativa_2 == 7,4,#especial - privadas sem fins
                         tp_categoria_administrativa_2))

#estabelecer fatores para mapeamento do gráfico
#usar ordem crescente para melhorar visualização facetada
mock_enade_censup_rais %>% count(tp_categoria_administrativa_2, sort = TRUE) %>%
  dplyr::mutate(percentual = n / sum(n) * 100,
                n_acumulado = cumsum(n),
                pct_acumulado = cumsum(percentual))

mock_enade_censup_rais <- mock_enade_censup_rais %>%
  dplyr::mutate(tp_categoria_administrativa_fct = factor(tp_categoria_administrativa_2,
                                                         levels = c(5,4,1,2),
                                                         labels = c("Privada com fins lucrativos",
                                                                    "Privada sem fins lucrativos",
                                                                    "Pública Federal",
                                                                    "Públicas(outras)")))


#estabelecer fatores
#renda
mock_enade_censup_rais %>% dplyr::count(qe_i08, sort = TRUE) %>%
  dplyr::mutate(percentual = n / sum(n) * 100,
                n_acumulado = cumsum(n),
                pct_acumulado = cumsum(percentual))

#
mock_enade_censup_rais$renda_familiar <- factor(mock_enade_censup_rais$qe_i08,
                                                levels = c(2,1,4,3,5),
                                                labels = c("3 ≤ 6",
                                                           "até 3",
                                                           "10 ≤ 30",
                                                           "6 ≤ 10",
                                                           "30+"))

#renda
mock_enade_censup_rais %>% dplyr::count(renda_familiar, sort = TRUE) %>%
  dplyr::mutate(percentual = n / sum(n) * 100,
                n_acumulado = cumsum(n),
                pct_acumulado = cumsum(percentual))

#combinar categorias para limpar o gráfico
# Criar fator de Cor/Raça diretamente com case_when (com letras maiúsculas)
mock_enade_censup_rais <- mock_enade_censup_rais %>%
  dplyr::mutate(cor_raca_fct = case_when(tp_cor_raca == 1 ~ "Branca",
                                         tp_cor_raca %in% c(2, 3) ~ "Negra",
                                         tp_cor_raca %in% c(4, 5) ~ "Outra",
                                         TRUE ~ "Sem informação")) # Captura NAs, 0, 6, 9, etc.


#sexo
#estabelecer fator para exo
mock_enade_censup_rais$sexo_censup <- base::factor(mock_enade_censup_rais$sexo_censup,
                                                   levels = c(1,2),
                                                   labels = c("Feminino", "Masculino"))


#separar dataframe
df_formados <- mock_enade_censup_rais %>%
  dplyr::filter(!cor_raca_fct == "Outra") %>%

  group_by(nu_ano_censo,
           tp_categoria_administrativa_fct,
           cor_raca_fct,
           renda_familiar) %>%
  summarise(n_formados = n(), .groups = "drop")

glimpse(df_formados)

# rótulos no último ponto de cada linha (por faceta)
#Figura 6
lab_rows <- function(x) paste0(x,"(SM)")
lab_cols <- function(x) paste0("Cor/raça: ", x)

grafico_formados <- df_formados %>%
  ggplot2::ggplot(aes(x = nu_ano_censo, y = n_formados,
                      color = tp_categoria_administrativa_fct,
                      linetype = tp_categoria_administrativa_fct)) +
  ggplot2::geom_line(linewidth = 0.6) +
  # rótulo ao lado da linha
  ggplot2::facet_grid(rows = vars(renda_familiar),
                      cols = vars(cor_raca_fct),
                      scales = "fixed",
                      labeller = labeller(renda_familiar = lab_rows,
                                          cor_raca_fct = lab_cols)) +
  # REMOVIDO: scale_color_manual() foi removido. Agora usará o padrão viridis global.
  # dá um espaço à direita para caber os rótulos
  ggplot2::scale_y_continuous(breaks = seq(0L, 750L, by = 150L)) +
  ggplot2:: labs(x = "Ano de Conclusão", y = "Número de Formados",
                 linetype = "Categoria administrativa",
                 color = "Categoria administrativa",
                 title = "Evolução do número de formados por grupo",
                 caption = "Fonte: microdados do Censo da Educação Superior e Enade | Elaboração: Evakub") +
  tema_padrao +
  ggplot2::theme(legend.position = "bottom",
                 legend.justification = "center",
                 axis.text.x = element_text(size = 7),
                 panel.spacing = grid::unit(0.1, "in"),#ajustes gerais para melhorar representação facetada
                 strip.switch.pad.grid = unit(0.1, "in"),#ajustes gerais para melhorar representação facetada
                 panel.widths = grid::unit(10, "in"),#ajustes gerais para melhorar representação facetada
                 panel.heights = grid::unit(6, "in"),#ajustes gerais para melhorar representação facetada
                 strip.text.y.left = element_text(size = 7),  # se usar switch="y"
                 strip.text.y.right = element_text(size = 10),# se usar switch="y"
                 panel.spacing.y = grid::unit(0.1, "in"),
                 panel.spacing.x = grid::unit(0.1, "in"))



print(grafico_formados)
salvar_grafico(grafico_formados, "fig_II_06_evolucao_formados_grupos", "padrao_facetado")


#Figura 7 - razão da presença de brancos e de negros versus razão de sexo (n consolidado)
glimpse(mock_enade_censup_rais)
mock_enade_censup_rais %>% distinct(sexo_enade)
mock_enade_censup_rais %>% count(cor_raca_fct)

# Calcular total de egressos por linha e no total
df_sexo <- mock_enade_censup_rais %>%
  group_by(co_curso_censup) %>%
  summarise(n_fem = sum(sexo_enade == "2"),
            n_masc = sum(sexo_enade == "1"),
            n_brancos = sum(cor_raca_fct == "Branca"),
            n_negros = sum(cor_raca_fct == "Negra"),
            .groups = "drop")

#separar dataset resumo
resumo_sexo <- df_sexo %>% dplyr::mutate(razao_cor = n_brancos/n_negros,#razão de cor
                                         razao_sexo = n_masc/n_fem)#razão de sexo


#filtrar valores NA
resumo_sexo <- resumo_sexo %>% dplyr::filter(!razao_cor == Inf)
resumo_sexo <- resumo_sexo %>% dplyr::filter(!razao_sexo == Inf)


#estabelecer grupo predominante raça
resumo_sexo <- resumo_sexo %>%
  dplyr::mutate(grupo_racial = ifelse(n_brancos >= n_negros, "Branco", "Negro")) #estabelecer grupo predominante raça

resumo_sexo <-  resumo_sexo %>%
  dplyr::mutate(grupo_sexo = ifelse(n_masc >= n_fem, "Masculino", "Feminino")) #estabelecer grupo predominante sexo


# Calcular total de egressos por linha e no total
dados <- resumo_sexo %>%
  dplyr::mutate(n_total = n_masc + n_fem,
                n_grupo_racial = case_when(
                  grupo_racial == "Branco" ~ n_brancos,
                  grupo_racial == "Negro" ~ n_negros))

# Calcular RPC por curso
dados_razao_sexo <- dados %>%
  dplyr::group_by(co_curso_censup, grupo_sexo) %>%
  dplyr::summarise(razao_sexo = sum(n_masc, na.rm = TRUE) / sum(n_fem, na.rm = TRUE),
                   .groups = "drop")

# Calcular RPC (razão padronizada de cor)
# 1. proporção de grupo racial r em cada curso
# 2. proporção do grupo racial r no total da população brasileira
proporcao_por_curso <- dados %>%
  dplyr::group_by(co_curso_censup, grupo_racial) %>%
  dplyr::summarise(egressos_grupo_racial = sum(n_grupo_racial, na.rm = TRUE),
                   egressos_total = sum(n_total, na.rm = TRUE),.groups = "drop") %>%
  dplyr::mutate(p1 = egressos_grupo_racial / egressos_total)

# proporção do grupo racial no total da população brasileira (censo de 2022)
proporcao_total <- base::data.frame(grupo_racial = c("Branco", "Negro"),
                                    p2 = c(0.43,0.557))
# Juntar e calcular RPC
razao_padrao_cor_raca <- proporcao_por_curso %>%
  dplyr::left_join(proporcao_total, by = "grupo_racial") %>%
  dplyr::mutate(razao_cor_raca = p1/p2)

dados_razao_sexo %>% dplyr::count(duplicated(co_curso_censup))

# Juntar RS e RPC em um único dataframe
razao_padrao_cor_sexo_fin <- left_join(dados_razao_sexo,
                                       razao_padrao_cor_raca,
                                       by = "co_curso_censup",
                                       keep = FALSE)


#separar coluna de categoria administrativa
col_categoria_adm <- mock_sup_curso %>%
  dplyr::select(tp_categoria_administrativa_fct,co_curso)

# Juntar RS e RPC em um único dataframe
razao_padrao_cor_sexo_fin <- left_join(razao_padrao_cor_sexo_fin,
                                       col_categoria_adm,
                                       by = c("co_curso_censup" = "co_curso"),
                                       keep = NULL)

x_lim <- c(0.0,3.0)
y_lim <- c(0.0,3.0)
y_lim
#dropar NA
razao_padrao_cor_sexo_fin <- razao_padrao_cor_sexo_fin %>%
  tidyr::drop_na(tp_categoria_administrativa_fct)


#filtrar valores inf
razao_padrao_cor_sexo_fin <- dplyr::filter(razao_padrao_cor_sexo_fin,
                                           is.finite(razao_sexo), is.finite(razao_cor_raca))  # ajuste os nomes
#gráfico
grafico_razao_sexo_raca <- razao_padrao_cor_sexo_fin %>%
  filter(razao_sexo > 0, !is.na(tp_categoria_administrativa_fct)) %>%
  ggplot2::ggplot(aes(x = razao_sexo,
                      y = razao_cor_raca,
                      shape = grupo_racial,
                      color = grupo_racial,
                      size = egressos_grupo_racial,  # tamanho variável
                      fill = NULL)) +
  ggplot2::geom_point(stroke = 0.2) +
  ggplot2::facet_wrap(~ tp_categoria_administrativa_fct,
                      scales = "fixed", ncol = 3, dir = "v") +
  # Linhas com legenda
  ggplot2::geom_hline(aes(yintercept = 1, linetype = "Razão brancos/negros = 1"), color = "black", linewidth = 0.6) +
  ggplot2::geom_vline(aes(xintercept = 1, linetype = "Razão masculino/feminino = 1"), color = "black",linewidth = 0.6) +
  # Escalas
  ggplot2::scale_linetype_manual(name = "Referência",
                                 values = c("Razão brancos/negros = 1" = "dashed", linewidth = 1,
                                            "Razão masculino/feminino = 1" = "dashed",linewidth = 1)) +

  ggplot2::scale_shape_manual(values = c("Branco" = 19, "Negro" = 19)) +
  # REMOVIDO: scale_color_manual() foi removido. Agora usará o padrão viridis global.
  ggplot2::scale_size(range = c(1, 15)) +  # ajusta intervalo de tamanho
  ggplot2::guides(size = guide_legend(override.aes = list(shape = 21,
                                                          fill = NA,
                                                          colour = "black",
                                                          alpha = 1)),# opcional: deixar símbolos da legenda de cor/forma mais visíveis
                  colour = guide_legend(override.aes = list(size = 5)),
                  shape  = guide_legend(override.aes = list(size = 5))) +
  ggplot2::scale_x_log10(labels = scales::label_number(accuracy = 0.1)) +
  ggplot2::scale_y_continuous(breaks = seq(0, 4, by = 0.2),
                              labels = scales::label_number(accuracy = 0.1)) +
  ggplot2::labs(x = "Razão de sexo (M/F)",
                y = "Razão padronizada de cor/raça (brancos/negros)",
                shape = "Grupo racial predominante",
                color = "Grupo racial predominante",
                size = "Proporção de formados",
                title = "Razões padronizadas por categoria administrativa") +
  tema_padrao +
  ggplot2::theme(legend.position = "bottom",
                 legend.title.position = "top",
                 legend.box = "horizontal",
                 legend.box.spacing = unit(0.5, "cm"),
                 panel.spacing.x = unit(2.5, "lines"),
                 panel.widths = unit(10.5, "in"))

print(grafico_razao_sexo_raca)
salvar_grafico(grafico_razao_sexo_raca, "fig_II_07_razao_sexo_raca_por_adm", "dispersao_facetado")



#Figura 8 - percentual de formados, por escolaridade dos pais e tipo de escola frequentada no ensino médio, segundo categoria administrativa da IES (n consolidado)

glimpse(mock_enade_censup_rais)

#estabelecer fatores escola no ensino médio
mock_enade_censup_rais %>% dplyr::count(qe_i17, sort = TRUE) %>%
  dplyr::mutate(percentual = n / sum(n) * 100,
                n_acumulado = cumsum(n),
                pct_acumulado = cumsum(percentual))


#
mock_enade_censup_rais$escola_em <- base::factor(mock_enade_censup_rais$qe_i17,
                                                 levels = c(1,2,3),
                                                 labels = c("Pública", "Privada", "Outra"))


#estabelecer fatores escola dos pais
mock_enade_censup_rais %>% dplyr::count(escol_pais, sort = TRUE) %>%
  dplyr::mutate(percentual = n / sum(n) * 100,
                n_acumulado = cumsum(n),
                pct_acumulado = cumsum(percentual))


#
mock_enade_censup_rais$escol_pais <- base::factor(mock_enade_censup_rais$escol_pais,
                                                  levels = c(1,2,3),
                                                  labels = c("Nenhum", "Um", "Ambos"))


# (Código de junção e criação de fator UF já foi executado acima)


#separar df escola em
df_escola <- mock_enade_censup_rais %>%
  dplyr::group_by(tp_categoria_administrativa_fct, escola_em) %>%
  dplyr::summarise(n = n(), .groups = "drop") %>%
  dplyr::group_by(tp_categoria_administrativa_fct) %>%
  dplyr::mutate(percentual = n / sum(n) * 100,
                n_acumulado = cumsum(n),
                pct_acumulado = cumsum(percentual)) %>%
  dplyr::ungroup()

glimpse(df_escola)


#Criar o gráfico
grafico_escola_em <- df_escola %>%
  ggplot(aes(x = tp_categoria_administrativa_fct, y = percentual, fill = escola_em)) +
  ggplot2::geom_bar(stat = "identity", position = "fill", width = 0.4) +
  ggplot2::coord_flip() +
  ggplot2::scale_y_continuous(labels = scales::percent) +
  labs(x = NULL, y = NULL, title = "Tipo de escola no Ensino Médio", fill = "Escola EM") + # Adicionado 'fill'
  # REMOVIDO: scale_fill_manual() foi removido. Agora usará o padrão viridis global.
  tema_padrao +
  ggplot2::theme(legend.position = "bottom",
                 legend.title = element_blank())


#separar tp_cor_raca
df_escol_pais <- mock_enade_censup_rais %>%
  dplyr::group_by(tp_categoria_administrativa_fct, escol_pais) %>%
  dplyr::summarise(n = n(), .groups = "drop") %>%
  dplyr::group_by(tp_categoria_administrativa_fct) %>%
  dplyr::mutate(percentual = n / sum(n) * 100,
                n_acumulado = cumsum(n),
                pct_acumulado = cumsum(percentual)) %>%
  dplyr::ungroup()

#gerar gráfico
grafico_escol_pais <- df_escol_pais %>%
  ggplot(aes(x = tp_categoria_administrativa_fct, y = percentual, fill = escol_pais)) +
  ggplot2::geom_bar(stat = "identity", position = "fill", width = 0.4) +
  ggplot2::coord_flip() +
  ggplot2::scale_y_continuous(labels = scales::percent) +
  ggplot2::labs(x = NULL, y = NULL, title = "Escolaridade dos pais (combinada)", fill = "Escolaridade Pais") + # Adicionado 'fill'
  # REMOVIDO: scale_fill_manual() foi removido. Agora usará o padrão viridis global.
  tema_padrao +
  ggplot2::theme(legend.position = "bottom",
                 legend.title = element_blank(),
                 axis.title.y = element_blank(),
                 axis.text.y  = element_blank(),
                 axis.ticks.y = element_blank())
#printar
print(grafico_escol_pais)

#Juntar os dois gráficos lado a lado (estão na mesma orgem por co_uf)

#difentes layouts do pachwork: https://patchwork.data-imaginist.com/articles/guides/layout.html

#juntar
grafico_escol_pais_em <- grafico_escola_em + grafico_escol_pais + plot_layout(ncol = 2) +
  patchwork::plot_annotation(caption = "Fonte: microdados do Censo da Educação Superior | Elaboração: Evakub",
                             theme = theme(plot.caption = element_text(size = 10,
                                                                       face = "italic",
                                                                       hjust = 1,
                                                                       color = "black")))

#printar
print(grafico_escol_pais_em)
salvar_grafico(grafico_escol_pais_em, "fig_II_08_perfil_escolaridade_pais_em", "combinado_horizontal")


#Figura 9 - percentual de formados por tipo de financiamento
#separar df tipo de financiamento
tibble::glimpse(mock_enade_censup_rais)

#escrever e rodar função para tipo final de financiamento
fin_nomes <- function(df, # dataframe original(x)
                      cols,# lista de colunas para tratamento
                      nome = "tipos_financiamento", #nome da nova coluna
                      rotulos = rotulos_fin, #rotulos para vetores das colunas
                      collapse = " | ") { #separador para casos com mais de 1

  rotulos <- rotulos[cols] #cola colunas de financiamento para rotulagem
  names(rotulos) <- cols #aplica rotulos
  #cria uma sub_matriz para tratar apenas as colunas listadas
  matrix_cols_fin <- as.data.frame(df[cols], stringAsFactores = FALSE)
  #aplica os parâmetos para a sub_matriz de saída
  saida_descricao <- apply(matrix_cols_fin, 1, function(x) {# notação generica, ordem x(cols sub_matriz) ~ coluna de saida
    x[is.na(x)] <- 3L # estabelece NA como 3 (nenhum) para simplificar a função
    tem1 <- which(x == 1L) # 1 = tem financimento
    if(length(tem1)>0) { # 0 = outro tipo de financiamento que não listado
      return(paste(rotulos[tem1], collapse = collapse))#rótulo específico para possui 1
    }
    if (any(x == 0L)) return("Outro tipo (não listado)")#retorna em cascata, na ordem: possui, outro tipo, não possui
    "Não possui financiamento"  # todos 3
  })

  df[[nome]] <- saida_descricao #aplica a sub_matriz ao dataframe original, adicionamento a nova coluna

  return(df) #retorna o dataset original com a nova coluna
}

#estabelecer vetor cols e rotulos
#collapsar e printar colunas para facilitar seleção e retulagem
tibble::glimpse(mock_enade_censup_rais)
cols <- mock_enade_censup_rais %>%
  dplyr::select(in_fin_reemb_fies:in_fin_naoreemb_ent_externa) %>% names()
paste(cols, collapse = "','")

cols = c("in_fin_reemb_fies","in_fin_reemb_estadual","in_fin_reemb_municipal",
         "in_fin_reemb_prog_ies","in_fin_reemb_ent_externa",
         "in_fin_naoreemb_prouni_integr","in_fin_naoreemb_prouni_parcial",
         "in_fin_naoreemb_estadual","in_fin_naoreemb_municipal",
         "in_fin_naoreemb_prog_ies","in_fin_naoreemb_ent_externa")

paste(cols, collapse = "=,")

#vetor de rótulos
rotulos_fin <- c(in_fin_reemb_fies= "FIES",
                 in_fin_reemb_estadual= "Estadual (r)",
                 in_fin_reemb_municipal= "Municipal (r)",
                 in_fin_reemb_prog_ies= "Programa IES (r)",
                 in_fin_reemb_ent_externa= "Entidade extena (r)",
                 in_fin_naoreemb_prouni_integr= "PROUNI",
                 in_fin_naoreemb_prouni_parcial= "PROUNI-parcial",
                 in_fin_naoreemb_estadual= "Estadual (nr)",
                 in_fin_naoreemb_municipal= "Municipal (nr)",
                 in_fin_naoreemb_prog_ies= "Programa IES (nr)",
                 in_fin_naoreemb_ent_externa = "Entidade extena (nr)")

#rodar
mock_enade_censup_rais <- fin_nomes(mock_enade_censup_rais, cols = cols,
                                    nome = "tipo_finan_geral", rotulos = rotulos_fin)
#verificar
tibble::glimpse(mock_enade_censup_rais)
mock_enade_censup_rais %>% dplyr::count(tipo_finan_geral) %>%
  dplyr::mutate(percentual = n / sum(n) * 100,
                n_acumulado = cumsum(n),
                pct_acumulado = cumsum(percentual)) %>%
  dplyr::arrange(desc(percentual)) %>% base::print(n = Inf)

#criar coluna de contrle e coluna final
mock_enade_censup_rais <- mock_enade_censup_rais %>%
  dplyr::mutate(controle_tp_finan = str_detect(tipo_finan_geral, fixed("|"))) %>%
  dplyr::mutate(tipo_finan_geral_fin =
                  ifelse(controle_tp_finan == TRUE, "Mais de um", tipo_finan_geral)) %>%
  dplyr::mutate(controle_tp_finan_2 = str_detect(tipo_finan_geral, fixed("nr"))) %>%
  dplyr::mutate(tipo_finan_modal =
                  ifelse(controle_tp_finan_2 == TRUE, "Não reembolsável", "Reembolsável"))


# 1. Preparar os dados base
df_finan_plot <- mock_enade_censup_rais %>%
  # Se quiser incluir "Não possui financiamento", comente ou delete a linha abaixo
  # dplyr::filter(in_financiamento_estudantil == 1) %>%
  dplyr::select(tp_categoria_administrativa_fct, tipo_finan_geral_fin,
                tipo_finan_modal) %>%
  dplyr::rename(tipo = tipo_finan_geral_fin,
                modalidade = tipo_finan_modal,
                categoria_ies = tp_categoria_administrativa_fct) %>% # Renomeia para 'tipo'
  tidyr::drop_na(categoria_ies, tipo, modalidade) # Remove NAs

#separar df para financiamento reembolsável
df_finan_plot_reemb <- df_finan_plot %>%
  dplyr::filter(modalidade == "Reembolsável" & categoria_ies !="Pública Federal") %>%
  dplyr::group_by(categoria_ies, tipo) %>%
  dplyr::summarise(n = n(), .groups = "drop") %>%
  dplyr::mutate(percentual = n / sum(n) * 100,
                n_acumulado = cumsum(n),
                pct_acumulado = cumsum(percentual)) %>%
  dplyr::ungroup()

glimpse(df_finan_plot_reemb)

#estabelecer ordem de fatores para plotagem blank() eixos do segundo gráfico
df_finan_plot_reemb %>% count(categoria_ies, sort = TRUE)
#
df_finan_plot_reemb$categoria_ies <- factor(df_finan_plot_reemb$categoria_ies,
                                             levels = c("Privada com fins lucrativos",
                                                        "Privada sem fins lucrativos",
                                                        "Públicas(outras)"))


#Criar o gráfico de Sexo
grafico_tp_finan_reemb <- df_finan_plot_reemb %>%
  ggplot(aes(x = categoria_ies, y = percentual, fill = tipo)) +
  ggplot2::geom_bar(stat = "identity", position = "fill", width = 0.6) +
  ggplot2::coord_flip() +
  ggplot2::scale_y_continuous(labels = scales::percent) +
  labs(x = NULL, y = NULL, title = "Financiamento Reembolsável", fill = "tipo") + # Adicionado 'fill = "Sexo"'
  # REMOVIDO: scale_fill_viridis_d() explícito removido. Usará o padrão global.
  tema_padrao +
  theme(legend.position = "bottom")

print(grafico_tp_finan_reemb)

#separar df para financiamento não reembolsável
df_finan_plot_nreemb <- df_finan_plot %>%
  dplyr::filter(modalidade == "Não reembolsável") %>%
  dplyr::group_by(categoria_ies, tipo) %>%
  dplyr::summarise(n = n(), .groups = "drop") %>%
  dplyr::mutate(percentual = n / sum(n) * 100,
                n_acumulado = cumsum(n),
                pct_acumulado = cumsum(percentual)) %>%
  dplyr::ungroup()

glimpse(df_finan_plot_nreemb)

#estabelecer ordem de fatores para plotagem blank() eixos do segundo gráfico
df_finan_plot_nreemb %>% count(categoria_ies, sort = TRUE)
#
df_finan_plot_nreemb$categoria_ies <- factor(df_finan_plot_nreemb$categoria_ies,
                                             levels = c("Privada com fins lucrativos",
                                                        "Privada sem fins lucrativos",
                                                        "Públicas(outras)"))


#gerar gráfico de Cor/Raça
grafico_tp_finan_nreemb <- df_finan_plot_nreemb %>%
  ggplot(aes(x = categoria_ies, y = percentual, fill = tipo)) +
  ggplot2::geom_bar(stat = "identity", position = "fill", width = 0.6) +
  ggplot2::coord_flip() +
  ggplot2::scale_y_continuous(labels = scales::percent) +
  ggplot2::labs(x = NULL, y = NULL, title = "Financiamento não Reembolsável", fill = "tipo") + # Adicionado 'fill = "tipo"'
  # REMOVIDO: scale_fill_viridis_d() explícito removido. Usará o padrão global.
  tema_padrao +
  ggplot2::theme(legend.position = "bottom",
                 legend.title = element_blank(),
                 axis.title.y = element_blank(),
                 axis.text.y  = element_blank(),
                 axis.ticks.y = element_blank())

#printar
print(grafico_tp_finan_nreemb)

#Juntar os dois gráficos
grafico_tipos_finan <- grafico_tp_finan_reemb + grafico_tp_finan_nreemb + plot_layout(ncol = 2) +
  patchwork::plot_annotation(caption = "Fonte: microdados do Censo da Educação Superior | Elaboração: Evakub",
                             theme = theme(plot.caption = element_text(size = 10, face = "italic", hjust = 1)))

#printar
print(grafico_tipos_finan)
salvar_grafico(grafico_tipos_finan, "fig_II_09_tipos_financiamento", "combinado_horizontal")



#Figura 10 - grafico de linha com percentual de formados acumulado por ano por grupo de renda e escolaridade dos pais com ou sem auxilio social durante a graduação – IES privadas (n consolidado)
glimpse(mock_enade_censup_rais)

#dataset para tipo de financiamento reembolsável
df_renda_escola <- mock_enade_censup_rais %>%
  dplyr::group_by(nu_ano_censo, tp_categoria_administrativa_fct) %>%
  dplyr::select(nu_ano_censo, tp_categoria_administrativa_fct,
                renda_familiar) %>%
  dplyr::collect() %>% tidyr::pivot_longer(cols = c(renda_familiar),
                                           names_to = "variavel",
                                           values_to = "tipo")


#separar percentuais
df_renda_escola_long <- df_renda_escola %>%
  dplyr::group_by(nu_ano_censo, tp_categoria_administrativa_fct,variavel,tipo) %>%
  dplyr::summarise(n = n(), .groups = "drop") %>%
  dplyr::group_by(tp_categoria_administrativa_fct) %>%
  dplyr::mutate(percentual = n / sum(n) * 100,
                n_acumulado = cumsum(n),
                pct_acumulado = cumsum(percentual)) %>%
  dplyr::ungroup()


mock_enade_censup_rais %>% dplyr::count(renda_familiar)
#gráfico com wrap
grafico_renda_familiar <- df_renda_escola_long %>%
  ggplot(aes(x = nu_ano_censo, y = percentual, color = tipo)) +
  ggplot2::geom_point(size = 2.5,shape = 18, alpha = 2,show.legend = FALSE) + #
  ggplot2::geom_line(linewidth = 1, linetype = "solid", show.legend = TRUE) + #expessura tipo da linha
  ggplot2::facet_wrap(~tp_categoria_administrativa_fct,
                      scales = "fixed", #escalas fixas para a faceta
                      dir = "h", #direção da faceta (h ou v)
                      strip.position = "top", #posição dos rótulos
                      drop = TRUE,
                      ncol = 2) +
  # REMOVIDO: scale_color_manual() foi removido. Agora usará o padrão viridis global.
  ggplot2::scale_x_continuous(breaks = seq(2012,2019, by = 1))+
  ggplot2::scale_y_continuous(breaks = seq(0, max(df_renda_escola_long$percentual),
                                           by = 1.5),
                              labels = scales::label_comma(big.mark = ".",
                                                           decimal.mark = ",")) +
  ggplot2::labs(x = "Ano do censo", y = "(%)",
                color = "Faixas de renda",
                caption = "Fonte: microdados do Censo da Educação Superior | Elaboração: Evakub",
                title = "Evolução do percentual de formados por faixa de renda") +
  tema_padrao +
  ggplot2::theme(legend.position = "bottom",
                 legend.justification = "center",
                 axis.text.x = element_text(size = 7),
                 panel.spacing = grid::unit(1, "lines"),
                 panel.widths = grid::unit(11, "in"),
                 panel.heights = grid::unit(6, "in"),
                 panel.spacing.y = grid::unit(0.5, "in"),
                 panel.spacing.x = grid::unit(0.5, "in"))


print(grafico_renda_familiar)
salvar_grafico(grafico_renda_familiar, "fig_II_10_evolucao_renda_familiar", "padrao_facetado")


# (Script original tinha print/save duplicado, foi removido)
#Figura 11 - percentual de formados por tipo de financiamento (IES privada – n total) e escolaridade dos pais – privados com fins lucrativos (n consolidado)
#criar coluna de contrle e coluna final
# (Sem código para esta figura no script original)

#Figura 12 - percentual de formados com ou sem atividade extracurricular durante a graduação – privadas com fins lucrativos (n consolidado)
# CORREÇÃO FINAL: Usando o nome da coluna confirmado "in_atividade_extracurricular"
df_extracurricular_privada <- mock_enade_censup_rais %>%
  filter(tp_categoria_administrativa_fct == "Privada com fins lucrativos") %>%
  mutate(atividade_fct = factor(in_atividade_extracurricular,
                                levels = c(1, 0),
                                labels = c("Com Atividade", "Sem Atividade"))) %>%
  filter(!is.na(atividade_fct)) %>%
  group_by(atividade_fct) %>%
  summarise(n = n(), .groups = "drop") %>%
  mutate(percentual = n / sum(n) * 100)

# Gráfico
grafico_extracurricular_privada <- df_extracurricular_privada %>%
  ggplot(aes(x = percentual, y = atividade_fct, fill = atividade_fct)) +
  geom_col(show.legend = FALSE, width = 0.3) +
  scale_x_continuous(labels = scales::percent_format(scale = 1)) +
  # REMOVIDO: scale_fill_manual() foi removido. Agora usará o padrão viridis global.
  labs(title = "Atividade Extracurricular em IES Privadas com Fins Lucrativos",
       x = "Proporção de formados",
       y = "Participação em Atividade Extracurricular") +
    tema_padrao

print(grafico_extracurricular_privada)


salvar_grafico(grafico_extracurricular_privada, "fig_II_12_extracurricular_privada", "default")


#Figura 13 - percentual de formados por tipo de ingresso (com ou sem AF) nas IES públicas (n consolidado)
# Filtrar e preparar os dados
# CORREÇÃO: Trocando 'tp_ingresso_acao_afirmativa' por 'in_reserva_vagas'
df_ingresso_publica <- mock_enade_censup_rais %>%
  filter(tp_categoria_administrativa_fct %in% c("Pública Federal", "Públicas(outras)")) %>%
  mutate(ingresso_fct = factor(in_reserva_vagas,
                               levels = c(1, 0),
                               labels = c("Por Reserva de Vagas", "Ampla Concorrência"))) %>%
  filter(!is.na(ingresso_fct)) %>%
  group_by(tp_categoria_administrativa_fct, ingresso_fct) %>%
  summarise(n = n(), .groups = "drop") %>%
  group_by(tp_categoria_administrativa_fct) %>%
  mutate(percentual = n / sum(n) * 100) %>%
  ungroup()

# Gráfico
grafico_ingresso_publica <- df_ingresso_publica %>%
  ggplot(aes(x = percentual, y = tp_categoria_administrativa_fct, fill = ingresso_fct)) +
  geom_col(show.legend = TRUE, width = 0.3, position = "fill") +
   # REMOVIDO: scale_fill_manual() foi removido. Agora usará o padrão viridis global.
  scale_x_continuous(labels = scales::percent_format()) +
  labs(title = "Modalidade de Ingresso em IES Públicas",
       x = "Percentual de Formados", y = "Categoria da IES",
       fill = "Modalidade de Ingresso") +
  tema_padrao + # Adiciona o seu tema padrão
  theme(        # Adiciona mais personalizações com o sinal de +
    legend.position = "bottom",
    legend.title = element_blank(),
    title = element_text(size = 8, face = "bold"))

print(grafico_ingresso_publica)
salvar_grafico(grafico_ingresso_publica, "fig_II_13_acao_afirmativa_publica", "default")

#Figura 14 - percentual de formados com ou sem atividade extracurricular durante a gradução – IES públicas (n consolidado)
# CORREÇÃO: Usando o nome completo da coluna "in_atividade_extracurricular"
df_extracurricular_publica <- mock_enade_censup_rais %>%
  filter(tp_categoria_administrativa_fct %in% c("Pública Federal", "Públicas(outras)")) %>%
  mutate(atividade_fct = factor(in_atividade_extracurricular, levels = c(1, 0), labels = c("Com Atividade", "Sem Atividade"))) %>%
  filter(!is.na(atividade_fct)) %>%
  group_by(tp_categoria_administrativa_fct, atividade_fct) %>%
  summarise(n = n(), .groups = "drop") %>%
  group_by(tp_categoria_administrativa_fct) %>%
  mutate(percentual = n / sum(n) * 100) %>%
  ungroup()
# library(viridis) # Já carregada
# Gráfico
grafico_extracurricular_publica <- df_extracurricular_publica %>%
  ggplot(aes(x = percentual, y = tp_categoria_administrativa_fct, fill = atividade_fct)) +
  geom_col(show.legend = TRUE, width = 0.3, position = "fill") +
  # REMOVIDO: scale_fill_manual() foi removido. Agora usará o padrão viridis global.
  scale_x_continuous(labels = scales::percent_format()) +
  labs(title = "Participação em Atividade Extracurricular em IES Públicas",
       x = "Percentual de Formados", y = "Categoria da IES",
       fill = "Participação") +
  tema_padrao +
  theme(        # Adiciona mais personalizações com o sinal de +
    legend.position = "bottom",
    axis.title.y = element_blank(),
    title = element_text(size = 8, face = "bold"),
    axis.text.y = element_blank(),
    legend.title = element_blank())


print(grafico_extracurricular_publica)
salvar_grafico(grafico_extracurricular_publica, "fig_II_14_extracurricular_publica", "default")

#Figura 15 - percentual de formados com ou sem auxilio social – IES públicas (n consolidado)
# CORREÇÃO: Usando o nome completo da coluna "in_atividade_extracurricular"
# Filtrar e preparar os dados
# CORREÇÃO: Trocando 'in_auxilio_social' por 'in_apoio_social'
df_auxilio_publica <- mock_enade_censup_rais %>%
  filter(tp_categoria_administrativa_fct %in% c("Pública Federal", "Públicas(outras)")) %>%
  mutate(auxilio_fct = factor(in_apoio_social,
                              levels = c(1, 0),
                              labels = c("Recebeu Apoio", "Não Recebeu Apoio"))) %>%
  filter(!is.na(auxilio_fct)) %>%
  group_by(tp_categoria_administrativa_fct, auxilio_fct) %>%
  summarise(n = n(), .groups = "drop") %>%
  group_by(tp_categoria_administrativa_fct) %>%
  mutate(percentual = n / sum(n) * 100) %>%
  ungroup()

# Gráfico
grafico_auxilio_publica <- df_auxilio_publica %>%
  ggplot(aes(x = percentual, y = tp_categoria_administrativa_fct, fill = auxilio_fct)) +
  geom_col(show.legend = TRUE, width = 0.3, position = "fill") +
  scale_x_continuous(labels = scales::percent_format()) +
  # REMOVIDO: scale_fill_manual() foi removido. Agora usará o padrão viridis global.
  labs(title = "Recebimento de Apoio Social em IES Públicas",
       x = "Percentual de Formados", y = "Categoria da IES",
       fill = "Situação") +
  tema_padrao +
  theme(        # Adiciona mais personalizações com o sinal de +
    legend.position = "bottom",
    axis.title.y = element_blank(),
    title = element_text(size = 8, face = "bold"),
    axis.text.y = element_blank(),
    legend.title = element_blank())


print(grafico_auxilio_publica)
salvar_grafico(grafico_auxilio_publica, "fig_II_15_auxilio_social_publica", "default")
#juntar tudo no patchwork
# 3 em uma linha
p_row <- (grafico_ingresso_publica| grafico_auxilio_publica | grafico_extracurricular_publica) +
  patchwork::plot_annotation(caption = "Fonte: microdados do Censo da Educação Superior | Elaboração: Evakub")+
  plot_layout(heights = 0.5)

salvar_grafico(p_row, "fig_II_15abc_combinado_publicas", "combinado_horizontal")
print(p_row)



#Figura 16 - percentual de formados com ou sem atividade extracurricular durante a graduação e categoria administrativa da IES (n consolidado)
# Preparar os dados
# CORREÇÃO: Usando o nome completo da coluna "in_atividade_extracurricular"
df_extracurricular_todas <- mock_enade_censup_rais %>%
  mutate(atividade_fct = factor(in_atividade_extracurricular, levels = c(1, 0), labels = c("Com Atividade", "Sem Atividade"))) %>%
  filter(!is.na(atividade_fct)) %>%
  group_by(tp_categoria_administrativa_fct, atividade_fct) %>%
  summarise(n = n(), .groups = "drop") %>%
  group_by(tp_categoria_administrativa_fct) %>%
  mutate(percentual = n / sum(n) * 100) %>%
  ungroup()

# Gráfico
grafico_extracurricular_todas <- df_extracurricular_todas %>%
  ggplot(aes(x = percentual, y = fct_reorder(tp_categoria_administrativa_fct, n, .fun = sum), fill = atividade_fct)) +
  geom_col(show.legend = TRUE, width = 0.6, position = "fill") +
  # REMOVIDO: scale_fill_manual() foi removido. Agora usará o padrão viridis global.
  scale_x_continuous(labels = scales::percent_format()) +
  labs(title = "Participação em Atividade Extracurricular por Categoria de IES",
       x = "Percentual de Formados", y = "Categoria da IES",
       fill = "Participação") +
  tema_padrao +
  theme(        # Adiciona mais personalizações com o sinal de +
    legend.position = "bottom"
  )

print(grafico_extracurricular_todas)
salvar_grafico(grafico_extracurricular_todas, "fig_II_16_extracurricular_todas_ies", "default")

#Figura 17 - percentual de formados com ou sem auxilio social durante por cor/raçã, tipo de escola no ensino médio e faixa de renda familiar média declarada – IES públicas (n consolidado)
# Filtrar e preparar os dados

# CORREÇÃO: Trocando 'in_auxilio_social' por 'in_apoio_social'
df_auxilio_detalhado <- mock_enade_censup_rais %>%
  filter(tp_categoria_administrativa_fct %in% c("Pública Federal", "Públicas(outras)")) %>%
  mutate(auxilio_fct = factor(in_apoio_social, levels = c(1, 0), labels = c("Com Apoio", "Sem Apoio"))) %>%
  filter(!is.na(auxilio_fct), !is.na(renda_familiar), !is.na(cor_raca_fct), !is.na(escola_em)) %>%
  group_by(renda_familiar, cor_raca_fct, escola_em, auxilio_fct) %>%
  summarise(n = n(), .groups = "drop") %>%
  group_by(renda_familiar, cor_raca_fct, escola_em) %>%
  mutate(percentual = n / sum(n)) %>%
  ungroup() %>%
  filter(auxilio_fct == "Com Apoio") # Manter apenas a barra de interesse para não poluir


#labels para o grid do gráfico
lab_rows <- function(x) paste0(x,"(SM)")
lab_cols <- function(x) paste0("Cor/raça: ", x)

# Gráfico
grafico_auxilio_detalhado <- df_auxilio_detalhado %>%
  ggplot(aes(x = percentual, y = escola_em, fill = escola_em)) +
  geom_col(show.legend = FALSE) +
  facet_grid(renda_familiar ~ cor_raca_fct,
             labeller = labeller(renda_familiar = lab_rows,
                                 cor_raca_fct = lab_cols)) +
  scale_x_continuous(labels = scales::percent_format(accuracy = 1)) +
  # REMOVIDO: scale_fill_manual() foi removido. Agora usará o padrão viridis global.
  labs(title = "Percentual de Alunos que Receberam Apoio Social em IES Públicas",
       subtitle = "Detalhado por Renda, Cor/Raça e Tipo de Escola no Ensino Médio",
       x = "Percentual de Formados com Apoio", y = "Escola no Ensino Médio") +
  tema_padrao +
  ggplot2::theme(legend.position = "bottom",
                 legend.justification = "center",
                 axis.text.x = element_text(size = 9),
                 panel.spacing = grid::unit(0.1, "in"),#ajustes gerais para melhorar representação facetada
                 strip.switch.pad.grid = unit(0.1, "in"),#ajustes gerais para melhorar representação facetada
                 panel.widths = grid::unit(10, "in"),#ajustes gerais para melhorar representação facetada
                 panel.heights = grid::unit(6, "in"),#ajustes gerais para melhorar representação facetada
                 strip.text.y.left = element_text(size = 7),  # se usar switch="y"
                 strip.text.y.right = element_text(size = 10),# se usar switch="y"
                 panel.spacing.y = grid::unit(0.1, "in"),
                 panel.spacing.x = grid::unit(0.1, "in"))



print(grafico_auxilio_detalhado)
salvar_grafico(grafico_auxilio_detalhado, "fig_II_17_auxilio_social_detalhado_publica", "padrao_facetado")

# --- FIM DO BLOCO II ---

####Bloco III – Desempenho: análise de três ciclos do Enade (2012, 2015 e 2018)####

#Figura 1 - percentual do n total e n consolidado de atendentes com presença e resultado válidos para o componente específico (CE) e de formação geral (GE) do Enade por tipo de IES (n total)
#Preparar os dados: calcular o total de alunos e o total de alunos com prova válida por tipo de IES
df_validos_enade <- mock_enade_censup_rais %>%
  # Garantir que a coluna de presença seja numérica para a contagem
  mutate(tp_pr_ger = as.numeric(tp_pr_ger)) %>%
  group_by(tp_categoria_administrativa_fct) %>%
  summarise(n_total = n(),
            n_validos = sum(tp_pr_ger == 555 & nt_fg > 0 & nt_ce > 0, na.rm = TRUE),
            .groups = "drop") %>%
  mutate(percentual_validos = (n_validos / n_total) * 100,
    percentual_invalidos = 100 - percentual_validos)

# Gráfico
grafico_validos_enade <- df_validos_enade %>%
  ggplot(aes(x = percentual_validos,
             y = fct_reorder(tp_categoria_administrativa_fct, percentual_validos),
             fill = tp_categoria_administrativa_fct)) +
  geom_col(show.legend = FALSE,width = 0.3) +
  geom_text(aes(label = paste0(round(percentual_validos, 1), "%")), hjust = -0.2) +
  geom_col(show.legend = FALSE, width = 0.3, position = "fill") +
  # REMOVIDO: scale_fill_manual() foi removido. Agora usará o padrão viridis global.
  scale_x_continuous(limits = c(0, 100), labels = scales::percent_format(scale = 1)) +
  labs( title = "Percentual de Participantes com Prova Válida no Enade",
        subtitle = "Por Categoria Administrativa da IES",
        x = "Percentual de Atendentes Válidos",
        y = "Categoria da IES") +
  tema_padrao +
  theme(plot.subtitle = element_text(hjust = 0.5)) # LINHA ADICIONADA PARA CENTRALIZAR

print(grafico_validos_enade)
salvar_grafico(grafico_validos_enade, "fig_III_01_percentual_presentes_enade", "default")
#Figura 2 - dispersão de atendentes com presença e resultado válidos para o componente específico (CE) e de formação geral (GE) do Enade por tipo de IES (n total) e unidade da federação (n consolidado)

# Preparar os dados (o mesmo de antes)
df_dispersao_enade <- mock_enade_censup_rais %>%
  tidyr::drop_na(nt_fg, nt_ce) %>%
  mutate(across(c(nt_fg, nt_ce), as.numeric)) %>%
  filter(tp_pr_ger == 555 & nt_fg > 0 & nt_ce > 0)%>%
  mutate(z_nota_fg = scale(nt_fg),
         z_nota_ce = scale(nt_ce))


# Gráfico com geom_hex
grafico_dispersao_hex <- df_dispersao_enade %>%
  ggplot(aes(x = z_nota_fg, y = z_nota_ce)) +
  # Usamos geom_hex em vez de geom_point
  geom_hex(bins = 50, show.legend = FALSE) +
  # MANTIDO: scale_fill_gradient() é para dados contínuos (densidade), não conflita.
  scale_fill_gradient(low = "#D6EAF8", high = "#ff7f00",
                      guide = "colourbar", space = "Lab"
  ) +
  facet_wrap(~ tp_categoria_administrativa_fct, ncol = 2) +
  labs(
    title = "Densidade das Notas do Enade (Formação Geral vs. Componente Específico)",
    subtitle = "Agrupado por Categoria Administrativa da IES",
    x = "Nota de Formação Geral (FG)",
    y = "Nota do Componente Específico (CE)",
    fill = "Contagem de Alunos"
  ) +
  tema_padrao +
  theme(
    legend.position = "bottom",
    plot.subtitle = element_text(hjust = 0.5),
    panel.spacing = unit(1, "lines"))


print(grafico_dispersao_hex)
salvar_grafico(grafico_dispersao_hex, "fig_III_02_dispersao_notas_enade_hex", "padrao_facetado")


#Figura 3 - curva de desempenho do componente específico de de formação geral por tipo de IES (n consolidado)
#estabelecer dataset com z_score
enade_long <- mock_enade_censup_rais %>%
  dplyr::mutate(across(c(nt_obj_fg, nt_dis_fg, nt_obj_ce, nt_dis_ce, nt_ger), as.numeric)) %>%
  dplyr::filter(tp_pr_ger == 555) %>%
  # Adicionando filtro de notas válidas aqui para simplificar
  filter(nt_ger > 0, nt_obj_ce > 0, nt_dis_ce > 0, nt_dis_fg > 0) %>%
  group_by(tp_categoria_administrativa_fct) %>%
  tidyr::pivot_longer(cols = c(nt_ger, nt_obj_ce, nt_dis_ce, nt_dis_fg),
                      names_to = "componente",
                      values_to = "nota") %>%
  group_by(componente) %>%
  mutate(z_nota = scale(nota))


#mudar rotulos
enade_long <- enade_long %>%
  dplyr::mutate(componente = case_when(componente == "nt_dis_ce" ~ "Nota Dissertativa (CE)",
                                       componente == "nt_dis_fg" ~ "Nota Dissertativa (FG)",
                                       componente == "nt_obj_ce" ~ "Nota Objetiva (CE)",
                                       componente == "nt_ger" ~ "Nota Final"))



#separar medianas
medianas <- enade_long %>%
  group_by(componente) %>%
  summarise(mediana = median(z_nota, na.rm = TRUE))

# 1. Definir os 4 níveis de componente de dados
# (Ordem dos labels do seu scale_color_manual original)
componente_levels <- c("Nota Dissertativa (CE)", "Nota Dissertativa (FG)",
                       "Nota Objetiva (CE)", "Nota Final")

# 2. Gerar 4 cores viridis usando os seus parâmetros padrão
# (É preciso que a library 'viridis' esteja carregada)
viridis_colors <- viridis::viridis(
  n = 4,
  option = "viridis",
  begin = 0.4,
  end = 0.9,
  direction = -1
  # O 'alpha' será aplicado no 'geom' abaixo
)

# 3. Criar a nova paleta de cores nomeada
# Atribui as 4 cores viridis aos 4 componentes
names(viridis_colors) <- componente_levels

# Adiciona a cor preta para a "Curva Normal"
paleta_hibrida <- c(
  viridis_colors,
  "Curva Normal" = "black"
)


#labels para o grid do gráfico
lab_rows <- function(x) paste0("Escore: ",x)
lab_cols <- function(x) paste0("IES: ", x)




# 2) Garanta fator com níveis esperados
enade_long <- enade_long %>%
  dplyr::mutate(componente = factor(componente, levels = componente_levels))


#separar medianas
medianas <- enade_long %>%
  group_by(componente) %>%
  summarise(mediana = median(z_nota, na.rm = TRUE))

glimpse(enade_long)
#gráfico de visualização
grafico_desempenho_enade <- enade_long %>%
  ggplot(aes(x = z_nota, color = componente, show.legend = FALSE)) +
  # Adicionado alpha = 0.8 aqui, conforme seu padrão
  stat_density(geom = "line", linewidth = 0.6, position = "identity", alpha = 0.8) +
  stat_function(fun = dnorm, args = list(mean = 0, sd = 1),
                aes(color = "Curva Normal"), linetype = "dashed",
                linewidth = 1, xlim = c(-2.5, 2.5), show.legend = TRUE) +
  # Adicionado alpha = 0.8 aqui
  geom_vline(data = medianas, aes(xintercept = mediana, color = componente),
             linetype = "solid", linewidth = 0.6, show.legend = FALSE, alpha = 0.8) +
  #facet_wrap(~ tp_categoria_administrativa_fct, ncol = 2) +
  facet_grid(cols = vars(componente),
             rows = vars(tp_categoria_administrativa_fct),
             as.table = FALSE,
             labeller = labeller(componente = lab_rows,
                                 tp_categoria_administrativa_fct = lab_cols),
             switch = "both") +

  # MODIFICADO: A linha 'values' agora usa a nova 'paleta_hibrida'
  scale_color_manual(values = paleta_hibrida, # <-- AQUI A MUDANÇA
                     labels = c("Curva Normal" = "Curva Normal (teórica")) +

  #guides(colour = guide_legend(nrow = 3, override.aes = list(fill = NA))) +
  labs(x = "Z-Score da Nota", y = "Densidade",
       title = "Distribuição Padronizada por Componente da Nota do Enade",
       caption = "Fonte: Microdados do Enade | Elaboração: Evakub") +
  tema_padrao +
  ggplot2::theme(legend.position = "none",
                 axis.text.x = element_text(size = 9),
                 panel.spacing = grid::unit(0.1, "in"),#ajustes gerais para melhorar representação facetada
                 strip.switch.pad.grid = unit(0.1, "in"),#ajustes gerais para melhorar representação facetada
                 panel.widths = grid::unit(11, "in"),#ajustes gerais para melhorar representação facetada
                 panel.heights = grid::unit(6, "in"),#ajustes gerais para melhorar representação facetada
                 strip.text.y.right =element_text(size = 6),
                 strip.text.y.left =  element_text(size = 6),
                 strip.text.x.bottom =  element_text(size = 6),
                 panel.spacing.y = grid::unit(0.3, "in"),
                 panel.spacing.x = grid::unit(0.3, "in"))

print(grafico_desempenho_enade)
salvar_grafico(grafico_desempenho_enade, "fig_III_03_desempenho_enade", "padrao_facetado")

#Figura 4 - razão turma/curso, formados/funções docentes doutores, formados/funções docentes com DE, por tipo de IES do quartil com pior desempenho no componente específico (CE) e de formação geral (GE) (n consolidado
# --- PASSO 1: Identificar os cursos do quartil com pior desempenho ---
df_desempenho <- mock_enade_censup_rais %>%
  mutate(across(c(nt_fg, nt_ce), as.numeric)) %>%
  filter(tp_pr_ger == 555 & nt_fg > 0 & nt_ce > 0) %>%
  mutate(desempenho_total = nt_fg + nt_ce)

limite_quartil_inferior <- quantile(df_desempenho$desempenho_total, 0.25, na.rm = TRUE)

alunos_pior_quartil <- df_desempenho %>%
  filter(desempenho_total <= limite_quartil_inferior)

cursos_pior_quartil_ids <- unique(alunos_pior_quartil$co_curso_censup)


# --- PASSO 2: Preparar os dados e calcular as razões para esses cursos ---
formados_por_curso <- alunos_pior_quartil %>%
  group_by(co_curso_censup) %>%
  summarise(n_formados = n(), .groups = "drop")

# Contagem de docentes com o nome da coluna e o código de Doutorado corrigidos
docentes_por_curso <- mock_docente_final %>%
  group_by(co_curso) %>%
  summarise(n_doutores = sum(tp_escolaridade == 5, na.rm = TRUE), # CORREÇÃO FINAL: Usando 'tp_escolaridade' e o código 5 para Doutorado.
            n_doutores = sum(tp_escolaridade == 5, na.rm = TRUE),
            n_de = sum(tp_regime_trabalho == 1, na.rm = TRUE),
            .groups = "drop")

dados_ratios_cursos <- mock_sup_curso %>%
  filter(co_curso %in% cursos_pior_quartil_ids) %>%
  left_join(formados_por_curso, by = c("co_curso" = "co_curso_censup")) %>%
  left_join(docentes_por_curso, by = "co_curso") %>%
  mutate(across(c(n_formados, n_doutores, n_de), ~replace_na(., 0)))


# --- PASSO 3: Agregar por tipo de IES e calcular as razões finais ---
dados_ratios_agregados <- dados_ratios_cursos %>%
  group_by(tp_categoria_administrativa_fct) %>%
  summarise(total_turmas = sum(num_turmas_curso, na.rm = TRUE),
            total_cursos = n(),
            total_formados = sum(n_formados, na.rm = TRUE),
            total_doutores = sum(n_doutores, na.rm = TRUE),
            total_de = sum(n_de, na.rm = TRUE),
            .groups = "drop") %>%
  mutate(`Turmas / Curso` = total_turmas / total_cursos,
         `Formados / Doutores` = ifelse(total_doutores == 0, 0, total_formados / total_doutores),
         `Formados / Docentes DE` = ifelse(total_de == 0, 0, total_formados / total_de))

# (O código de preparação de dados dos Passos 1, 2 e 3 permanece o mesmo)
# --- PASSO 4: Criar o Gráfico (com ajustes) ---
dados_plot_longo <- dados_ratios_agregados %>%
  select(tp_categoria_administrativa_fct, `Turmas / Curso`, `Formados / Doutores`, `Formados / Docentes DE`) %>%
  pivot_longer( cols = -tp_categoria_administrativa_fct,
                names_to = "tipo_razao",
                values_to = "valor")

grafico_razoes_desempenho <- dados_plot_longo %>%
  ggplot(aes(x = tp_categoria_administrativa_fct, y = valor, fill = tp_categoria_administrativa_fct)) +
  geom_col(show.legend = FALSE, width = 0.3) +
  facet_wrap(~ tipo_razao, scales = "free_y", ncol = 1) +
  geom_text(aes(label = round(valor, 2)), vjust = -0.3, size = 3.5) +
  # Ajuste para os números não serem cortados
  scale_y_continuous(labels = scales::percent_format(scale = 1)) +
  # Ajuste para quebrar o texto do eixo X (e não inclinar)
  scale_x_discrete(labels = function(x) stringr::str_wrap(x, width = 15)) +
  # REMOVIDO: scale_fill_manual() foi removido. Agora usará o padrão viridis global.
  labs( title = "Análise de Razões para Cursos no Quartil de Pior Desempenho no Enade",
        x = "Categoria Administrativa da IES",
        y = "Valor da Razão",
        caption = "Fonte: Microdados do Enade | Elaboração: Evakub") +
  tema_padrao
# GARANTIDO: A linha "theme(axis.text.x = ...)" que inclinava o texto foi removida.
print(grafico_razoes_desempenho)
salvar_grafico(grafico_razoes_desempenho, "fig_III_04_razoes_pior_quartil", "padrao_facetado")

# --- FIM DO BLOCO III ---

####BLOCO IV: mercado de trabalho formal do psicólogo no Brasil####

#Figura 1 - percentual de ocupados e não ocupados no mercado de trabalho formal por tipo de categoria administrativa da IES (n consolidado) em 2017 e 2022,

# Preparar os dados
df_ocupacao_ies <- mock_enade_censup_rais %>%
  # Filtrar para os anos de interesse
  filter(ano %in% c(2017, 2022)) %>%
  # Criar uma variável categórica para o status de emprego
  mutate(status_emprego = factor(vinculo_ativo_3112,
                                 levels = c(1, 0),
                                 labels = c("Ocupado", "Não Ocupado"))) %>%
  # Contar o número de formados por ano, IES e status
  group_by(ano, tp_categoria_administrativa_fct, status_emprego) %>%
  summarise(n = n(), .groups = "drop") %>%
  # Calcular o percentual dentro de cada grupo de IES e ano
  group_by(ano, tp_categoria_administrativa_fct) %>%
  mutate(percentual = n / sum(n)) %>%
  ungroup()

# Gráfico
grafico_ocupacao_ies <- df_ocupacao_ies %>%
  ggplot(aes(x = percentual, y = tp_categoria_administrativa_fct, fill = status_emprego)) +
  geom_col(position = "fill", width = 0.6) +
  # Faceta para separar os anos
  facet_wrap(~ ano) +
  scale_x_continuous(labels = scales::percent_format()) +
  labs(  title = "Status de Ocupação dos Formados em 2017 e 2022",
         subtitle = "Por Categoria Administrativa da IES de Formação",
         x = "Percentual de Formados",
         y = "Categoria da IES",
         fill = "Status no Mercado Formal",
         caption = "Fonte: Microdados do Censo de Educação Superior/RAIS | Elaboração: Evakub") +
  tema_padrao +
  theme(legend.position = "bottom",
        plot.subtitle = element_text(hjust = 0.5),
        strip.text = element_blank())

print(grafico_ocupacao_ies)
salvar_grafico(grafico_ocupacao_ies, "fig_IV_01_ocupacao_por_ies_ano", "padrao_facetado")


#Figura 2 - mapa com numero de formados ocupados por unidade da federação (n consolidado) em 2017 e 2022 - TESTE

# Preparar os dados agregados por estado e ano
df_mapa_ocupados <- mock_enade_censup_rais %>%
  dplyr::left_join(colunas_uf_mun, by = c("co_curso_censup" = "co_curso")) %>%
  # Remover formados de cursos que não puderam ser localizados (sem UF)
  tidyr::drop_na(co_uf_curso) %>%
  filter(ano %in% c(2017, 2022) & vinculo_ativo_3112 == 1) %>%
  group_by(ano, co_uf_curso) %>%
  summarise(n_ocupados = n(), .groups = "drop")

# Carregar o shapefile dos estados do Brasil
estados_br <- geobr::read_state(year = 2020, showProgress = FALSE)

# Juntar os dados de ocupados com os dados espaciais
mapa_data_ocupados <- estados_br %>%
  left_join(df_mapa_ocupados, by = c("code_state" = "co_uf_curso")) %>%
  # Substituir NAs por 0 para estados sem formados ocupados registrados
  mutate(n_ocupados = ifelse(is.na(n_ocupados), 0, n_ocupados))

mapa_data_ocupados_com_coords <- mapa_data_ocupados %>%
  dplyr::mutate(geometry_centroid = sf::st_centroid(geom),
                X = sf::st_coordinates(geometry_centroid)[, 1],
                Y = sf::st_coordinates(geometry_centroid)[, 2])

mapa_ocupados_ano <- mapa_data_ocupados_com_coords %>%
  ggplot() +
  # Camada 1: Fundo do mapa (alpha corrigido)
  ggspatial::geom_sf(aes(geometry = geom), # Especifica a geometria original
                     fill = "grey92", color = "grey20", alpha = 0.8,
                     inherit.aes = FALSE) +

  # Camada 2: Bolhas (usa centroide, alpha corrigido)
  ggplot2::geom_sf(data = mapa_data_ocupados_com_coords,
                   aes(geometry = geometry_centroid, size = n_ocupados),
                   shape = 21,
                   fill = "cyan", alpha = 0.2, # alpha separado
                   color = "grey20",
                   show.legend = FALSE,
                   inherit.aes = FALSE) +
  # Camada 3: Rótulos (ggrepel com halo)
  ggrepel::geom_text_repel(data = mapa_data_ocupados_com_coords,
                           aes(x = X, y = Y, label = n_ocupados),
                           size = 3.5, family = "sans",
                           bg.color = "white", bg.r = unit(0.1, "lines"), # O "fundinho branco"
                           inherit.aes = FALSE) +
  # Escala e Facetas (como antes)
  ggplot2::scale_size(name = "Proporção", range = c(1, 23),
                      breaks = scales::breaks_width(60, offset = 40),
                      labels = scales::label_comma(big.mark = ".", decimal.mark = ",")) +
  facet_wrap(~ ano) +
  labs(title = "Distribuição Geográfica de Formados Ocupados",
       subtitle = "Por Unidade da Federação de Formação (2017 e 2022)",
       caption = "Fonte: Microdados do Enade | Elaboração: Evakub") +
  tema_padrao +
  theme(plot.subtitle = element_text(hjust = 0.5),
        axis.text = element_blank(),
        axis.ticks = element_blank(),
        axis.title.y = element_blank(),
        axis.title.x = element_blank(),
        panel.grid = element_blank(),
        legend.position = "bottom",
        strip.text = element_blank()) # Mantém a remoção do título da faceta


salvar_grafico(mapa_ocupados_ano, "fig_IV_02_mapa_ocupados_ano", "mapa_facetado")


#Figura 3 - percentual por tipo de ocupação (se típica ou não típica) categoria administrativa da IES e rendimento médio (n consolidado) em 2017 e 2022

#carregar dataset de emprego granular
mock_censup_rais_emp_granular <- readRDS("C:/censup_novo_demo/censup_demo/extracao_produto_cfp/mock_censup_rais_emp_granular.rds")

# pivotar dados de tipos de ocupação
glimpse(mock_censup_rais_emp_granular)

# agrupar por tipo de ocupação (NÃO ESQUECER DE ORDENAR FATORES PARA O SEGUNDO GRÁFICO)
df_prop <- mock_censup_rais_emp_granular %>%
  group_by(rotulo_macro_granular, tp_ocupacao) %>%
  summarise(n = n(), .groups = "drop_last") %>%
  mutate(prop = n / sum(n))

g1 <- ggplot(df_prop, aes(x = prop, y = rotulo_macro_granular,
                          fill = tp_ocupacao)) +
  geom_col(position = "fill") +
  scale_x_continuous(labels = scales::percent) +
  # REMOVIDO: scale_fill_manual() foi removido. Agora usará o padrão viridis global.
  labs(x = NULL, y = NULL, title = "Tipo de Ocupação", fill = "Tipo de ocupação") + # Título da legenda movido para labs()
  tema_padrao +
  theme(legend.position = "bottom")
g1


#separar dataframe de renda
df_rend <- mock_censup_rais_emp_granular %>%
  group_by(rotulo_macro_granular, tp_ocupacao) %>%
  dplyr::filter(valor_remuneracao_dezembro > 0) %>%
  summarise(mediana = median(valor_remuneracao_dezembro, na.rm = TRUE),
            p25 = quantile(valor_remuneracao_dezembro, 0.20, na.rm = TRUE),
            p75 = quantile(valor_remuneracao_dezembro, 0.80, na.rm = TRUE),
            .groups = "drop")

#plotar gráfico 2 (INCLUIDO ESCALA COM CIFRÃO)
g2 <- ggplot(df_rend, aes(y = rotulo_macro_granular,
                          x = mediana,
                          color = tp_ocupacao)) +
  geom_point(position = position_dodge(width = 0.6), size = 3) +
  geom_errorbarh(aes(xmin = p25, xmax = p75),
                 position = position_dodge(width = 0.6),
                 height = 0.3,
                 linewidth = 0.8)+
  scale_x_continuous(labels = #escala com cifrão
                       scales::label_number(prefix = "R$ ",
                                            big.mark = ".",
                                            decimal.mark = ",",
                                            accuracy = 1),
                     expand = expansion(mult = c(0.1, 0.2)))+
  # REMOVIDO: scale_color_manual() foi removido. Agora usará o padrão viridis global.
  labs(x = NULL, y = NULL, title = "Rendimento Médio", color = "Tipo de ocupação",
       caption = "Fonte: Microdados do Enade | Elaboração: Evakub") + # Título da legenda movido para labs()
  tema_padrao +
  theme(legend.position = "bottom",
        axis.title.y = element_blank(),
        axis.text.y  = element_blank(),
        axis.ticks.y = element_blank())


#plotagem do patchwork com maior controle de espaçamento entre os plots
grafico_rendimento_empregador <- g1 + patchwork::plot_spacer() + g2 +
  patchwork::plot_layout(widths = c(1, 0.08, 1))  # aumente/diminua 0.08


print(grafico_rendimento_empregador)
salvar_grafico(grafico_rendimento_empregador, "fig_IV_03_rendimento_empregador", "combinado_horizontal")

#Figura 4 - razão do numero de formados versus número de ocupados em ocupações típicas e não típicas em 2017 e 2022

# Passo 1: Calcular o total de formados para cada ano de interesse.
total_formados_ano <- mock_enade_censup_rais %>%
  filter(ano %in% c(2017, 2022)) %>%
  group_by(ano) %>%
  summarise(total_formados = n(), .groups = "drop")

# Passo 2: Calcular o total de ocupados por tipo de ocupação para cada ano.
ocupados_por_tipo_ano <- mock_enade_censup_rais %>%
  filter(ano %in% c(2017, 2022) & vinculo_ativo_3112 == 1 & !is.na(tp_ocupacao)) %>%
  group_by(ano, tp_ocupacao) %>%
  summarise(n_ocupados = n(), .groups = "drop")

# Passo 3: Juntar os dados e calcular a razão.
df_razao_formados_ocupados <- ocupados_por_tipo_ano %>%
  left_join(total_formados_ano, by = "ano") %>%
  mutate(razao = total_formados / n_ocupados)

# Gráfico
grafico_razao_formados_ocupados <- df_razao_formados_ocupados %>%
  ggplot(aes(x = tp_ocupacao, y = razao, fill = tp_ocupacao)) +
  geom_col(show.legend = FALSE, width = 0.3) +
  geom_text(aes(label = round(razao, 2)), vjust = -0.5) +
  facet_wrap(~ ano) +
  scale_y_continuous(expand = expansion(mult = c(0, 0.1))) + # Espaço para o rótulo
  labs( title = "Relação entre total de formados e Ocupados por tipo de ocupação",
        x = "Tipo de Ocupação",
        y = "Razão (Total de Formados / N° de Ocupados)",
        caption = "Fonte: Microdados do Enade | Elaboração: Evakub") +
  tema_padrao +
  theme(plot.subtitle = element_text(hjust = 0.5),
        strip.text = element_blank())

print(grafico_razao_formados_ocupados)
salvar_grafico(grafico_razao_formados_ocupados, "fig_IV_04_razao_formados_ocupados", "padrao_facetado")

#Figura 5 - quartis de renda por tipo de ocupação (se típica ou não típica) categoria administrativa da IES (n consolidado) 2017 e 2022
# Criando o dataframe filtrado (rdz = reduzido)
mock_enade_censup_rais_rdz <- mock_enade_censup_rais %>%
  filter(!is.na(valor_remuneracao_dezembro),
         valor_remuneracao_dezembro > 0)

# Preparar dados de proporção
# A coluna `tp_ocupacao` deve ser um fator para a legenda funcionar corretamente
df_prop <- mock_enade_censup_rais_rdz %>%
  filter(!is.na(tp_categoria_administrativa_fct), !is.na(tp_ocupacao)) %>%
  group_by(tp_categoria_administrativa_fct, tp_ocupacao) %>%
  summarise(n = n(), .groups = "drop_last") %>%
  mutate(prop = n / sum(n))

# Gráfico 1 (g1) com o tema padrão
g1 <- ggplot(df_prop, aes(x = prop, y = tp_categoria_administrativa_fct,
                          fill = tp_ocupacao)) +
  geom_col(width = 0.3) +
  scale_x_continuous(labels = scales::percent) +
  # REMOVIDO: scale_fill_manual() foi removido. Agora usará o padrão viridis global.
  labs(x = NULL, y = NULL,
       title = "Proporção por Tipo de Ocupação",
       fill = "Tipo de ocupação",  # Título da legenda movido para labs()
         caption = "Fonte: Microdados do Enade | Elaboração: Evakub") +
  tema_padrao +
  theme(legend.position = "bottom",
        legend.title = element_blank())


# Preparar dados de renda
df_rend <- mock_enade_censup_rais_rdz %>%
  filter(!is.na(tp_categoria_administrativa_fct), !is.na(tp_ocupacao)) %>%
  group_by(tp_categoria_administrativa_fct, tp_ocupacao) %>%
  summarise(mediana = median(valor_remuneracao_dezembro, na.rm = TRUE),
            # Nota: O código original calcula os percentis 20 e 80, não os quartis (25 e 75)
            p25 = quantile(valor_remuneracao_dezembro, 0.20, na.rm = TRUE),
            p75 = quantile(valor_remuneracao_dezembro, 0.80, na.rm = TRUE),
            .groups = "drop")

# Gráfico 2 (g2) com o tema padrão
g2 <- ggplot(df_rend, aes(y = tp_categoria_administrativa_fct,
                          x = mediana,
                          color = tp_ocupacao)) +
  geom_point(position = position_dodge(width = 0.6), size = 3) +
  geom_errorbarh(aes(xmin = p25, xmax = p75),
                 position = position_dodge(width = 0.6),
                 height = 0.3,
                 linewidth = 0.8) +
  scale_x_continuous(labels = #escala com cifrão
                       scales::label_number(prefix = "R$ ",
                                            big.mark = ".",
                                            decimal.mark = ",",
                                            accuracy = 1),
                     expand = expansion(mult = c(0.1, 0.2)))+
  labs(x = NULL, y = NULL, title = "Rendimento (Mediana e Percentis 20-80)",
       color = "Tipo de ocupação") + # Título da legenda movido para labs()
  tema_padrao +
  theme(legend.position = "bottom",#LEGENDA TEVE POSIÇÃO ALTERADA
        axis.title.y = element_blank(),
        axis.text.y  = element_blank(),
        axis.ticks.y = element_blank(),
        legend.title = element_blank())

#plotagem do patchwork com maior controle de espaçamento entre os plots
grafico_renda_cat_adm <- g1 + patchwork::plot_spacer() + g2 +
  patchwork::plot_layout(widths = c(1, 0.08, 1))  # aumente/diminua 0.08

print(grafico_renda_cat_adm)
salvar_grafico(grafico_renda_cat_adm, "fig_IV_05_renda_ocupacao_por_ies", "combinado_horizontal")

#Figura 6 - percentual por tipo de empregador (se típica ou não típica) por categoria administrativa da IES e rendimento médio (n consolidado) 2017 e 2022

# pivotar dados de tipos de ocupação
glimpse(mock_censup_rais_emp_granular)

#fazer join com cbo
#trazer CBO
cbo_2022 <- read.table("cbo_2002.txt",
                       header = TRUE, sep = ";", numerals = c("warn.loss"))


#mudar para numerico
mock_censup_rais_emp_granular <- mock_censup_rais_emp_granular %>%
  dplyr::mutate(cbo_2002 = as.numeric(cbo_2002))

#organizar
cbo_2002 <- cbo_2022 %>% dplyr::arrange(cbo_2002)

mock_censup_rais_emp_granular <- left_join(mock_censup_rais_emp_granular,
                                           cbo_2002,
                                           by = "cbo_2002",
                                           relationship = "many-to-one",
                                           keep = NULL)

#contar maiores ocupações
grande_grupo <- mock_censup_rais_emp_granular %>%
  group_by(cbo_2002) %>%
  dplyr::count(titulo_ocupacao, sort = TRUE) %>%
  dplyr::mutate(percentual = n / sum(n) * 100,
                n_acumulado = cumsum(n),
                pct_acumulado = cumsum(percentual))

print(grande_grupo, n = Inf)

#filtrar as 20 maiores ocupações
grande_grupo <- grande_grupo %>% dplyr::filter(n >= 663)

#separar codigo CBO
cbo_grande_grupo <- grande_grupo$cbo_2002

#filtrar
grande_grupo <- mock_censup_rais_emp_granular %>%
  dplyr::filter(cbo_2002 %in% c(cbo_grande_grupo)) %>%
  tidyr::drop_na(cbo_2002)

# agrupar por titulo da ocupação
df_prop <- mock_censup_rais_emp_granular %>%
  filter(!is.na(titulo_ocupacao), !is.na(tipo_empregador_macro_gran_fct)) %>%
  group_by(titulo_ocupacao, tipo_empregador_macro_gran_fct) %>%
  summarise(n = n(), .groups = "drop_last") %>%
  mutate(prop = n / sum(n))

# Gráfico 1 (g1) com o tema padrão
g1 <- ggplot(df_prop, aes(x = prop, y = fct_reorder(titulo_ocupacao, n, .fun = sum),
                          fill = tipo_empregador_macro_gran_fct)) +
  geom_col(position = "fill") +
  scale_x_continuous(labels = scales::percent) +
  # REMOVIDO: scale_fill_brewer() foi removido. Agora usará o padrão viridis global.
  labs(x = NULL, y = NULL,
       title = "Proporção por Tipo de Empregador",
       fill = "Tipo de Empregador") + # Título da legenda movido para labs()
  tema_padrao +
  theme(legend.position = "bottom",
        legend.text = element_text(size = 7),
        legend.title = element_blank(),
        axis.text.y = element_text(size = 7),
        axis.text.x = element_text(size = 7))

g1
glimpse(mock_censup_rais_emp_granular)
#separar dataframe de renda
#verificar
mock_censup_rais_emp_granular %>%
  dplyr::select(valor_remuneracao_dezembro) %>% summary()

#fazer distribuição quantílica
q_renda <- mock_censup_rais_emp_granular %>%
  dplyr::filter(valor_remuneracao_dezembro > 0) %>%
  dplyr::pull(valor_remuneracao_dezembro) %>%
  stats::quantile(probs = c(0.05, 0.95), na.rm = TRUE) #cauda e cabeça da nota 5
print(q_renda)



#filtrar
df_renda <-  mock_censup_rais_emp_granular %>%
  dplyr::select(titulo_ocupacao, tipo_empregador_macro_gran_fct,
                valor_remuneracao_dezembro) %>%
  dplyr::collect() %>%
  dplyr::filter(between(valor_remuneracao_dezembro,q_renda[1], q_renda[2]))



df_rend <- df_renda %>%
 filter(!is.na(titulo_ocupacao), !is.na(tipo_empregador_macro_gran_fct)) %>%
  group_by(titulo_ocupacao, tipo_empregador_macro_gran_fct) %>%
  summarise(mediana = median(valor_remuneracao_dezembro, na.rm = TRUE),
            p25 = quantile(valor_remuneracao_dezembro, 0.20, na.rm = TRUE),
            p75 = quantile(valor_remuneracao_dezembro, 0.80, na.rm = TRUE),
            .groups = "drop")

#plotar gráfico 2 (g2) com o tema padrão
g2 <- ggplot(df_rend, aes(y = fct_reorder(titulo_ocupacao, mediana, .fun = median, .na_rm = TRUE),
                          x = mediana,
                          color = tipo_empregador_macro_gran_fct)) +
  geom_point(position = position_dodge(width = 0.6), size = 3) +
  geom_errorbarh(aes(xmin = p25, xmax = p75),
                 position = position_dodge(width = 0.6),
                 height = 0.3,
                 linewidth = 0.8) +

  # REMOVIDO: scale_color_brewer() foi removido. Agora usará o padrão viridis global.
  scale_x_continuous(labels = #escala com cifrão
                       scales::label_number(prefix = "R$ ",
                                            big.mark = ".",
                                            decimal.mark = ",",
                                            accuracy = 1),
                                       breaks = seq(900L, 12000L, by = 1300)) +
  ggplot2::coord_cartesian(xlim = c(0,12000)) +
  labs(x = NULL, y = NULL, title = "Rendimento (Mediana e Percentis 20-80)",
       color = "Tipo de Empregador") + # Título da legenda movido para labs()
  tema_padrao +
  theme(legend.position = "bottom",
        legend.text = element_text(size = 7),
        axis.text.x  = element_text(size = 7),
        axis.title.y = element_blank(),
        axis.text.y  = element_blank(),
        axis.ticks.y = element_blank(),
        legend.title = element_blank())

g2
# Combinar, imprimir e salvar
 #plotagem do patchwork com maior controle de espaçamento entre os plots
grafico_rendimento_titulo <- g1 + patchwork::plot_spacer() + g2 +
  patchwork::plot_layout(widths = c(1, 0.03, 1))  # aumente/diminua 0.08

print(grafico_rendimento_titulo)
salvar_grafico(grafico_rendimento_titulo, "fig_IV_06_rendimento_por_titulo", "combinado_horizontal")


#Figura 7 - quartis de renda por por tipo de empregador categoria administrativa da IES (n consolidado) 2017 e 2022

# --- Preparação de Dados Comum ---
# Para cruzar informações de IES com tipo de empregador, precisamos juntar os dataframes.
# Vamos assumir que 'id_aluno' é a chave comum.
dados_bloco_iv <- mock_censup_rais_emp_granular

# Figura 7 e 12 - Quartis de renda por tipo de empregador e categoria da IES (2017 e 2022)
# Preparar dados
df_renda_empregador_ies <- dados_bloco_iv %>%
  filter(!is.na(tipo_empregador_macro_gran_fct),
         !is.na(tp_categoria_administrativa_fct),
         valor_remuneracao_dezembro > 0)


#fazer distribuição quantílica
q_renda <- df_renda_empregador_ies %>%
  dplyr::filter(valor_remuneracao_dezembro > 0) %>%
  dplyr::pull(valor_remuneracao_dezembro) %>%
  stats::quantile(probs = c(0.05, 0.95), na.rm = TRUE) #cauda e cabeça da nota 5
print(q_renda)


#filtrar
df_renda_filtrado <-  df_renda_empregador_ies %>%
  dplyr::select(tp_categoria_administrativa_fct,
                tipo_empregador_macro_gran_fct,
                valor_remuneracao_dezembro) %>%
  dplyr::collect() %>%
  dplyr::group_by(tp_categoria_administrativa_fct,
                  tipo_empregador_macro_gran_fct) %>%
  dplyr::filter(between(valor_remuneracao_dezembro,q_renda[1], q_renda[2])) %>%
    ungroup()

#separar dataframe de renda
df_rend <- mock_censup_rais_emp_granular %>%
  dplyr::select(tp_categoria_administrativa_fct,
                tipo_empregador_macro_gran_fct,
                valor_remuneracao_dezembro) %>%
  group_by(tp_categoria_administrativa_fct,
           tipo_empregador_macro_gran_fct) %>%
  dplyr::filter(valor_remuneracao_dezembro > 0) %>%
  summarise(mediana = median(valor_remuneracao_dezembro, na.rm = TRUE),
            p25 = quantile(valor_remuneracao_dezembro, 0.20, na.rm = TRUE),
            p75 = quantile(valor_remuneracao_dezembro, 0.80, na.rm = TRUE),
            .groups = "drop")


# Gráfico 1
#estabelecer fatores para categorias administrativas  nos dois gráficos
df_renda_filtrado <- df_renda_filtrado %>%
  dplyr::rename(tipo_ies = tp_categoria_administrativa_fct,
                empregador_macro = tipo_empregador_macro_gran_fct) %>%
  dplyr::mutate(tipo_ies = factor(tipo_ies,
                                  levels = c("Públicas(outras)",
                                             "Pública Federal",
                                             "Privada com fins lucrativos",
                                             "Privada sem fins lucrativos")))
glimpse(df_rend)
#
df_rend <- df_rend %>%
  dplyr::rename(tipo_ies = "tp_categoria_administrativa_fct",
                empregador_macro = tipo_empregador_macro_gran_fct) %>%
  dplyr::mutate(tipo_ies = factor(tipo_ies,
                                  levels = c("Públicas(outras)",
                                             "Pública Federal",
                                             "Privada com fins lucrativos",
                                             "Privada sem fins lucrativos")))
# Gráfico 1 (g1) com o tema padrão
g1 <- df_renda_filtrado %>%
  ggplot(aes(y = tipo_ies,
             fill = empregador_macro)) +
  geom_bar(position = "fill", width = 0.6) +
  scale_x_continuous(labels = scales::percent_format()) +
  # REMOVIDO: scale_fill_brewer() foi removido. Agora usará o padrão viridis global.
  labs(x = NULL, y = NULL,
       caption = "Fonte: Microdados do Enade | Elaboração: Evakub",
       title = "Proporção por Tipo de Empregador",
       fill = "Tipo de Empregador") + # Título da legenda movido para labs()
  tema_padrao +
  theme(legend.position = "bottom",
        legend.text = element_text(size = 7),
        legend.title = element_blank(),
        axis.text.y = element_text(size = 7),
        axis.text.x = element_text(size = 7))

g1


#plotar gráfico 2 (g2) com o tema padrão
g2 <- ggplot(df_rend, aes(y = tipo_ies,
                          x = mediana,
                          color = empregador_macro)) +
  geom_point(position = position_dodge(width = 0.6), size = 3) +
  geom_errorbarh(aes(xmin = p25, xmax = p75),
                 position = position_dodge(width = 0.6),
                 height = 0.3,
                 linewidth = 0.8) +

  # REMOVIDO: scale_color_brewer() foi removido. Agora usará o padrão viridis global.
  scale_x_continuous(labels = #escala com cifrão
                       scales::label_number(prefix = "R$ ",
                                            big.mark = ".",
                                            decimal.mark = ",",
                                            accuracy = 1),
                     breaks = seq(900L, 12000L, by = 1300)) +
  ggplot2::coord_cartesian(xlim = c(0,9000)) +
  labs(x = NULL, y = NULL, title = "Rendimento (Mediana e Quartis 25-75)",
       color = "Tipo de Empregador",
       caption = "Fonte: Microdados do Enade | Elaboração: Evakub") + # Título da legenda movido para labs()
  tema_padrao +
  theme(legend.position = "bottom",
        legend.text = element_text(size = 7),
        axis.text.x  = element_text(size = 7),
        axis.title.y = element_blank(),
        axis.text.y  = element_blank(),
        axis.ticks.y = element_blank(),
        legend.title = element_blank())

g2

#juntar gráficos
# Combinar, imprimir e salvar
#plotagem do patchwork com maior controle de espaçamento entre os plots
grafico_quartis_renda <- g1 + patchwork::plot_spacer() + g2 +
  patchwork::plot_layout(widths = c(1, 0.03, 1))  # aumente/diminua 0.08

print(grafico_quartis_renda)
salvar_grafico(grafico_quartis_renda, "fig_IV_07_quartis_renda_empregador_ies", "combinado_horizontal")

#Figura 8 - percentual por tipo de empregador, ocupaçao (típica e não típica) e categoria administrativa da IES (n consolidado) 2017 e 2022

# Preparar dados
df_prop_detalhada <- dados_bloco_iv %>%
  filter(!is.na(tipo_empregador_macro_gran_fct), !is.na(tp_ocupacao), !is.na(tp_categoria_administrativa_fct)) %>%
  group_by(ano, tp_categoria_administrativa_fct, tp_ocupacao, tipo_empregador_macro_gran_fct) %>%
  summarise(n = n(), .groups = "drop")

# Gráfico de barras empilhadas
grafico_prop_detalhada <- df_prop_detalhada %>%
  ggplot(aes(y = tp_categoria_administrativa_fct, x = n, fill = tipo_empregador_macro_gran_fct)) +
  geom_col(position = "fill", width = 0.6) +
  facet_grid(ano ~ tp_ocupacao) +
  scale_x_continuous(labels = scales::percent_format()) +
  # REMOVIDO: scale_fill_brewer() foi removido. Agora usará o padrão viridis global.
  labs( title = "Composição do Emprego por Tipo de Ocupação e Categoria da IES",
        subtitle = "Anos de 2017 e 2022",
        x = "Percentual de Formados Ocupados",
        y = "Categoria Administrativa da IES",
        fill = "Tipo de Empregador") + # Título da legenda movido para labs()
  tema_padrao +
  theme(plot.subtitle = element_text(hjust = 0.5),
        legend.position = "bottom",
        legend.justification = "center",
        legend.title = element_blank(),
        strip.text.y = element_blank()) # LINHA ADICIONADA PARA REMOVER O TEXTO DA FACETA VERTICAL (O ANO)



print(grafico_prop_detalhada)
salvar_grafico(grafico_prop_detalhada, "fig_IV_08_prop_empregador_ocupacao_ies", "padrao_facetado_largo")

#Figura 9 - razão valor hora contratual versus sexo (n consolidado) 2017 e 2022
glimpse(mock_censup_rais_emp_granular)
tibble::glimpse(dados_bloco_iv)

#estabelecer fatores no dataframe
dados_bloco_iv <- dados_bloco_iv %>%
  mutate(sexo_fct = factor(sexo, levels = c("1", "2"),
                           labels = c("Feminino", "Masculino")))

#Figura 10 - razão valor hora contratual versus tipo de ocupação  (n consolidado) 2017 e 2022
#---------------------------------------------------------------------------------
calcula_salario_hora_rais <- function(df,
                                      col_remun,
                                      col_horas_sem,
                                      semanas_mes = 4.5,
                                      faixas_hrs,
                                      quantile,
                                      drop_zero_neg = TRUE,
                                      nova_col = "salario_hora") {
  col_remun <- sym(col_remun)
  col_horas <- sym(col_horas_sem)
  out <- df %>%
    mutate(.remun_mensal = as.numeric(!!col_remun),
           .horas_sem  = as.numeric(!!col_horas)) %>%   # Filtros básicos de qualidade (ajuste conforme necessidade)
    { if (drop_zero_neg) filter(., !is.na(.remun_mensal), .remun_mensal > 0) else . } %>%
    filter(!is.na(.horas_sem), .horas_sem > 0) %>%
    filter(between(.horas_sem, faixas_hrs[1], faixas_hrs[2])) %>%
    filter(between(.remun_mensal,quantile[1], quantile[2])) %>%
    mutate(.horas_mes = .horas_sem * semanas_mes,
           !!nova_col := .remun_mensal / .horas_mes) %>%
    select(-.remun_mensal, -.horas_sem, -.horas_mes)
  out
}

x <- c(10:20)
x
#-----------------------------------------
# Exemplo de uso
# Suponha RAIS 2022 com:
# - vl_remun_media_nom: remuneração média nominal no ano
# - vl_remun_dezembro_nom: remuneração nominal de dezembro
# - qt_horas_contr: horas semanais contratadas
#-----------------------------------------

# 1) A partir da remuneração MÉDIA nominal
tibble::glimpse(dados_bloco_iv)

#separar vetor quantílico
q_renda_m <- dados_bloco_iv %>%
  dplyr::filter(valor_remuneracao_media > 0 ) %>%
  dplyr::pull(valor_remuneracao_media) %>%
  stats::quantile(probs = c(0.05, 0.95), na.rm = TRUE) #cauda e cabeça da nota 5
print(q_renda_m)


#rodar
rais_sal_hora_media <- calcula_salario_hora_rais(
  df = dados_bloco_iv,
  col_remun = "valor_remuneracao_media",
  col_horas_sem = "quantidade_horas_contratadas",
  semanas_mes = 4.5,        # Ipea (Vieira 2013; 2014)
  faixas_hrs = c(10,20),
  quantile = q_renda_m,
  nova_col = "sal_hora_media")




#separar vetor quantílico
q_renda_dez <- dados_bloco_iv %>%
  dplyr::filter(valor_remuneracao_dezembro > 0 ) %>%
  dplyr::pull(valor_remuneracao_dezembro) %>%
  stats::quantile(probs = c(0.05, 0.95), na.rm = TRUE) #cauda e cabeça da nota 5
print(q_renda_dez)

# 2) A partir da remuneração de DEZEMBRO nominal
rais_sal_hora_dez <- calcula_salario_hora_rais(
  df = dados_bloco_iv,
  col_remun = "valor_remuneracao_dezembro",
  col_horas_sem = "quantidade_horas_contratadas",
  semanas_mes = 4.5,
  faixas_hrs = c(10:20),
  quantile = q_renda_dez,
  nova_col = "sal_hora_dez")


tibble::glimpse(rais_sal_hora_dez)

# Figura 10 - Razão valor-hora contratual por tipo de ocupação
# --------- INPUT ---------
# df_base deve conter: titulo_ocupacao, sal_hora_dez, rotulo_macro_granular, tipo_empregador_macro_gran_fct
#df_base <- rais_sal_hora_dez %>% dplyr::filter(tp_ocupacao == "tipica")# <- ajuste para o nome do seu data.frame

# quantas ocupações “top” você quer
#top_n_ocup <- 15

# rótulos de empregador para a razão (altere aqui se quiser outra razão)
#lab_priv <- "Empresarial privada"
#lab_pub  <- "Administração pública"

# --------- TOP OCUPAÇÕES POR Nº DE EMPREGADOS/REGISTROS ---------
# Se existir coluna 'n_empregados', usa soma; senão, usa n() (contagem de linhas)
#tem_peso <- "n_empregados" %in% names(df_base)

#top_ocup <- df_base %>%
 # group_by(titulo_ocupacao) %>%
 # summarise(empregados = if (tem_peso) sum(n_empregados, na.rm = TRUE) else n(),
 #           .groups = "drop") %>%
 # slice_max(empregados, n = top_n_ocup) %>%
 # pull(titulo_ocupacao)

#df_top <- df_base %>% filter(titulo_ocupacao %in% top_ocup)

# --------- MÉDIA DO VALOR-HORA POR OCUPAÇÃO × TIPO DE EMPREGADOR ---------
#medias <- df_top %>%
 # group_by(titulo_ocupacao, rotulo_macro_granular, tipo_empregador_macro_gran_fct) %>%
 # summarise(media_hora = if (tem_peso) {
 #   # média ponderada pelo nº de empregados
  #    sum(sal_hora_dez * n_empregados, na.rm = TRUE) / pmax(sum(n_empregados, na.rm = TRUE), 1)
 #   } else {mean(sal_hora_dez, na.rm = TRUE)
  #    },.groups = "drop")

# --- ajuste o nome do seu data.frame aqui ---
df <- rais_sal_hora_dez_2 %>% dplyr::filter(tp_ocupacao == "tipica") # precisa ter: titulo_ocupacao, tipo_empregador_macro_gran_fct, sal_hora_dez

# (opcional) se tiver população por linha:
tem_peso <- "n_empregados" %in% names(df)

# 1) Top 10 ocupações por TIPO DE EMPREGADOR (por nº de empregados ou contagem)
top10_por_tipo2 <- df %>%
  group_by(tipo_empregador_macro_gran_fct, titulo_ocupacao) %>%
  summarise(empregados = if (tem_peso) sum(n_empregados, na.rm = TRUE) else n(),
            .groups = "drop") %>%
  group_by(tipo_empregador_macro_gran_fct) %>%
  slice_max(empregados, n = 15, with_ties = FALSE) %>%
  ungroup()

# 2) Estatísticas de valor-hora (min, mediana, max) para as ocupações TOP10 de cada tipo
estat <- df %>%
  semi_join(top10_por_tipo2,
            by = c("tipo_empregador_macro_gran_fct","titulo_ocupacao")) %>%
  group_by(tipo_empregador_macro_gran_fct, titulo_ocupacao) %>%
  summarise(vmin = min(sal_hora_dez, na.rm = TRUE),
            vmed = median(sal_hora_dez, na.rm = TRUE),
            vmax = max(sal_hora_dez, na.rm = TRUE),
            .groups = "drop")

# 3) Ordenar ocupações dentro de cada faceta (do maior para o menor pela mediana)
estat1 <- estat1 %>%
  mutate(titulo_facet =
           tidytext::reorder_within(titulo_ocupacao,
                                    vmed,
                                    tipo_empregador_macro_gran_fct))

glimpse(estat)

# 4) Plot: um facet por tipo de empregador, y = 10 ocupações mais numerosas
grafico_vh_ocp_tipica2 <- estat2 %>%
  ggplot(aes(x = vmed, y = titulo_ocupacao,
             color = tipo_empregador_macro_gran_fct)) +
  # intervalo min–máx (horizontal)
  geom_linerange(aes(xmin = vmin, xmax = vmax),
                 linewidth = 0.9, alpha = 0.8, show.legend = FALSE) +
  facet_wrap(~tipo_empregador_macro_gran_fct, ncol = 3, nrow = 3)+
  # ponto na mediana
  geom_point(size = 2.4, alpha = 0.95, show.legend = FALSE) +
  scale_x_continuous(labels = #escala com cifrão
                       scales::label_number(prefix = "R$ ",
                                            big.mark = ".",
                                            decimal.mark = ",",
                                            accuracy = 1),
                     breaks = seq(10L, 115L, by = 25L)) +
  ggplot2::coord_cartesian(xlim = c(0,150)) +
  labs(x = "Valor-hora (min – mediana – máx)",
       y = NULL,   title = "Top 10 ocupações por tipo de empregador — valor-hora contratual (ocupações típicas)",
       subtitle = "Linha = [mín, máx] • Ponto = mediana",
       color = "Tipo de empregador",
       caption = "Fonte: RAIS (dezembro). Cálculo por ocupação e tipo de empregador.") +
  tema_padrao +
  ggplot2::theme(legend.position = "none",
                 axis.text.x = element_text(size = 9),
                 panel.spacing = grid::unit(0.1, "in"),#ajustes gerais para melhorar representação facetada
                 strip.switch.pad.grid = unit(0.1, "in"),#ajustes gerais para melhorar representação facetada
                 panel.widths = grid::unit(11, "in"),#ajustes gerais para melhorar representação facetada
                 panel.heights = grid::unit(6, "in"),#ajustes gerais para melhorar representação facetada
                 strip.text.y.right =element_text(size = 6),
                 strip.text.y.left =  element_text(size = 6),
                 strip.text.x.bottom =  element_text(size = 6),
                 panel.spacing.y = grid::unit(0.3, "in"),
                 panel.spacing.x = grid::unit(0.3, "in"))

grafico_vh_ocp_tipica
grafico_vh_ocp_tipica2
salvar_grafico(grafico_vh_ocp_tipica, "fig_IV_10a_grafico_vh_ocp_tipica", "facetado_largo")



# Figura 10 - Razão valor-hora contratual por tipo de ocupação
# --------- INPUT ---------
# df_base deve conter: titulo_ocupacao, sal_hora_dez, rotulo_macro_granular, tipo_empregador_macro_gran_fct
df_base <- rais_sal_hora_dez %>% dplyr::filter(tp_ocupacao == "atipica")# <- ajuste para o nome do seu data.frame


# --- ajuste o nome do seu data.frame aqui ---
df <- rais_sal_hora_dez %>% dplyr::filter(tp_ocupacao == "tipica") # precisa ter: titulo_ocupacao, tipo_empregador_macro_gran_fct, sal_hora_dez

# (opcional) se tiver população por linha:
tem_peso <- "n_empregados" %in% names(df)

# 1) Top 10 ocupações por TIPO DE EMPREGADOR (por nº de empregados ou contagem)
top10_por_tipo <- df %>%
  group_by(tipo_empregador_macro_gran_fct, titulo_ocupacao) %>%
  summarise(empregados = if (tem_peso) sum(n_empregados, na.rm = TRUE) else n(),
            .groups = "drop") %>%
  group_by(tipo_empregador_macro_gran_fct) %>%
  slice_max(empregados, n = 15, with_ties = FALSE) %>%
  ungroup()

# 2) Estatísticas de valor-hora (min, mediana, max) para as ocupações TOP10 de cada tipo
estat <- df %>%
  semi_join(top10_por_tipo,
            by = c("tipo_empregador_macro_gran_fct","titulo_ocupacao")) %>%
  group_by(tipo_empregador_macro_gran_fct, titulo_ocupacao) %>%
  summarise(vmin = min(sal_hora_dez, na.rm = TRUE),
            vmed = median(sal_hora_dez, na.rm = TRUE),
            vmax = max(sal_hora_dez, na.rm = TRUE),
            .groups = "drop")

# 3) Ordenar ocupações dentro de cada faceta (do maior para o menor pela mediana)
estat <- estat %>%
  mutate(titulo_facet =
           tidytext::reorder_within(titulo_ocupacao,
                                    vmed,
                                    tipo_empregador_macro_gran_fct))

glimpse(estat)

# 4) Plot: um facet por tipo de empregador, y = 10 ocupações mais numerosas
grafico_vh_ocp_atipica  <- estat %>% ggplot(aes(x = vmed, y = titulo_ocupacao,
                           color = tipo_empregador_macro_gran_fct)) +
  # intervalo min–máx (horizontal)
  geom_linerange(aes(xmin = vmin, xmax = vmax),
                 linewidth = 0.9, alpha = 0.8, show.legend = FALSE) +
  facet_wrap(~tipo_empregador_macro_gran_fct, ncol = 3, nrow = 3)+
  # ponto na mediana
  geom_point(size = 2.4, alpha = 0.95, show.legend = FALSE) +
  scale_x_continuous(labels = #escala com cifrão
                       scales::label_number(prefix = "R$ ",
                                            big.mark = ".",
                                            decimal.mark = ",",
                                            accuracy = 1),
                     breaks = seq(10L, 115L, by = 25L)) +
  ggplot2::coord_cartesian(xlim = c(0,150)) +
  labs(x = "Valor-hora (min – mediana – máx)",
       y = NULL,   title = "Top 10 ocupações por tipo de empregador — valor-hora contratual (ocupações típicas)",
       subtitle = "Linha = [mín, máx] • Ponto = mediana",
       color = "Tipo de empregador",
       caption = "Fonte: RAIS (dezembro). Cálculo por ocupação e tipo de empregador.") +
  tema_padrao +
  ggplot2::theme(legend.position = "none",
                 axis.text.x = element_text(size = 9),
                 panel.spacing = grid::unit(0.1, "in"),#ajustes gerais para melhorar representação facetada
                 strip.switch.pad.grid = unit(0.1, "in"),#ajustes gerais para melhorar representação facetada
                 panel.widths = grid::unit(11, "in"),#ajustes gerais para melhorar representação facetada
                 panel.heights = grid::unit(6, "in"),#ajustes gerais para melhorar representação facetada
                 strip.text.y.right =element_text(size = 6),
                 strip.text.y.left =  element_text(size = 6),
                 strip.text.x.bottom =  element_text(size = 6),
                 panel.spacing.y = grid::unit(0.3, "in"),
                 panel.spacing.x = grid::unit(0.3, "in"))

grafico_vh_ocp_atipica
salvar_grafico(grafico_vh_ocp_atipica, "fig_IV_10b_grafico_vh_ocp_atipica", "facetado_largo")



#figura 13 -> curva de rendimento por sexo cor/raça segundo tempo de
glimpse(rais_sal_hora_dez)
rais_sal_hora_dez <- rais_sal_hora_dez %>%
  dplyr::mutate(cor_raca_fct = case_when(tp_cor_raca == 1 ~ "Branca",
                                         tp_cor_raca %in% c(2, 3) ~ "Negra",
                                         tp_cor_raca %in% c(4, 5) ~ "Outra",
                                         TRUE ~ "Sem informação")) # Captura NAs, 0, 6, 9, etc.

# ======== PARAMS: ajuste os nomes das colunas do seu dataset ========
df <- rais_sal_hora_dez  # seu data.frame
var_ocup  <- "titulo_ocupacao"# grupo ocupacional
var_sexo <- "sexo_fct"# "M"/"F" (ou fator equivalente)
var_raca  <- "cor_raca_fct" # fator de cor/raça
var_tempo <- "tempo_emprego" # tempo na ocupação em meses (numérico)
var_valor <- "sal_hora_dez" # valor-hora contratual (numérico)
var_peso <- NULL # ex.: "n_empregados" (ou deixe NULL)
lim_anos <- 20  # cortar eixo X em 30 anos
# ====================================================================

df2 <- df %>%
  transmute(
    ocup  = .data[[var_ocup]],
    sexo  = .data[[var_sexo]],
    raca  = .data[[var_raca]],
    anos  = pmax(0, as.numeric(.data[[var_tempo]])/12),
    valor = as.numeric(.data[[var_valor]]),
    peso  = if (!is.null(var_peso)) as.numeric(.data[[var_peso]]) else 1
  ) %>%
  filter(is.finite(valor), valor > 0, is.finite(anos)) %>%
  mutate(
    sexo_raca = interaction(sexo, raca, sep = " / ", drop = TRUE),
    anos = pmin(anos, lim_anos)  # trunca cauda longa p/ estabilizar
  )

# 1) Top 10 ocupações (por peso se existir, senão por contagem)
top10 <- df2 %>%
  group_by(ocup) %>%
  summarise(n_emp = sum(peso, na.rm = TRUE), .groups = "drop") %>%
  slice_max(n_emp, n = 10, with_ties = FALSE) %>%
  pull(ocup)

# 2) Estatísticas por ocupação × sexo/raça × ano (ano inteiro = bin)
curva <- df2 %>%
  filter(ocup %in% top10) %>%
  mutate(ano_bin = floor(anos)) %>%
  group_by(ocup, sexo_raca, ano_bin) %>%
  summarise(
    n      = sum(peso, na.rm = TRUE),
    p25    = quantile(valor, 0.25, na.rm = TRUE),
    med    = median(valor, na.rm = TRUE),
    p75    = quantile(valor, 0.75, na.rm = TRUE),
    .groups = "drop"
  )

# ordem das facetas por tamanho do grupo
ord_ocup <- df2 %>%
  filter(ocup %in% top10) %>%
  group_by(ocup) %>% summarise(N = sum(peso, na.rm = TRUE), .groups = "drop")

curva <- curva %>% left_join(ord_ocup, by = "ocup")

# 3) Plot
grafico_rendimento_cor_raca <- curva %>%
  ggplot(aes(x = ano_bin, y = med, color = sexo_raca)) +
  # faixa interquartílica (P25–P75)
  geom_ribbon(aes(ymin = p25, ymax = p75, fill = sexo_raca),
              alpha = 0.18, colour = NA, show.legend = FALSE) +  # já esconde aqui
  guides(fill = "none")+  # força esconder se alguma outra camada reativar
  # curva da mediana
  geom_line(linewidth = 0.9, show.legend = TRUE) +
  facet_wrap(~ fct_reorder(ocup, N, .desc = TRUE), ncol = 4, scales = "free_y") +
  scale_x_continuous(breaks = seq(0, lim_anos, by = 5)) +
  scale_y_continuous(labels = label_currency(prefix = "R$ ", big.mark = ".", decimal.mark = ",")) +
  labs(x = "Tempo de ocupação (anos, binado)",
       y = "Valor-hora (mediana; faixa P25–P75)",
       color = "Sexo / cor-raça",
       title = "Curva de rendimento por sexo e cor/raça segundo tempo de ocupação\n(Top 10 grupos ocupacionais)",
       subtitle = "Linha = mediana do valor-hora; faixa = percentis 25–75",
       caption = "Fonte: RAIS (dezembro). Cálculo próprio.") +
  tema_padrao +
  ggplot2::theme(legend.position = "bottom",
                 axis.text.x = element_text(size = 7),
                 panel.spacing = grid::unit(0.1, "in"),#ajustes gerais para melhorar representação facetada
                 strip.switch.pad.grid = unit(0.1, "in"),#ajustes gerais para melhorar representação facetada
                 panel.widths = grid::unit(11, "in"),#ajustes gerais para melhorar representação facetada
                 panel.heights = grid::unit(5.5, "in"),#ajustes gerais para melhorar representação facetada
                 strip.text.y.right =element_text(size = 6),
                 strip.text.y.left =  element_text(size = 6),
                 strip.text.x.bottom =  element_text(size = 6),
                 strip.text.x.top =  element_text(size = 6),
                 panel.spacing.y = grid::unit(0.3, "in"),
                 panel.spacing.x = grid::unit(0.3, "in"))

grafico_rendimento_cor_raca
salvar_grafico(grafico_rendimento_cor_raca, "fig_IV_13_grafico_rendimento_cor_raca", "facetado_largo")


#renderizar tudo
render_svgs_dir <- function(dir = "graficos_output",
                            pattern = "\\.svg$",
                            recursive = FALSE,
                            order_by = c("name", "mtime"),
                            decreasing = FALSE,
                            mode = c("step", "auto"),  # <- "step" (Enter) ou "auto"
                            delay = 4,    # <- atraso (segundos) no modo auto
                            open = NULL,  # <- subconjunto por índice (ex.: 1:10)
                            quiet = FALSE) {
  order_by <- match.arg(order_by)
  mode <- match.arg(mode)
  viewer <- getOption("viewer", default = utils::browseURL)

  if (!dir.exists(dir)) stop("Diretório não existe: ", dir)

  svgs <- list.files(dir, pattern = pattern, full.names = TRUE,
                     ignore.case = TRUE, recursive = recursive)
  if (!length(svgs)) {
    message("Nenhum .svg encontrado em '", dir, "'.")
    return(invisible(character(0)))
  }

  # ordenar
  if (order_by == "mtime") {
    ord <- order(file.info(svgs)$mtime, decreasing = decreasing, na.last = TRUE)
  } else {
    ord <- order(basename(svgs), decreasing = decreasing)
  }
  svgs <- svgs[ord]

  # filtrar por índices, se pedido
  if (!is.null(open)) {
    stopifnot(all(open >= 1 & open <= length(svgs)))
    svgs <- svgs[open]
  }

  if (!quiet) {
    message("Encontrados ", length(svgs), " arquivos .svg em '", dir, "'.")
    message("Modo: ", mode, if (mode == "auto") paste0(" (delay=", delay, "s)"))
  }

  shown <- character(0)
  for (f in svgs) {
    if (!file.exists(f)) next
    if (!quiet) message("Exibindo: ", f)
    try(viewer(f), silent = TRUE)
    shown <- c(shown, f)

    if (mode == "step") {
      readline("Pressione <Enter> para continuar...")
    } else {
      # modo auto
      if (delay > 0) Sys.sleep(delay)
    }
  }

  if (!quiet && length(shown)) {
    message("Concluído. Arquivos exibidos:\n- ", paste(shown, collapse = "\n- "))
  }
  invisible(shown)
}

# 1) Modo passo-a-passo (Enter a cada figura)
render_svgs_dir("graficos_output", mode = "step")

# 2) Modo automático, 2s entre figuras
render_svgs_dir("graficos_output", mode = "auto", delay = 5, recursive = TRUE)

# 3) Abrir apenas as 5 primeiras, por data (mais novas primeiro)
render_svgs_dir("graficos_output", order_by = "mtime", decreasing = TRUE,
                open = 1:5, mode = "auto", delay = 1)

# 4) Apenas arquivos começando com "fig_I_"
render_svgs_dir("graficos_output", pattern = "^fig_I_.*\\.svg$", mode = "step")
