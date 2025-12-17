#Carregar bibliotecas

getwd()

setwd("C:/censup_novo_demo/censup_demo")


#Carregar bibliotecas


library(readxl)     # Importar e exportar arquivos do Excel
library(readr)      # Importar importação de arquivos de texto (como CSV, TSV)
library(haven)      # Importar arquivos arquivos do SPSS (`.sav`), Stata (`.dta`) e SAS (`.sas7bdat`)
library(dplyr)      # Manipulação de dados manipulação de dados: filter(), select(), mutate(), summarize() e arrange()
library(stringr)    # Manipulação de caracteres(strings), como extração, substituição e formatação
library(ggplot2)    # Funcionalidades diversas para Gráficos
library(ggrepel)    # Evita sobreposição de texto em gráficos
library(FactoMineR) # Análise geométrica de dados (ACP, ACM)
library(factoextra) # Visualização de resultados do FactoMineR
library(viridis)    # Paleta de cores amigável para daltônicos
library(forcats)    # Manipulação de variáveis tipo "factor"
library(knitr)      # Representação amigável de tabelas no console
library(tibble)     # estruturação de dataframes
library(tidyr)      # Organização primária e limpeza de dados
library(lubridate)  # manipulação de datas e horas
library(gmodels)    # Ferramentas para tabelas de contingência
library(RcmdrMisc)  # Visualização de tabelas mais elaboradas
library(extrafont)  # Fontes do Windows para gráficos
library(stats)      # Funções diversas
library(data.table) # visualização de tabelas no console
library(gtsummary)  #Estilos de tabelas para publicação
library(janitor)    # visualização de tabelas no console
library(vroom)     #Lidar com grandes datasets
library(arrow)


#======================import_censup===========================================


## Ober a lista de arquivos no diretório
arquivos <- fs::dir_info("C:/microdados_censup/sup_aluno/", glob = NULL)
print(arquivos[,c(1,3)])


## Ober a lista de arquivos no diretório
arquivos <- fs::dir_info("C:/microdados_censup/sup_aluno/", glob = NULL)
print(arquivos[,c(1,3)])


##carga sup_aluno 2012 -> mesma importação aplicada a RAIS




#Ver número de linhas
n_linhas <- vroom::vroom_lines("C:/microdados_censup/sup_aluno/SUP_ALUNO_2012.CSV")
length(n_linhas) #9,565,484


#visualizando as primeiras linhas
sup_aluno_12 <- vroom("C:/microdados_censup/sup_aluno/SUP_ALUNO_2012.CSV",
                      delim = "|",
                      col_names = TRUE,
                      n_max = 10,
                      locale = locale(encoding="latin1", decimal_mark = ",")
)

#verificar colunas
str(sup_aluno_12)


# Ler apenas a primeira linha para obter os nomes corretos das colunas
colunas <- names(vroom(
  "C:/microdados_censup/sup_aluno/SUP_ALUNO_2012.CSV",
  delim = "|",
  locale = locale(encoding = "latin1"),
  n_max = 1  # Lendo apenas a primeira linha
))

# Carga até 1,513,420
vroom(
  "C:/microdados_censup/sup_aluno/SUP_ALUNO_2012.CSV",
  delim = "|",
  locale = locale(encoding = "latin1", decimal_mark = ","),
  col_names = colunas,  # Usa os nomes das colunas coletados no início
  col_types =  cols(
    "NU_ANO_CENSO" = col_integer(),
    "CO_IES" = col_integer(),
    "TP_CATEGORIA_ADMINISTRATIVA" = col_integer(),
    "TP_ORGANIZACAO_ACADEMICA" = col_integer(),
    "CO_CURSO" = col_integer(),
    "CO_CURSO_POLO" = col_integer(),
    "TP_TURNO" = col_integer(),
    "TP_GRAU_ACADEMICO" = col_integer(),
    "TP_MODALIDADE_ENSINO" = col_integer(),
    "TP_NIVEL_ACADEMICO" = col_integer(),
    "CO_CINE_ROTULO" = col_character(),
    "ID_ALUNO" = col_character(),
    "CO_ALUNO_CURSO" = col_integer(),
    "TP_COR_RACA" = col_integer(),
    "TP_SEXO" = col_integer(),
    "NU_IDADE" = col_integer(),
    "TP_NACIONALIDADE" = col_integer(),
    "CO_PAIS_ORIGEM" = col_integer(),
    "CO_UF_NASCIMENTO" = col_integer(),
    "TP_SITUACAO" = col_integer(),
    "QT_CARGA_HORARIA_TOTAL" = col_character(),
    "QT_CARGA_HORARIA_INTEG" = col_character(),
    "IN_RESERVA_VAGAS" = col_character(),
    "IN_RESERVA_ETNICO" = col_character(),
    "IN_RESERVA_DEFICIENCIA" = col_character(),
    "IN_RESERVA_ENSINO_PUBLICO" = col_character(),
    "IN_RESERVA_RENDA_FAMILIAR" = col_character(),
    "IN_RESERVA_OUTRA" = col_character(),
    "IN_FINANCIAMENTO_ESTUDANTIL" = col_character(),
    "IN_FIN_REEMB_FIES" = col_character(),
    "IN_FIN_REEMB_ESTADUAL" = col_character(),
    "IN_FIN_REEMB_MUNICIPAL" = col_character(),
    "IN_FIN_REEMB_PROG_IES" = col_character(),
    "IN_FIN_REEMB_ENT_EXTERNA" = col_character(),
    "IN_FIN_REEMB_OUTRA" = col_character(),
    "IN_FIN_NAOREEMB_PROUNI_INTEGR" = col_character(),
    "IN_FIN_NAOREEMB_PROUNI_PARCIAL" = col_character(),
    "IN_FIN_NAOREEMB_ESTADUAL" = col_character(),
    "IN_FIN_NAOREEMB_MUNICIPAL" = col_character(),
    "IN_FIN_NAOREEMB_PROG_IES" = col_character(),
    "IN_FIN_NAOREEMB_ENT_EXTERNA" = col_character(),
    "IN_FIN_NAOREEMB_OUTRA" = col_character(),
    "IN_APOIO_SOCIAL" = col_character(),
    "IN_APOIO_ALIMENTACAO" = col_character(),
    "IN_APOIO_BOLSA_PERMANENCIA" = col_character(),
    "IN_APOIO_BOLSA_TRABALHO" = col_character(),
    "IN_APOIO_MATERIAL_DIDATICO" = col_character(),
    "IN_APOIO_MORADIA" = col_character(),
    "IN_APOIO_TRANSPORTE" = col_character(),
    "IN_ATIVIDADE_EXTRACURRICULAR" = col_character(),
    "IN_COMPLEMENTAR_ESTAGIO" = col_character(),
    "IN_COMPLEMENTAR_EXTENSAO" = col_character(),
    "IN_COMPLEMENTAR_MONITORIA" = col_character(),
    "IN_COMPLEMENTAR_PESQUISA" = col_character(),
    "IN_BOLSA_ESTAGIO" = col_character(),
    "IN_BOLSA_EXTENSAO" = col_character(),
    "IN_BOLSA_MONITORIA" = col_character(),
    "IN_BOLSA_PESQUISA" = col_character(),
    "TP_ESCOLA_CONCLUSAO_ENS_MEDIO" = col_integer(),
    "NU_ANO_INGRESSO" = col_integer(),
    .default = col_skip()
  ),
  skip = 1,  #Pular a linha das colunas
  n_max = 1513420,
  altrep = FALSE) %>%
  dplyr::arrange(CO_ALUNO_CURSO) %>%
  write_parquet(
    sink = "C:/microdados_censup/sup_aluno_parquet_12_14_15_19/sup_aluno_12_pt1.parquet",
    compression = "gzip",
    compression_level = 9,
    use_dictionary = FALSE) %>%
  system.time() %>%
  gc()


# Carga da ultima parte 2 sup_aluno 2012 até  5,565,484
vroom(
  "C:/microdados_censup/sup_aluno/SUP_ALUNO_2012.CSV",
  delim = "|",
  locale = locale(encoding = "latin1", decimal_mark = ","),
  col_names = colunas,  # Usa os nomes das colunas coletados no início
  col_types =  cols(
    "NU_ANO_CENSO" = col_integer(),
    "CO_IES" = col_integer(),
    "TP_CATEGORIA_ADMINISTRATIVA" = col_integer(),
    "TP_ORGANIZACAO_ACADEMICA" = col_integer(),
    "CO_CURSO" = col_integer(),
    "CO_CURSO_POLO" = col_integer(),
    "TP_TURNO" = col_integer(),
    "TP_GRAU_ACADEMICO" = col_integer(),
    "TP_MODALIDADE_ENSINO" = col_integer(),
    "TP_NIVEL_ACADEMICO" = col_integer(),
    "CO_CINE_ROTULO" = col_character(),
    "ID_ALUNO" = col_character(),
    "CO_ALUNO_CURSO" = col_integer(),
    "TP_COR_RACA" = col_integer(),
    "TP_SEXO" = col_integer(),
    "NU_IDADE" = col_integer(),
    "TP_NACIONALIDADE" = col_integer(),
    "CO_PAIS_ORIGEM" = col_integer(),
    "CO_UF_NASCIMENTO" = col_integer(),
    "TP_SITUACAO" = col_integer(),
    "QT_CARGA_HORARIA_TOTAL" = col_character(),
    "QT_CARGA_HORARIA_INTEG" = col_character(),
    "IN_RESERVA_VAGAS" = col_character(),
    "IN_RESERVA_ETNICO" = col_character(),
    "IN_RESERVA_DEFICIENCIA" = col_character(),
    "IN_RESERVA_ENSINO_PUBLICO" = col_character(),
    "IN_RESERVA_RENDA_FAMILIAR" = col_character(),
    "IN_RESERVA_OUTRA" = col_character(),
    "IN_FINANCIAMENTO_ESTUDANTIL" = col_character(),
    "IN_FIN_REEMB_FIES" = col_character(),
    "IN_FIN_REEMB_ESTADUAL" = col_character(),
    "IN_FIN_REEMB_MUNICIPAL" = col_character(),
    "IN_FIN_REEMB_PROG_IES" = col_character(),
    "IN_FIN_REEMB_ENT_EXTERNA" = col_character(),
    "IN_FIN_REEMB_OUTRA" = col_character(),
    "IN_FIN_NAOREEMB_PROUNI_INTEGR" = col_character(),
    "IN_FIN_NAOREEMB_PROUNI_PARCIAL" = col_character(),
    "IN_FIN_NAOREEMB_ESTADUAL" = col_character(),
    "IN_FIN_NAOREEMB_MUNICIPAL" = col_character(),
    "IN_FIN_NAOREEMB_PROG_IES" = col_character(),
    "IN_FIN_NAOREEMB_ENT_EXTERNA" = col_character(),
    "IN_FIN_NAOREEMB_OUTRA" = col_character(),
    "IN_APOIO_SOCIAL" = col_character(),
    "IN_APOIO_ALIMENTACAO" = col_character(),
    "IN_APOIO_BOLSA_PERMANENCIA" = col_character(),
    "IN_APOIO_BOLSA_TRABALHO" = col_character(),
    "IN_APOIO_MATERIAL_DIDATICO" = col_character(),
    "IN_APOIO_MORADIA" = col_character(),
    "IN_APOIO_TRANSPORTE" = col_character(),
    "IN_ATIVIDADE_EXTRACURRICULAR" = col_character(),
    "IN_COMPLEMENTAR_ESTAGIO" = col_character(),
    "IN_COMPLEMENTAR_EXTENSAO" = col_character(),
    "IN_COMPLEMENTAR_MONITORIA" = col_character(),
    "IN_COMPLEMENTAR_PESQUISA" = col_character(),
    "IN_BOLSA_ESTAGIO" = col_character(),
    "IN_BOLSA_EXTENSAO" = col_character(),
    "IN_BOLSA_MONITORIA" = col_character(),
    "IN_BOLSA_PESQUISA" = col_character(),
    "TP_ESCOLA_CONCLUSAO_ENS_MEDIO" = col_integer(),
    "NU_ANO_INGRESSO" = col_integer(),
    .default = col_skip()
  ),
  skip = 1513420,  #Pular a linha das colunas
  n_max = 5565484 - 1513420,
  altrep = FALSE) %>%
  dplyr::arrange(CO_ALUNO_CURSO) %>%
  write_parquet(
    sink = "C:/microdados_censup/sup_aluno_parquet_12_14_15_19/sup_aluno_12_pt2.parquet",
    compression = "gzip",
    compression_level = 9,
    use_dictionary = FALSE) %>%
  system.time() %>%
  gc()

# Carga da ultima parte 3 sup_aluno 2012 até  7,000,420
vroom(
  "C:/microdados_censup/sup_aluno/SUP_ALUNO_2012.CSV",
  delim = "|",
  locale = locale(encoding = "latin1", decimal_mark = ","),
  col_names = colunas,  # Usa os nomes das colunas coletados no início
  col_types =  cols(
    "NU_ANO_CENSO" = col_integer(),
    "CO_IES" = col_integer(),
    "TP_CATEGORIA_ADMINISTRATIVA" = col_integer(),
    "TP_ORGANIZACAO_ACADEMICA" = col_integer(),
    "CO_CURSO" = col_integer(),
    "CO_CURSO_POLO" = col_integer(),
    "TP_TURNO" = col_integer(),
    "TP_GRAU_ACADEMICO" = col_integer(),
    "TP_MODALIDADE_ENSINO" = col_integer(),
    "TP_NIVEL_ACADEMICO" = col_integer(),
    "CO_CINE_ROTULO" = col_character(),
    "ID_ALUNO" = col_character(),
    "CO_ALUNO_CURSO" = col_integer(),
    "TP_COR_RACA" = col_integer(),
    "TP_SEXO" = col_integer(),
    "NU_IDADE" = col_integer(),
    "TP_NACIONALIDADE" = col_integer(),
    "CO_PAIS_ORIGEM" = col_integer(),
    "CO_UF_NASCIMENTO" = col_integer(),
    "TP_SITUACAO" = col_integer(),
    "QT_CARGA_HORARIA_TOTAL" = col_character(),
    "QT_CARGA_HORARIA_INTEG" = col_character(),
    "IN_RESERVA_VAGAS" = col_character(),
    "IN_RESERVA_ETNICO" = col_character(),
    "IN_RESERVA_DEFICIENCIA" = col_character(),
    "IN_RESERVA_ENSINO_PUBLICO" = col_character(),
    "IN_RESERVA_RENDA_FAMILIAR" = col_character(),
    "IN_RESERVA_OUTRA" = col_character(),
    "IN_FINANCIAMENTO_ESTUDANTIL" = col_character(),
    "IN_FIN_REEMB_FIES" = col_character(),
    "IN_FIN_REEMB_ESTADUAL" = col_character(),
    "IN_FIN_REEMB_MUNICIPAL" = col_character(),
    "IN_FIN_REEMB_PROG_IES" = col_character(),
    "IN_FIN_REEMB_ENT_EXTERNA" = col_character(),
    "IN_FIN_REEMB_OUTRA" = col_character(),
    "IN_FIN_NAOREEMB_PROUNI_INTEGR" = col_character(),
    "IN_FIN_NAOREEMB_PROUNI_PARCIAL" = col_character(),
    "IN_FIN_NAOREEMB_ESTADUAL" = col_character(),
    "IN_FIN_NAOREEMB_MUNICIPAL" = col_character(),
    "IN_FIN_NAOREEMB_PROG_IES" = col_character(),
    "IN_FIN_NAOREEMB_ENT_EXTERNA" = col_character(),
    "IN_FIN_NAOREEMB_OUTRA" = col_character(),
    "IN_APOIO_SOCIAL" = col_character(),
    "IN_APOIO_ALIMENTACAO" = col_character(),
    "IN_APOIO_BOLSA_PERMANENCIA" = col_character(),
    "IN_APOIO_BOLSA_TRABALHO" = col_character(),
    "IN_APOIO_MATERIAL_DIDATICO" = col_character(),
    "IN_APOIO_MORADIA" = col_character(),
    "IN_APOIO_TRANSPORTE" = col_character(),
    "IN_ATIVIDADE_EXTRACURRICULAR" = col_character(),
    "IN_COMPLEMENTAR_ESTAGIO" = col_character(),
    "IN_COMPLEMENTAR_EXTENSAO" = col_character(),
    "IN_COMPLEMENTAR_MONITORIA" = col_character(),
    "IN_COMPLEMENTAR_PESQUISA" = col_character(),
    "IN_BOLSA_ESTAGIO" = col_character(),
    "IN_BOLSA_EXTENSAO" = col_character(),
    "IN_BOLSA_MONITORIA" = col_character(),
    "IN_BOLSA_PESQUISA" = col_character(),
    "TP_ESCOLA_CONCLUSAO_ENS_MEDIO" = col_integer(),
    "NU_ANO_INGRESSO" = col_integer(),
    .default = col_skip()
  ),
  skip = 5565484,  #Pular a linha das colunas
  n_max = 7000420 - 5565484,
  altrep = FALSE) %>%
  dplyr::arrange(CO_ALUNO_CURSO) %>%
  write_parquet(
    sink = "C:/microdados_censup/sup_aluno_parquet_12_14_15_19/sup_aluno_12_pt3.parquet",
    compression = "gzip",
    compression_level = 9,
    use_dictionary = FALSE) %>%
  system.time() %>%
  gc()

# Carga da ultima parte 4 sup_aluno 2012 até  9,565,484
vroom(
  "C:/microdados_censup/sup_aluno/SUP_ALUNO_2012.CSV",
  delim = "|",
  locale = locale(encoding = "latin1", decimal_mark = ","),
  col_names = colunas,  # Usa os nomes das colunas coletados no início
  col_types =  cols(
    "NU_ANO_CENSO" = col_integer(),
    "CO_IES" = col_integer(),
    "TP_CATEGORIA_ADMINISTRATIVA" = col_integer(),
    "TP_ORGANIZACAO_ACADEMICA" = col_integer(),
    "CO_CURSO" = col_integer(),
    "CO_CURSO_POLO" = col_integer(),
    "TP_TURNO" = col_integer(),
    "TP_GRAU_ACADEMICO" = col_integer(),
    "TP_MODALIDADE_ENSINO" = col_integer(),
    "TP_NIVEL_ACADEMICO" = col_integer(),
    "CO_CINE_ROTULO" = col_character(),
    "ID_ALUNO" = col_character(),
    "CO_ALUNO_CURSO" = col_integer(),
    "TP_COR_RACA" = col_integer(),
    "TP_SEXO" = col_integer(),
    "NU_IDADE" = col_integer(),
    "TP_NACIONALIDADE" = col_integer(),
    "CO_PAIS_ORIGEM" = col_integer(),
    "CO_UF_NASCIMENTO" = col_integer(),
    "TP_SITUACAO" = col_integer(),
    "QT_CARGA_HORARIA_TOTAL" = col_character(),
    "QT_CARGA_HORARIA_INTEG" = col_character(),
    "IN_RESERVA_VAGAS" = col_character(),
    "IN_RESERVA_ETNICO" = col_character(),
    "IN_RESERVA_DEFICIENCIA" = col_character(),
    "IN_RESERVA_ENSINO_PUBLICO" = col_character(),
    "IN_RESERVA_RENDA_FAMILIAR" = col_character(),
    "IN_RESERVA_OUTRA" = col_character(),
    "IN_FINANCIAMENTO_ESTUDANTIL" = col_character(),
    "IN_FIN_REEMB_FIES" = col_character(),
    "IN_FIN_REEMB_ESTADUAL" = col_character(),
    "IN_FIN_REEMB_MUNICIPAL" = col_character(),
    "IN_FIN_REEMB_PROG_IES" = col_character(),
    "IN_FIN_REEMB_ENT_EXTERNA" = col_character(),
    "IN_FIN_REEMB_OUTRA" = col_character(),
    "IN_FIN_NAOREEMB_PROUNI_INTEGR" = col_character(),
    "IN_FIN_NAOREEMB_PROUNI_PARCIAL" = col_character(),
    "IN_FIN_NAOREEMB_ESTADUAL" = col_character(),
    "IN_FIN_NAOREEMB_MUNICIPAL" = col_character(),
    "IN_FIN_NAOREEMB_PROG_IES" = col_character(),
    "IN_FIN_NAOREEMB_ENT_EXTERNA" = col_character(),
    "IN_FIN_NAOREEMB_OUTRA" = col_character(),
    "IN_APOIO_SOCIAL" = col_character(),
    "IN_APOIO_ALIMENTACAO" = col_character(),
    "IN_APOIO_BOLSA_PERMANENCIA" = col_character(),
    "IN_APOIO_BOLSA_TRABALHO" = col_character(),
    "IN_APOIO_MATERIAL_DIDATICO" = col_character(),
    "IN_APOIO_MORADIA" = col_character(),
    "IN_APOIO_TRANSPORTE" = col_character(),
    "IN_ATIVIDADE_EXTRACURRICULAR" = col_character(),
    "IN_COMPLEMENTAR_ESTAGIO" = col_character(),
    "IN_COMPLEMENTAR_EXTENSAO" = col_character(),
    "IN_COMPLEMENTAR_MONITORIA" = col_character(),
    "IN_COMPLEMENTAR_PESQUISA" = col_character(),
    "IN_BOLSA_ESTAGIO" = col_character(),
    "IN_BOLSA_EXTENSAO" = col_character(),
    "IN_BOLSA_MONITORIA" = col_character(),
    "IN_BOLSA_PESQUISA" = col_character(),
    "TP_ESCOLA_CONCLUSAO_ENS_MEDIO" = col_character(),
    "NU_ANO_INGRESSO" = col_integer(),
    .default = col_skip()
  ),
  skip = 7000420,  #Pular a linha das colunas
  n_max = 9565484 - 7000420,
  altrep = FALSE) %>%
  dplyr::arrange(CO_ALUNO_CURSO) %>%
  write_parquet(
    sink = "C:/microdados_censup/sup_aluno_parquet_12_14_15_19/sup_aluno_12_pt4.parquet",
    compression = "gzip",
    compression_level = 9,
    use_dictionary = FALSE) %>%
  system.time() %>%
  gc()


#======================import_enade===========================================

## Ober a lista de arquivos no diretório
arquivos <- fs::dir_info("C:/censup_novo_demo/censup_demo/enade_data/", glob = NULL)
print(arquivos[,c(1,3)])

#visualizando as primeiras linhas
enade_18 <- vroom("C:/censup_novo_demo/censup_demo/enade_data/microdados_enade_2018.txt",
                  delim = ";",
                  col_names = TRUE,
                  n_max = 1000,
                  locale = locale(encoding="latin1", decimal_mark = ","))

#verificar colunas
str(enade_18)


# Ler apenas a primeira linha para obter os nomes corretos das colunas
colunas <- names(vroom(
  "C:/censup_novo_demo/censup_demo/enade_data/microdados_enade_2018.txt",
  delim = ";",
  locale = locale(encoding = "latin1"),
  n_max = 1))  # Lendo apenas a primeira linha


# Carga completa
psico_enade_18 <- vroom("C:/censup_novo_demo/censup_demo/enade_data/microdados_enade_2018.txt",
                        delim = ";",
                        locale = locale(encoding = "latin1"),
                        col_names = colunas,  # Usa os nomes das colunas coletados no início
                        col_types =  cols("NU_ANO" = col_double(),
                                          "CO_IES" = col_integer(),
                                          "CO_GRUPO" = col_integer(),
                                          "CO_CURSO" = col_double(),
                                          "NU_IDADE" = col_character(),
                                          "TP_SEXO" = col_character(),
                                          "TP_PRES" = col_character(),
                                          "TP_PR_GER" = col_character(),
                                          "TP_PR_OB_FG" = col_character(),
                                          "TP_PR_DI_FG" = col_character(),
                                          "TP_PR_OB_CE" = col_character(),
                                          "TP_PR_DI_CE" = col_character(),
                                          "NT_GER" = col_character(),
                                          "NT_FG" = col_character(),
                                          "NT_OBJ_FG" = col_character(),
                                          "NT_DIS_FG" = col_character(),
                                          "NT_CE" = col_character(),
                                          "NT_OBJ_CE" = col_character(),
                                          "NT_DIS_CE" = col_character(),
                                          "QE_I02" = col_character(),#cor/raça
                                          "QE_I04" = col_character(),#escol pai
                                          "QE_I05" = col_character(),#escol mãe
                                          "QE_I08" = col_character(),#renda
                                          "QE_I17" = col_character(),#escola em
                                          .default = col_skip()),
                        skip = 1,  #Pular a linha das colunas
                        n_max = Inf,
                        altrep = FALSE) %>%
  dplyr::arrange(CO_GRUPO) %>%
  dplyr::filter(CO_GRUPO == 18)

readr::problems(psico_enade_18)
#ver NA's
colSums(is.na(psico_enade_18))
#dropar NA
psico_enade_18 <- psico_enade_18 %>% tidyr::drop_na(QE_I08)

#======================import_ENEM=============================================



##ENEM 2023##

#Ver número de linhas resultado escola
n_linhas <- vroom::vroom_lines("C:/enem_demo_craudinho/dem_enem_novo/enem_data/resultado_inteiro/MICRODADOS_ENEM_2023.csv")
length(n_linhas) #3,476,106
rm(n_linhas)
gc()


#visualizando as primeiras linhas
enem_23 <- vroom("C:/enem_demo_craudinho/dem_enem_novo/enem_data/resultado_inteiro/MICRODADOS_ENEM_2023.csv",
                 delim = ";",
                 col_names = TRUE,
                 n_max = 10,
                 locale = locale(encoding="latin1", decimal_mark = ","))

#verificar colunas
str(enem_23)


# Ler apenas a primeira linha para obter os nomes corretos das colunas
colunas <- names(vroom(
  "C:/enem_demo_craudinho/dem_enem_novo/enem_data/resultado_inteiro/MICRODADOS_ENEM_2023.csv",
  delim = ";",
  locale = locale(encoding = "latin1"),
  n_max = 1  # Lendo apenas a primeira linha
))


# Carga até 1,513,420
vroom("C:/enem_demo_craudinho/dem_enem_novo/enem_data/resultado_inteiro/MICRODADOS_ENEM_2023.csv",
      delim = ";",
      locale = locale(encoding = "latin1"),
      col_names = colunas,  # Usa os nomes das colunas coletados no início
      col_types =
        cols(
          "NU_INSCRICAO" = col_character(),
          "NU_ANO" = col_integer(),
          "TP_FAIXA_ETARIA" =col_integer(),
          "TP_SEXO" = col_character(),
          "TP_COR_RACA" = col_integer(),
          "TP_ESCOLA" = col_integer(),
          "TP_ENSINO" = col_integer(),
          "IN_TREINEIRO" = col_integer(),
          "CO_MUNICIPIO_ESC" = col_integer(),
          "CO_UF_ESC" = col_integer(),
          "SG_UF_ESC" = col_character(),
          "TP_DEPENDENCIA_ADM_ESC" = col_integer(),
          "TP_LOCALIZACAO_ESC" = col_integer(),
          "TP_SIT_FUNC_ESC" = col_integer(),
          "TP_PRESENCA_CN" = col_double(),
          "TP_PRESENCA_CH" = col_double(),
          "TP_PRESENCA_LC" = col_double(),
          "TP_PRESENCA_MT" = col_double(),
          "CO_PROVA_CN" = col_double(),
          "CO_PROVA_CH" = col_double(),
          "CO_PROVA_LC" = col_double(),
          "CO_PROVA_MT" = col_double(),
          "NU_NOTA_CN" = col_number(),
          "NU_NOTA_CH" = col_number(),
          "NU_NOTA_LC" = col_number(),
          "NU_NOTA_MT" = col_number(),
          "TX_RESPOSTAS_CN" = col_character(),
          "TX_RESPOSTAS_CH" = col_character(),
          "TX_RESPOSTAS_LC" = col_character(),
          "TX_RESPOSTAS_MT" = col_character(),
          "TP_LINGUA" = col_integer(),
          "TX_GABARITO_CN" = col_character(),
          "TX_GABARITO_CH" = col_character(),
          "TX_GABARITO_LC" = col_character(),
          "TX_GABARITO_MT" = col_character(),
          "TP_STATUS_REDACAO" = col_double(),
          "NU_NOTA_COMP1" = col_number(),
          "NU_NOTA_COMP2" = col_number(),
          "NU_NOTA_COMP3" = col_number(),
          "NU_NOTA_COMP4" = col_number(),
          "NU_NOTA_COMP5" = col_number(),
          "NU_NOTA_REDACAO" = col_number(),
          "Q001" = col_character(),#escol pai
          "Q002" = col_character(),#escol mãe
          "Q003" = col_character(),#grupo ocupacional pai
          "Q004" = col_character(),#grupo ocupacional mãe
          "Q006" = col_character(),#renda familiar
          .default = col_skip()
        ),
      skip = 1,  #Pular a linha das colunas
      n_max = Inf,
      altrep = FALSE) %>%
  dplyr::arrange(CO_UF_ESC)  %>%
  arrow::write_parquet(sink = "C:/enem_demo_craudinho/dem_enem_novo/parquet_enem/enem_23.parquet",
                       compression = "gzip",
                       compression_level = 9,
                       use_dictionary = FALSE) %>%
  system.time() %>% gc()

#========================proc_censup=========================================


#tratamento colunas de tipo de financiamento estudantil
#mesma lógica se aplicada para tratamento de colunas em sequencia (tipo de auxílio, tipo de ação afirmativa etc)

#função para tipo final de financiamento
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
mock_enade_censup_rais %>% dplyr::count(tipo_finan_geral, sort = TRUE) %>%
  dplyr::mutate(percentual = n / sum(n) * 100,
                n_acumulado = cumsum(n),
                pct_acumulado = cumsum(percentual))


#criar coluna de controle e coluna final para separar tipos
mock_enade_censup_rais <- mock_enade_censup_rais %>%
  dplyr::mutate(controle_tp_finan = str_detect(tipo_finan_geral, fixed("|"))) %>%
  dplyr::mutate(tipo_finan_geral_fin =
                  ifelse(controle_tp_finan == TRUE, "Mais de um", tipo_finan_geral)) %>%
  dplyr::mutate(controle_tp_finan_2 = str_detect(tipo_finan_geral, fixed("nr"))) %>%
  dplyr::mutate(tipo_finan_modal =
                  ifelse(controle_tp_finan_2 == TRUE, "Não reembolsável", "Reembolsável"))




#========================proc_enade enem=========================================
#função para estabelecer escolaridade dos pais
#mesma lógica aplicada para tratamento da coluna de escolaridade dos pais no ENEM
#padronizar caracteres
tem_superior <- function(x) {
  x <- toupper(trimws(as.character(x)))
  out <- ifelse(x %in% c("F","G"), 1L,
                ifelse(x %in% c("A","B","C","D","E","H"), 0L, NA_integer_)) # H = "Não sei" -> NA
  return(out)
}

#onsolida escolaridade dos pais (3 grupos)
fun_esc_pais <- function(col_esc_pai, col_esc_mae) {
  spai <- tem_superior(col_esc_pai)
  smae <- tem_superior(col_esc_mae)
  combinada  <- spai + smae
  saida <- dplyr::case_when(combinada == 0L ~ "Nenhum",
                            combinada == 1L ~ "Um",
                            combinada >= 2L ~ "Ambos")
  factor(saida, levels = c("Nenhum","Um","Ambos"))
}



#exemplo de uso
tibble::glimpse(psico_enade_18)

#mesma lógica se aplica a coluna escolaridade dos pais no ENEM
psico_enade_18 <- psico_enade_18 %>%
  dplyr::mutate(esc_pais = fun_esc_pais(col_esc_pai = QE_I04, col_esc_mae = QE_I05))

#verificar
psico_enade_18 %>% dplyr::count(esc_pais, sort=TRUE) %>%
  dplyr::mutate(percentual = n / sum(n) * 100,
                n_acumulado = cumsum(n),
                pct_acumulado = cumsum(percentual))


#função para mapear renda familiar
#criar vetores para MW
letras <- LETTERS[1:7]
letras
valores <- seq(0, by = 954*1.5, length.out = length(letras)) #mudar sequencias de acordo com gradação
#criar vetor
vetor_letras <- setNames(valores, letras)
vetor_letras
#printar
for (i in seq_along(vetor_letras)) {
  cat(names(vetor_letras)[i], "=", vetor_letras[i], ",")
}

#usar valor superior them dividir por mw
fun_renda_mw <- function(col_renda, mw) { #parametros = coluna renda, valor do salário minimo
  upper <- c(A = 954 ,B = 1908 ,C = 4293 ,D =  5724 ,E = 9540 ,F =  28620 ,G = Inf) #colar vetor númerico com base nas categorias de renda

  x <- toupper(trimws(as.character(col_renda)))#padronizar coluna com categorias para upper
  renda_upper <- upper[x]#colar coluna com categorias de renda
  renda_mw <- renda_upper / mw

  saida <- dplyr::case_when(renda_mw <= 3 ~ "≤3 SM",
                            renda_mw > 3 & renda_mw <= 6 ~ "3–6 SM",
                            renda_mw > 6 & renda_mw <= 10 ~ "6–10 SM",
                            TRUE ~ ">10 SM")
  return(saida)
}

#exemplo de uso
tibble::glimpse(psico_enade_18)

#mesma lógica se aplica a coluna renda no ENEM
psico_enade_18 <- psico_enade_18 %>%
  dplyr::mutate(renda_familiar = fun_renda_mw(col_renda = QE_I08, mw = 1320))

#verificar
psico_enade_18 %>% dplyr::count(renda_familiar, sort=TRUE) %>%
  dplyr::mutate(percentual = n / sum(n) * 100,
                n_acumulado = cumsum(n),
                pct_acumulado = cumsum(percentual))


#========================proc_rais============================================

# lookup para natureza jurídida granular por código (4 dígitos, sem hífen) da natureza júricdica do empregador-

nj_lookup <- tibble::tribble( ~codigo, ~rotulo_granular, ~rotulo_macro, ~rotulo_macro_granular,
                              # 1. Administração pública
                              1015, "Órgão Público do Poder Executivo Federal","Administração pública","Administração pública federal",
                              1023, "Órgão Público do Poder Executivo Estadual/DF","Administração pública","Administração pública estadual",
                              1031, "Órgão Público do Poder Executivo Municipal","Administração pública","Administração pública municipal",
                              1040, "Órgão Público do Poder Legislativo Federal","Administração pública","Administração pública federal",
                              1058, "Órgão Público do Poder Legislativo Estadual/DF","Administração pública","Administração pública estadual",
                              1066, "Órgão Público do Poder Legislativo Municipal","Administração pública","Administração pública municipal",
                              1074, "Órgão Público do Poder Judiciário Federal","Administração pública","Administração pública federal",
                              1082, "Órgão Público do Poder Judiciário Estadual","Administração pública","Administração pública estadual",
                              1104, "Autarquia Federal","Administração pública","Administração pública federal",
                              1112, "Autarquia Estadual/DF","Administração pública","Administração pública estadual",
                              1120, "Autarquia Municipal","Administração pública","Administração pública municipal",
                              1139, "Fundação Pública de Direito Público Federal","Administração pública","Administração pública federal",
                              1147, "Fundação Pública de Direito Público Estadual/DF","Administração pública","Administração pública estadual",
                              1155, "Fundação Pública de Direito Público Municipal","Administração pública","Administração pública municipal",
                              1163, "Órgão Público Autônomo da União","Administração pública","Administração pública federal",
                              1171, "Órgão Público Autônomo Estadual/DF","Administração pública","Administração pública estadual",
                              1180, "Órgão Público Autônomo Municipal","Administração pública","Administração pública municipal",
                              1210, "Consórcio Público de Direito Público (Associação Pública)","Administração pública","Consórcio Público (associação)",
                              1228, "Consórcio Público de Direito Privado","Administração pública","Consórcio Público (privado)",
                              1236, "Estado ou Distrito Federal","Administração pública","Administração pública estadual",
                              1244, "Município","Administração pública","Administração pública municipal",
                              1252, "Fundação Pública de Direito Privado Federal","Administração pública","Administração pública federal",
                              1260, "Fundação Pública de Direito Privado Estadual/DF","Administração pública","Administração pública estadual",
                              1279, "Fundação Pública de Direito Privado Municipal","Administração pública","Administração pública municipal",
                              1287, "Fundo Público da Administração Indireta Federal","Administração pública","Administração pública federal",
                              1295, "Fundo Público da Administração Indireta Estadual/DF","Administração pública","Administração pública estadual",
                              1309, "Fundo Público da Administração Indireta Municipal","Administração pública","Administração pública municipal",
                              1317, "Fundo Público da Administração Direta Federal","Administração pública","Administração pública federal",
                              1325, "Fundo Público da Administração Direta Estadual/DF","Administração pública","Administração pública estadual",
                              1333, "Fundo Público da Administração Direta Municipal","Administração pública","Administração pública municipal",
                              1341, "União","Administração pública","Administração pública federal",

                              # 2. Entidades empresariais
                              2011, "Empresa Pública","Entidades empresariais","Empresa Pública",
                              2038, "Sociedade de Economia Mista","Entidades empresariais","Sociedade empresarial",
                              2046, "Sociedade Anônima Aberta","Entidades empresariais","Sociedade empresarial",
                              2054, "Sociedade Anônima Fechada","Entidades empresariais","Sociedade empresarial",
                              2062, "Sociedade Empresária Limitada (LTDA)","Entidades empresariais","Sociedade empresarial",
                              2070, "Sociedade Empresária em Nome Coletivo", "Entidades empresariais","Sociedade empresarial",#nat jur 1996
                              2076, "Sociedade Empresária em Nome Coletivo","Entidades empresariais","Sociedade empresarial",
                              2089, "Sociedade Empresária em Comandita Simples","Entidades empresariais","Sociedade empresarial",
                              2097, "Sociedade Empresária em Comandita por Ações","Entidades empresariais","Sociedade empresarial",
                              2100, "Sociedade Mercantil de Capital e Indústria (extinta)","Entidades empresariais","Sociedade empresarial",
                              2127, "Sociedade em Conta de Participação","Entidades empresariais","Sociedade empresarial",
                              2135, "Empresário (Individual)","Entidades empresariais","Empresa individual",
                              2143, "Cooperativa","Entidades empresariais","Cooperativa",
                              2151, "Consórcio de Sociedades","Entidades empresariais","Consórcios",
                              2160, "Grupo de Sociedades","Entidades empresariais","Consórcios",
                              2178, "Estabelecimento, no Brasil, de Sociedade Estrangeira","Entidades empresariais","Consórcios",
                              2194, "Estabelecimento, no Brasil, de Empresa Binacional Argentino-Brasileira","Entidades empresariais","Empresa Pública",
                              2208, "Entidade Binacional Itaipu","Entidades empresariais","Empresa Pública",
                              2216, "Empresa Domiciliada no Exterior","Entidades empresariais","Empresa estrangeira",
                              2224, "Clube-Fundo de Investimento","Entidades empresariais","Fundo de investimento",
                              2232, "Sociedade Simples Pura","Entidades empresariais","Sociedade simples",
                              2240, "Sociedade Simples Limitada","Entidades empresariais","Sociedade simples",
                              2259, "Sociedade em Nome Coletivo (Simples)","Entidades empresariais","Sociedade simples",
                              2267, "Sociedade em Comandita Simples (Simples)","Entidades empresariais","Sociedade simples",
                              2275, "Sociedade Simples em Conta de Participação","Entidades empresariais","Sociedade simples",
                              2283, "Empresa Individual de Responsabilidade Limitada – EIRELI (empresária)*","Entidades empresariais","Empresa Individual",
                              2305,"Sociedade Limitada Unipessoal (SLU)","Entidades empresariais","Empresa Individual", #antiga EIRELI extinta
                              2321,"Sociedade Limitada Unipessoal (SLU) - advogados","Entidades empresariais","Sociedade simples",

                              # 3. Entidades sem fins lucrativos
                              3034, "Serviço Notarial e Registral (Cartório)","Entidades sem fins lucrativos","Cartório",
                              3042, "Organização Social","Entidades sem fins lucrativos","Organização Social",
                              3050, "OSCIP – Organização da Sociedade Civil de Interesse Público","Entidades sem fins lucrativos","Organização Social",
                              3069, "Outras Formas de Fundações Mantidas com Recursos Privados","Entidades sem fins lucrativos","Organização Social",
                              3077, "Serviço Social Autônomo (Sistema S)","Entidades sem fins lucrativos","Sistema S",
                              3085, "Condomínio Edilício","Entidades sem fins lucrativos","Condomínio Edilício",
                              3093, "Unidade Executora (PDDE)","Entidades sem fins lucrativos","Organização Social",
                              3107, "Comissão de Conciliação Prévia","Entidades sem fins lucrativos","Entidade sindical",
                              3115, "Entidade de Mediação e Arbitragem","Entidades sem fins lucrativos","Entidade sindical",
                              3123, "Partido político","Entidades sem fins lucrativos","Partido",
                              3131, "Entidade Sindical","Entidades sem fins lucrativos","Entidade sindical",
                              3204, "Estabelecimento, no Brasil, de Fundação/Associação Estrangeiras","Entidades sem fins lucrativos","Organismo internacional",
                              3212, "Fundação/Associação Domiciliada no Exterior","Entidades sem fins lucrativos","Organismo internacional",
                              3220, "Organização Religiosa","Entidades sem fins lucrativos","Organização religiosa",
                              3255, "Condomínio Edilício (variação antiga)**","Entidades sem fins lucrativos","Condomínio Edilício",
                              3263, "Organização Social (variação antiga)**","Entidades sem fins lucrativos","Organização social",
                              3301, "Condomínio Edilício (uso cadastral)","Entidades sem fins lucrativos","Condomínio Edilício",
                              3999, "Organização Social","Entidades sem fins lucrativos", "Organização Social",#natjur 1995

                              # 4. Pessoas físicas
                              4014, "Empresa Individual Imobiliária","Pessoas físicas","Empresa Individual",
                              4022, "Segurado Especial","Pessoas físicas","Segurado Especial",
                              4081, "Contribuinte individual","Pessoas físicas","MEI",
                              4120, "Pessoa Física (código local/variação)**","Pessoas físicas","Pessoas físicas",

                              # 5. Organizações internacionais/extra
                              5002, "Organização Internacional/Outras Instituições Extraterritoriais","Organizações internacionais","Organismo internacional",
                              5010, "Org. Internacional – variação cadastral**","Organizações internacionais","Organismo internacional",
                              5029, "Org. Internacional – variação cadastral**","Organizações internacionais","Organismo internacional",
                              5037, "Org. Internacional – variação cadastral**","Organizações internacionais","Organismo internacional"
)

# observações:
# EIRELI foi extinta (Lei 14.195/2021), mas ainda aparece em bases históricas.
# Alguns códigos “variantes” existem em bases administrativas e replicam categorias da tabela principal.
# manter rótulos para não perder linhas; ajuste conforme seu dicionário institucional.

#aplica  para cria "tipo_empregador_granular" ---
rotulo_macro_gran <- nj_lookup$rotulo_macro_granular
tibble::glimpse(nj_lookup)
base::paste(rotulo_macro_gran, collapse = '","')

#padronizar
nj_lookup <- nj_lookup %>% dplyr::mutate(codigo = as.character(codigo))
#verificar
colSums(is.na(mock_censup_rais))

#dropar NA
mock_censup_rais <- mock_censup_rais %>% tidyr::drop_na(natureza_juridica)

#separar dataset
dados_emprego_granular  <- mock_censup_rais %>%
  dplyr::left_join(nj_lookup, by =
                     c("natureza_juridica" = "codigo"),
                   keep = NULL,
                   na_matches = c("na", "never")) %>%
  dplyr::mutate(tipo_empregador_macro_gran =
                  forcats::fct_relevel(rotulo_macro_granular,
                                       "Administração pública federal",
                                       "Administração pública estadual",
                                       "Administração pública municipal",
                                       "Administração pública federal",
                                       "Administração pública estadual",
                                       "Administração pública municipal",
                                       "Administração pública federal",
                                       "Administração pública estadual",
                                       "Administração pública federal",
                                       "Administração pública estadual",
                                       "Administração pública municipal",
                                       "Administração pública federal",
                                       "Administração pública estadual",
                                       "Administração pública municipal",
                                       "Administração pública federal",
                                       "Administração pública estadual",
                                       "Administração pública municipal",
                                       "Consórcio Público (associação)",
                                       "Consórcio Público (privado)",
                                       "Administração pública estadual",
                                       "Administração pública municipal",
                                       "Administração pública federal",
                                       "Administração pública estadual",
                                       "Administração pública municipal",
                                       "Administração pública federal",
                                       "Administração pública estadual",
                                       "Administração pública municipal",
                                       "Administração pública federal",
                                       "Administração pública estadual",
                                       "Administração pública municipal",
                                       "Administração pública federal",
                                       "Empresa Pública",
                                       "Sociedade empresarial",
                                       "Sociedade empresarial",
                                       "Sociedade empresarial",
                                       "Sociedade empresarial",
                                       "Sociedade empresarial",
                                       "Sociedade empresarial",
                                       "Sociedade empresarial",
                                       "Sociedade empresarial",
                                       "Sociedade empresarial",
                                       "Empresa individual",
                                       "Cooperativa",
                                       "Consórcios",
                                       "Consórcios",
                                       "Consórcios",
                                       "Empresa Pública",
                                       "Empresa Pública",
                                       "Sociedade simples",
                                       "Sociedade simples",
                                       "Sociedade simples",
                                       "Sociedade simples",
                                       "Sociedade simples",
                                       "Empresa Individual",
                                       "Empresa Individual",
                                       "Sociedade simples",
                                       "Cartório",
                                       "Organização Social",
                                       "Organização Social",
                                       "Organização Social",
                                       "Sistema S",
                                       "Fundo de investimento",
                                       "Partido",
                                       "Condomínio Edilício",
                                       "Organização Social",
                                       "Entidade sindical",
                                       "Entidade sindical",
                                       "Entidade sindical",
                                       "Organismo internacional",
                                       "Organismo internacional",
                                       "Organização religiosa",
                                       "Condomínio Edilício",
                                       "Organização social",
                                       "Condomínio Edilício",
                                       "Organização Social",
                                       "Empresa Individual",
                                       "Segurado Especial",
                                       "MEI",
                                       "Pessoas físicas",
                                       "Organismo internacional",
                                       "Organismo internacional",
                                       "Organismo internacional",
                                       "Organismo internacional"))
#verificar
colSums(is.na(dados_emprego_granular))

#separar df_sum
df_sum <-dados_emprego_granular %>%
  dplyr::filter(valor_remuneracao_dezembro > 0 &
                  quantidade_horas_contratadas >= 40) %>%
  dplyr::group_by(tp_categoria_administrativa_fct,
                  rotulo_granular,
                  tipo_empregador_macro_gran,
                  quantidade_horas_contratadas,
                  tp_ocupacao,
                  natureza_juridica,
                  tempo_emprego_anos,
                  tp_finan_reemb,
                  tp_finan_naoreemb,
                  tp_cor_raca, co_curso) %>%
  dplyr::summarise(med = median(valor_remuneracao_dezembro, na.rm = TRUE),
                   .groups = "drop")



# listas auxiliares de keys para tratamento (trechos do rótulo granular que identificam o grupo)
pub_ocp_keys <- c("Órgão Público", "Autarquia", "Fundação Pública", "Consórcio Público",
                  "Estado ou Distrito Federal", "Município", "União", "Fundo Público")

epsem_ocp_keys <- c("Empresa Pública", "Sociedade de Economia Mista", "Entidade Binacional Itaipu")

priv_ocp_keys <- c("Sociedade Anônima", "Sociedade Empresária", "Empresário (Individual)",
                   "Cooperativa", "Consórcio de Sociedades", "Grupo de Sociedades",
                   "Estabelecimento, no Brasil, de Sociedade Estrangeira",
                   "Empresa Domiciliada no Exterior", "Clube/Fundo de Investimento",
                   "EIRELI")

terc_ocp_keys <- c("Serviço Social Autônomo", "Organização Social", "OSCIP",
                   "Fundação/Associação", "Associação privada", "Condomínio Edilício",
                   "Serviço Notarial", "Entidade Sindical", "Partido Político",
                   "Unidade Executora", "Comissão de Conciliação", "Entidade de Mediação",
                   "Organização Religiosa")

pf_ocp_keys <- c("Contribuinte", "Pessoa Física", "Segurado Especial",
                 "Empresa Individual Imobiliária")

org_int_keys <- c("Organização Internacional", "Instituições Extraterritoriais")

# função helper: testa se qualquer chave aparece no rótulo
any_key <- function(lbl, keys) {
  purrr::map_lgl(lbl, ~ any(stringr::str_detect(.x, stringr::regex(keys, ignore_case = TRUE))))
}


#separar df empregro granular
dados_emprego_granular <- dados_emprego_granular %>%
  mutate(tipo_empregador_macro_gran_fct = case_when(
    any_key(rotulo_granular, pub_ocp_keys)   ~ "Administração pública",
    any_key(rotulo_granular, epsem_ocp_keys) ~ "Público empresarial (EP/SEM)",
    any_key(rotulo_granular,priv_ocp_keys)  ~ "Empresarial privada",
    any_key(rotulo_granular, terc_ocp_keys)  ~ "Terceiro setor / sem fins",
    any_key(rotulo_granular,pf_ocp_keys)    ~ "Pessoas físicas / contribuintes",
    any_key(rotulo_granular, org_int_keys)   ~ "Organizações internacionais / extra",
    TRUE ~ "Outros"),
    tipo_empregador_macro_gran_fct = fct_relevel(factor(tipo_empregador_macro_gran_fct),
                                                 "Administração pública",
                                                 "Público empresarial (EP/SEM)",
                                                 "Empresarial privada",
                                                 "Terceiro setor / sem fins",
                                                 "Pessoas físicas / contribuintes",
                                                 "Organizações internacionais / extra",
                                                 "Outros", "Desconhecido"))

#tratamento de rendimento

#função
calcula_salario_hora_rais <- function(df,#dataframe
                                      col_remun,#coluna de remuneração (pode ser média ou mensal)
                                      col_horas_sem,#coluna das horas contratadas
                                      semanas_mes = 4.5,#regra de multiplicação horas/mes
                                      faixas_hrs,#paramentro aberto para calcular para faixas de horas específicas
                                      quantile,#vetor quantis de cauda e cabeça para cortar outliers
                                      drop_zero_neg = TRUE,#dropar zero negativo
                                      nova_col) {#nome da nova coluna (hora mensal ou média)

  col_remun <- sym(col_remun) #criar vetor da coluna
  col_horas <- sym(col_horas_sem)#criar vetor da coluna
  out <- df %>% #dataframe them saída
    dplyr::mutate(.remun_mensal = as.numeric(!!col_remun),#converter para númerico
           .horas_sem  = as.numeric(!!col_horas)) %>%   # Filtros básicos para remover NA's
    { if (drop_zero_neg) filter(., !is.na(.remun_mensal), .remun_mensal > 0) else . } %>%
    dplyr::filter(!is.na(.horas_sem), .horas_sem > 0) %>%
    dplyr::filter(between(.horas_sem, faixas_hrs[1], faixas_hrs[2])) %>% #corta o cálculo de acordo com inicio e fim da faixa de horas
    dplyr::filter(between(.remun_mensal,quantile[1], quantile[2])) %>% #corta cauda e cabeça de acordo com distribuição quantilica estabelecida
    dplyr::mutate(.horas_mes = .horas_sem * semanas_mes, #converte horas/mes
           !!nova_col := .remun_mensal / .horas_mes) %>% #calcula valor hora
    select(-.remun_mensal, -.horas_sem, -.horas_mes) #exclui colunas, mudar se quiser manter

  return(out) #dataframe de sáida
}



#-----------------------------------------
# Exemplo de uso
# RAIS 2022:
# - valor_remuneracao_media: remuneração média nominal no ano
# - valor_remuneracao_dezembro: remuneração nominal de dezembro
# - quantidade_horas_contratadas: horas semanais contratadas
#-----------------------------------------

# 1) A partir da remuneração MÉDIA nominal
tibble::glimpse(dados_bloco_iv)

#separar vetor quantílico para médio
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

#separar vetor quantílico para mensal
q_renda_dez <- dados_bloco_iv %>%
  dplyr::filter(valor_remuneracao_dezembro > 0 ) %>%
  dplyr::pull(valor_remuneracao_dezembro) %>%
  stats::quantile(probs = c(0.05, 0.95), na.rm = TRUE) #cauda e cabeça da nota 5
print(q_renda_dez)

# 2) rodar partir da remuneração de DEZEMBRO nominal
rais_sal_hora_dez <- calcula_salario_hora_rais(
  df = dados_bloco_iv,
  col_remun = "valor_remuneracao_dezembro",
  col_horas_sem = "quantidade_horas_contratadas",
  semanas_mes = 4.5,
  faixas_hrs = c(10:20),
  quantile = q_renda_dez,
  nova_col = "sal_hora_dez")

#verificar
tibble::glimpse(mock_censup_rais_emp_granular)

#======================OBSERVAÇÕES GERAIS=======================================
#1. A base e a lógica das funções foram replicadas no ambiente do sedap
#2. colunas que não precisaram de mapeamento complexo foram tratadas com códigos duros: ifelse, mutate etc;
#3. depois de tratados os datasets foram juntados com:
#   a)inner_join(rais - > censo superior)
#   b)left_join(rais+censo superior -> colunas auxiliares como renda, escolaridade dos pais etc)

#4. Parâmentros para os jois

x = dataset_maior
y = dataset_menor
by = "CPF_MASC"
sufix = c(".x", ".y")
keep = FALSE
multiple = "all"
relationship = "many-to-one" #o dataframe de formados da psicologia foi unificado por CPF para simplificar, 11 mil casos foram descartados




