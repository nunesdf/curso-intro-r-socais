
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

getwd()


#======================import proc censup_novo==================================




## Ober a lista de arquivos no diretório
arquivos <- fs::dir_info("C:/censup_novo_demo/censup_demo/extracao_produto_cfp/microdata_novo/curso", glob = NULL)
print(arquivos[,c(1,3)])



##carga sup_aluno 2013 -> mesma importação aplicada a RAIS

#Ver número de linhas
n_linhas <- vroom::vroom_lines("C:/censup_novo_demo/censup_demo/extracao_produto_cfp/microdata_novo/curso/MICRODADOS_CADASTRO_CURSOS_2013.CSV")
length(n_linhas) #9,565,484


#visualizando as primeiras linhas
cad_curso_13 <- vroom("C:/censup_novo_demo/censup_demo/extracao_produto_cfp/microdata_novo/curso/MICRODADOS_CADASTRO_CURSOS_2013.CSV",
                      delim = ";",
                      col_names = TRUE,
                      n_max = Inf,
                      locale = locale(encoding="latin1")) %>%
  dplyr::rename_all(tolower) %>%
  dplyr::mutate(co_cine_rotulo = co_cine_rotulo %>%
                  str_trim() %>%
                  stringr::str_replace_all('^"+', "") %>%# remove aspas do início
                  stringr::str_replace_all('"+$', "")) %>% # remove aspas do fim
  dplyr::filter(co_cine_rotulo == "0313P01")
glimpse(cad_curso_13)


cad_curso_14 <- vroom("C:/censup_novo_demo/censup_demo/extracao_produto_cfp/microdata_novo/curso/MICRODADOS_CADASTRO_CURSOS_2014.CSV",
                      delim = ";",
                      col_names = TRUE,
                      n_max = Inf,
                      locale = locale(encoding="latin1")) %>%
  dplyr::rename_all(tolower) %>%
  dplyr::mutate(co_cine_rotulo = co_cine_rotulo %>%
                  str_trim() %>%
                  stringr::str_replace_all('^"+', "") %>%# remove aspas do início
                  stringr::str_replace_all('"+$', "")) %>% # remove aspas do fim
  dplyr::filter(co_cine_rotulo == "0313P01")




cad_curso_15 <- vroom("C:/censup_novo_demo/censup_demo/extracao_produto_cfp/microdata_novo/curso/MICRODADOS_CADASTRO_CURSOS_2015.CSV",
                      delim = ";",
                      col_names = TRUE,
                      n_max = Inf,
                      locale = locale(encoding="latin1")) %>%
  dplyr::rename_all(tolower) %>%
  dplyr::mutate(co_cine_rotulo = co_cine_rotulo %>%
                  str_trim() %>%
                  stringr::str_replace_all('^"+', "") %>%# remove aspas do início
                  stringr::str_replace_all('"+$', "")) %>% # remove aspas do fim
  dplyr::filter(co_cine_rotulo == "0313P01")


cad_curso_16 <- vroom("C:/censup_novo_demo/censup_demo/extracao_produto_cfp/microdata_novo/curso/MICRODADOS_CADASTRO_CURSOS_2016.CSV",
                     delim = ";",
                     col_names = TRUE,
                     n_max = Inf,
                     locale = locale(encoding="latin1")) %>%
  dplyr::rename_all(tolower) %>%
  dplyr::mutate(co_cine_rotulo = co_cine_rotulo %>%
                  str_trim() %>%
                  stringr::str_replace_all('^"+', "") %>%# remove aspas do início
                  stringr::str_replace_all('"+$', "")) %>% # remove aspas do fim
  dplyr::filter(co_cine_rotulo == "0313P01")



cad_curso_17 <- vroom("C:/censup_novo_demo/censup_demo/extracao_produto_cfp/microdata_novo/curso/MICRODADOS_CADASTRO_CURSOS_2017.CSV",
                      delim = ";",
                      col_names = TRUE,
                      n_max = Inf,
                      locale = locale(encoding="latin1")) %>%
  dplyr::rename_all(tolower) %>%
  dplyr::mutate(co_cine_rotulo = co_cine_rotulo %>%
                  str_trim() %>%
                  stringr::str_replace_all('^"+', "") %>%# remove aspas do início
                  stringr::str_replace_all('"+$', "")) %>% # remove aspas do fim
  dplyr::filter(co_cine_rotulo == "0313P01")



cad_curso_18 <- vroom("C:/censup_novo_demo/censup_demo/extracao_produto_cfp/microdata_novo/curso/MICRODADOS_CADASTRO_CURSOS_2018.CSV",
                      delim = ";",
                      col_names = TRUE,
                      n_max = Inf,
                      locale = locale(encoding="latin1")) %>%
  dplyr::rename_all(tolower) %>%
  dplyr::mutate(co_cine_rotulo = co_cine_rotulo %>%
                  str_trim() %>%
                  stringr::str_replace_all('^"+', "") %>%# remove aspas do início
                  stringr::str_replace_all('"+$', "")) %>% # remove aspas do fim
  dplyr::filter(co_cine_rotulo == "0313P01")



cad_curso_19 <- vroom("C:/censup_novo_demo/censup_demo/extracao_produto_cfp/microdata_novo/curso/MICRODADOS_CADASTRO_CURSOS_2019.CSV",
                      delim = ";",
                      col_names = TRUE,
                      n_max = Inf,
                      locale = locale(encoding="latin1")) %>%
  dplyr::rename_all(tolower) %>%
  dplyr::mutate(co_cine_rotulo = co_cine_rotulo %>%
                  str_trim() %>%
                  stringr::str_replace_all('^"+', "") %>%# remove aspas do início
                  stringr::str_replace_all('"+$', "")) %>% # remove aspas do fim
  dplyr::filter(co_cine_rotulo == "0313P01")




cad_curso_20 <- vroom("C:/censup_novo_demo/censup_demo/extracao_produto_cfp/microdata_novo/curso/MICRODADOS_CADASTRO_CURSOS_2020.CSV",
                      delim = ";",
                      col_names = TRUE,
                      n_max = Inf,
                      locale = locale(encoding="latin1")) %>%
  dplyr::rename_all(tolower) %>%
  dplyr::mutate(co_cine_rotulo = co_cine_rotulo2 %>%
                  str_trim() %>%
                  stringr::str_replace_all('^"+', "") %>%# remove aspas do início
                  stringr::str_replace_all('"+$', "")) %>% # remove aspas do fim
 dplyr::filter(co_cine_rotulo == "0313P01")


cad_curso_21 <- vroom("C:/censup_novo_demo/censup_demo/extracao_produto_cfp/microdata_novo/curso/MICRODADOS_CADASTRO_CURSOS_2021.CSV",
                      delim = ";",
                      col_names = TRUE,
                      n_max = Inf,
                      locale = locale(encoding="latin1")) %>%
  dplyr::rename_all(tolower) %>%
  dplyr::mutate(co_cine_rotulo = co_cine_rotulo %>%
                  str_trim() %>%
                  stringr::str_replace_all('^"+', "") %>%# remove aspas do início
                  stringr::str_replace_all('"+$', "")) %>% # remove aspas do fim
  dplyr::filter(co_cine_rotulo == "0313P01")


cad_curso_22 <- vroom("C:/censup_novo_demo/censup_demo/extracao_produto_cfp/microdata_novo/curso/MICRODADOS_CADASTRO_CURSOS_2022.CSV",
                      delim = ";",
                      col_names = TRUE,
                      n_max = Inf,
                      locale = locale(encoding="latin1")) %>%
  dplyr::rename_all(tolower) %>%
  dplyr::mutate(co_cine_rotulo = co_cine_rotulo %>%
                 str_trim() %>%
                 stringr::str_replace_all('^"+', "") %>%# remove aspas do início
                stringr::str_replace_all('"+$', "")) %>% # remove aspas do fim
 dplyr::filter(co_cine_rotulo == "0313P01")


cad_curso_23 <- vroom("C:/censup_novo_demo/censup_demo/extracao_produto_cfp/microdata_novo/curso/MICRODADOS_CADASTRO_CURSOS_2023.CSV",
                      delim = ";",
                      col_names = TRUE,
                      n_max = Inf,
                      locale = locale(encoding="latin1")) %>%
  dplyr::rename_all(tolower) %>%
  dplyr::mutate(co_cine_rotulo = co_cine_rotulo %>%
                  str_trim() %>%
                  stringr::str_replace_all('^"+', "") %>%# remove aspas do início
                  stringr::str_replace_all('"+$', "")) %>% # remove aspas do fim
  dplyr::filter(co_cine_rotulo == "0313P01")


#Consolidar nova base de microdados

#separar colunas
cols<-c("nu_ano_censo","co_regiao","co_uf","co_municipio",
        "tp_categoria_administrativa","co_ies","co_curso",
        "qt_vg_total","qt_conc","qt_conc_fem","qt_conc_masc",
        "qt_conc_0_17","qt_conc_18_24","qt_conc_25_29","qt_conc_30_34",
        "qt_conc_35_39","qt_conc_40_49","qt_conc_50_59","qt_conc_60_mais",
        "qt_conc_branca","qt_conc_preta","qt_conc_parda","qt_conc_amarela",
        "qt_conc_indigena","qt_conc_cornd","qt_conc_financ","qt_conc_financ_reemb",
        "qt_conc_fies","qt_conc_rpfies","qt_conc_financ_reemb_outros",
        "qt_conc_financ_nreemb","qt_conc_prounii","qt_conc_prounip","qt_conc_procescpublica",
        "qt_conc_procescprivada","qt_conc_procnaoinformada","qt_conc_apoio_social",
        "qt_conc_ativ_extracurricular","qt_conc_reserva_vaga","qt_conc_rvredepublica",
        "qt_conc_rvpdef","qt_conc_rvpdef","qt_conc_rvsocial_rf","qt_conc_rvoutros",
        "qt_conc_nrpfies","qt_conc_financ_nreemb_outros")


#selecionar colunas
cad_curso_13 <- cad_curso_13 %>% dplyr::select(all_of(cols))
cad_curso_14 <- cad_curso_14 %>% dplyr::select(all_of(cols))
cad_curso_15 <- cad_curso_15 %>% dplyr::select(all_of(cols))
cad_curso_16 <- cad_curso_16 %>% dplyr::select(all_of(cols))
cad_curso_17 <- cad_curso_17 %>% dplyr::select(all_of(cols))
cad_curso_18 <- cad_curso_18 %>% dplyr::select(all_of(cols))
cad_curso_19 <- cad_curso_19 %>% dplyr::select(all_of(cols))
cad_curso_20 <- cad_curso_20 %>% dplyr::select(all_of(cols))
cad_curso_21 <- cad_curso_21 %>% dplyr::select(all_of(cols))
cad_curso_22 <- cad_curso_22 %>% dplyr::select(all_of(cols))
cad_curso_23 <- cad_curso_23 %>% dplyr::select(all_of(cols))

#juntar
cad_curso_final <- bind_rows(cad_curso_13, cad_curso_14, cad_curso_15,
                             cad_curso_16, cad_curso_17,cad_curso_18,
                             cad_curso_19, cad_curso_20, cad_curso_21)

#juntar faltante
cad_curso_final_fat <- bind_rows(cad_curso_final, cad_curso_22, cad_curso_23)
rm(cad_curso_22, cad_curso_23)

#remover
rm(cad_curso_13, cad_curso_14, cad_curso_15,
   cad_curso_16, cad_curso_17,cad_curso_18,
   cad_curso_19, cad_curso_20, cad_curso_21)

#desfragmentar
gc()

saveRDS(cad_curso_final_fat, file = "extracao_produto_cfp/dataframes/micro_censup_12_23_consol_fat.rds")

#consolidar colunas a partir do EMEC -> TRAZER BASE E-MEC

## Ober a lista de arquivos no diretório
arquivos <- fs::dir_info("bases_emec", glob = NULL)
print(arquivos[,c(1,3)])


#trazer base de extintos
emec_psico_ext <- vroom("bases_emec/emec_ext.csv",
                    delim = ";",
                    col_names = TRUE,
                    n_max = Inf,
                    locale = locale(encoding="UTF-8"))


#trazer base de em extinção
emec_psico_em_ext <- vroom("bases_emec/emec_em_ext.csv",
                        delim = ";",
                        col_names = TRUE,
                        n_max = Inf,
                        locale = locale(encoding="UTF-8"))


#trazer base de em atividade
emec_psico_em_atv <- vroom("bases_emec/emec_atividade.csv",
                           delim = ";",
                           col_names = TRUE,
                           n_max = Inf,
                           locale = locale(encoding="UTF-8"))


#juntar
emec_consol <- bind_rows(emec_psico_ext, emec_psico_em_ext,emec_psico_em_atv)
#verificar
tibble::glimpse(emec_consol)



#renomear
emec_consol_psico <- emec_consol %>%
  dplyr::rename("co_ies" = "Código da IES",
                "sigla_ies" = "Sigla da IES",
                "tp_categoria_administrativa" = "Categoria Administrativa",
                "nome_ies" = "Nome da IES",
                "tp_situacao_ies" = "Situaçao da IES",
                "co_curso" = "Código do Curso",
                "nome_curso" = "Nome do Curso",
                "curso_situacao" = "Situação do Curso",
                "co_municipio" = "Código do Município",
                "sigla_uf" = "UF",
                "qtd_vagas" = "Qt. Vagas Autorizadas",
                "carga_horaria" = "Carga Horária",
                "periodicidade" = "Tipo de Periodicidade",
                "qtd_vagas_integral" = "Quantitativo de Vagas - Integral",
                "qtd_vagas_matutino" = "Quantitativo de Vagas - Matutino",
                "qtd_vagas_vespertino" = "Quantitativo de Vagas - Vespertino",
                "qtd_vagas_noturno" = "Quantitativo de Vagas - Noturno",
                "dt_inicio_funcionamento" = "Início Funcionamento",
                "dt_criacao" = "Data Ato de Criação",
                "co_cine_rotulo" = "Código Rótulo CINE",
                "nome_rotulo_cine" = "Rótulo CINE")


#verificar colunas
str(emec_consol_psico)
readr::problems(emec_consol_psico)
tibble::glimpse(emec_consol_psico)


#separar colunas
cols <- c("co_ies",
          "sigla_ies",
          "tp_categoria_administrativa",
          "nome_ies",
          "tp_situacao_ies",
          "co_curso",
          "nome_curso",
          "curso_situacao",
          "co_municipio",
          "sigla_uf",
          "qtd_vagas",
          "carga_horaria",
          "periodicidade",
          "qtd_vagas_integral",
          "qtd_vagas_matutino",
          "qtd_vagas_vespertino",
          "qtd_vagas_noturno",
          "dt_inicio_funcionamento",
          "dt_criacao",
          "co_cine_rotulo",
          "nome_rotulo_cine")

#selecionar colunas
emec_consol_psico <- emec_consol_psico %>% dplyr::select(all_of(cols))
#verificar colunas
tibble::glimpse(emec_consol_psico)

#individualizar
emec_psico_unq <- emec_consol_psico %>% dplyr::distinct(co_curso, .keep_all = TRUE)

#criar colunas de turmas
emec_psico_unq <- emec_psico_unq %>%
  mutate(across(starts_with("qtd_vagas_"),
                ~ if_else(is.na(.x), 0L, 1L), # NA -> 0, qualquer outro valor -> 1
                .names = "in_{.col}")) %>%# cria colunas novas prefixadas com in_
  # renomeia: in_qtd_vagas_integral -> in_integral (etc.)
  rename_with(~ sub("^in_qtd_vagas_", "in_", .x), starts_with("in_qtd_vagas_"))

#verificar colunas
tibble::glimpse(emec_psico_unq)


#criar base consolidada curso ->n_tumras->n_vagas

#separar colunas da base de microdados
tibble::glimpse(cad_curso_final)

#
cols_micro <- cad_curso_final %>%
  dplyr::select(co_curso, nu_ano_censo, co_uf, co_municipio, co_ies,
                tp_categoria_administrativa, qt_vg_total)
#individualizar
cols_micro <- cols_micro %>% dplyr::distinct(co_curso, .keep_all = TRUE)

#separar colunas da base emec
tibble::glimpse(emec_psico_unq)

#
cols_emec <- emec_psico_unq %>%
  dplyr::select(co_curso, in_integral, in_matutino, in_vespertino,
                in_noturno, dt_criacao)


#criar coluna com ano de criação
cols_emec <- cols_emec %>%
  dplyr::mutate(ano_criacao =
                  as.integer(str_extract(as.character(dt_criacao), "\\d{4}"))) %>%
  dplyr::select(-dt_criacao)

colSums(is.na(cols_emec))

#trazer colunas da base antiga
col_mock <- mock_sup_curso %>% dplyr::select(co_curso, in_integral, in_matutino, in_vespertino,
                                              in_noturno, ano_criacao)

col_mock <- col_mock %>% dplyr::mutate(in_integral = as.integer(in_integral))
col_mock <- col_mock %>% dplyr::mutate(in_matutino = as.integer(in_matutino))
col_mock <- col_mock %>% dplyr::mutate(in_vespertino = as.integer(in_vespertino))
col_mock <- col_mock %>% dplyr::mutate(in_noturno = as.integer(in_noturno))
col_mock <- col_mock %>% dplyr::mutate(ano_criacao = as.integer(ano_criacao))

#juntar tudo
cols_consol <- bind_rows(col_mock, cols_emec)

colSums(is.na(cols_consol))

#individualizar
cols_consol <- cols_consol %>% dplyr::distinct(co_curso, .keep_all = TRUE)



#juntar
col_curso_censo_final <- inner_join(cols_micro,
                                   cols_consol,
                                    by = "co_curso")

#verificar
colSums(is.na(col_curso_censo_final))


col_curso_censo_final <- col_curso_censo_final %>% dplyr::distinct(co_curso, .keep_all = TRUE)
glimpse(col_curso_censo_final)


#carregue os RDS com esses nomes
readRDS("dataframes/censup_curso_13_23_consolidado.rds")
readRDS("dataframes/microdata_sup_13_23_consolidado.rds")

#troque para os nomes MOCK para não precisar alterar os códigos
censup_curso
mock_sup_curso <- censup_curso_13_23_consolidado


#separar número de formados
# Calcular total de egressos por linha e no total
cols <- cad_curso_13 %>% names()

#use essa função para printar com parametros
for (i in seq_along(cols)) {
  cat(names(cols)[i], '"', cols[i], '",')
}

#adicionamente, pode usar isso aqui tambem
#collapsar e printar colunas para facilitar seleção e retulagem
tibble::glimpse(mock_sup_curso)
cols <- mock_sup_curso %>%
  dplyr::select(in_fin_reemb_fies:in_fin_naoreemb_ent_externa) %>% names()
paste(cols, collapse = "','")


#calcular formados por ano
formados_ano <- microdata_sup_13_23_consolidado %>%
  dplyr::group_by(nu_ano_censo) %>%
  dplyr::summarise(total_formados = sum(qt_conc), .groups = "drop")

#calcular formados por UF
formados_uf <- microdata_sup_13_23_consolidado %>%
  dplyr::group_by(co_uf) %>%
  dplyr::summarise(total_formados = sum(qt_conc), .groups = "drop")

#calcular formados por tipo de IES
formados_tp_ies <- microdata_sup_13_23_consolidado %>%
  dplyr::group_by(tp_categoria_administrativa, co_uf) %>%
  dplyr::summarise(total_formados = sum(qt_conc), .groups = "drop")



#separar dataframe
df_acumulado_formados <- microdata_sup_13_23_consolidado %>%
  dplyr::group_by(tp_categoria_administrativa, co_uf) %>% #agrupar
  dplyr::summarise(num_formados = sum(qt_conc),.groups = 'drop') %>%
  dplyr::filter(!co_uf == 0) %>% tidyr::drop_na(co_uf)

#aponte os datrames para a pasta do bookdown e rode lá
saveRDS(df_long_acumulado, file = "C:/bookdown_cfp-2/bookdown-cfp/data/raw/df_acumulado_cursos.rds")






tibble::glimpse(mock_sup_curso)



col_tuma_emec <- cursos_psico_unq %>% dplyr::select(co_curso, qtd_vagas_integral, qtd_vagas_matutino,
                                                    qtd_vagas_vespertino, qtd_vagas_noturno,dt_criacao)
colSums(is.na(cursos_psico_unq))

library(dplyr)

cursos_psico_unq <- cursos_psico_unq %>%
  mutate(across(starts_with("qtd_vagas_"),
                ~ if_else(is.na(.x), 0L, 1L), # NA -> 0, qualquer outro valor -> 1
                .names = "in_{.col}")) %>%# cria colunas novas prefixadas com in_
  # renomeia: in_qtd_vagas_integral -> in_integral (etc.)
  rename_with(~ sub("^in_qtd_vagas_", "in_", .x), starts_with("in_qtd_vagas_"))


cursos_psico_unq %>% dplyr::count(dt_criacao) %>% print(n = Inf)


cursos_psico_unq <- cursos_psico_unq %>% dplyr::mutate(dt_criacao = as.character(dt_criacao))
tibble::glimpse(cursos_psico_unq)

cursos_psico_unq <- cursos_psico_unq %>%
  dplyr::mutate(ano_criacao = as.integer(str_extract(as.character(dt_criacao), "\\d{4}")))

col_turma_emec <- cursos_psico_unq %>% dplyr::select(co_curso, in_integral, in_matutino,
                                                     in_vespertino, in_noturno,dt_criacao)

tibble::glimpse(col_turma_emec)
tibble::glimpse(col_turma)

col_turma <- col_turma %>% dplyr::mutate(across(in_integral:in_noturno, as.integer))

col_turma <- col_turma %>% dplyr::mutate(ano_criacao = as.integer(ano_criacao))

tibble::glimpse(col_turma)

col_cursos <- bind_rows(col_turma, col_turma_emec)

col_tp_adm <- cursos_psico_unq %>% select(co_curso, tp_categoria_administrativa)


col_cursos <- left_join(col_cursos,
                        col_tp_adm,
                        by = "co_curso")


tibble::glimpse(col_cursos)
tibble::glimpse(col_curso_censo_final)

col_cursos <- col_cursos %>% dplyr::select(-dt_criacao)



col_curso_censo_final <- inner_join(col_curso_censo1,
                                    col_tp_adm,
                                    by = "co_curso")

colSums(is.na(col_curso_censo_final))


col_cursos_unq <- col_cursos %>% dplyr::distinct(co_curso, .keep_all = TRUE)

col_sup_curso <- mock_sup_curso %>% dplyr::select()






col_curso_censo <- cad_curso_final %>% dplyr::distinct(co_curso)


col_curso_censo_final <- inner_join(col_curso_censo,
                                    col_cursos_unq,
                                    by = "co_curso")


tibble::glimpse(col_curso_censo_final)

col_cat <- cursos_psico_unq %>% dplyr::select(co_curso, cat_adm, UF, )




na <- col_curso_censo2 %>% dplyr::filter(is.na(in_integral))

base::paste(col_na, collapse = ",")

for (i in seq_along(col_na)) {
  cat(names(col_na)[i], '"', col_na[i], '",')
}


colSums(is.na(col_curso_censo))
#separar dataframe
df_acumulado_formados <- mock_censup_rais %>%
  dplyr::group_by(tp_categoria_administrativa_fct, co_uf_curso) %>% #agrupar
  dplyr::summarise(num_formados = n(),.groups = 'drop') %>%
  dplyr::filter(co_uf == 0) %>% tidyr::drop_na()



cad_curso_final %>% dplyr::count(nu_ano_censo)



col_na <- na %>% dplyr::select(co_curso)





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












