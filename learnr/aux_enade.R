
enade_uf_df_consolidado <- readr::read_csv("data_demo/enade_uf_df_consolidado.csv")
tibble::glimpse(enade_uf_df_consolidado)

enade_uf_df_rdz <- enade_uf_df_consolidado %>% 
  dplyr::select(nu_ano, co_curso, co_grupo, co_grupo, nu_idade,   tp_sexo, tp_pres, tp_pr_ger,
                tp_pr_ob_fg, tp_pr_ob_ce, escore_geral_norm, escore_fg_norm, escore_ce_norm,
                tp_cor_raca,
                cat_esc_pai, cat_esc_mae,  cat_renda,cat_escola_em) %>%
  dplyr::rename(qe_i02 = tp_cor_raca, 
                qe_i04 = cat_esc_pai, 
                qe_i05 = cat_esc_mae,
                qe_i08 = cat_renda,
                qe_i17 = cat_escola_em,
                nt_fg = escore_fg_norm, 
                nt_ger = escore_geral_norm,
                nt_ce = escore_ce_norm)

tibble::glimpse(enade_uf_df_rdz)
write_csv2(enade_uf_df_rdz, file = "data_demo/enade_uf_df_demo.csv") 
enade_uf_df_demo <- readr::read_csv2("data_demo/enade_uf_df_demo.csv")
tibble::glimpse(enade_uf_df_demo)
#enade_uf_df_rdz <- enade_uf_df_rdz %>%
#  dpl

#trazer CBO
cbo_2022 <- read.table("data_demo/cbo_2002.txt",
                       header = TRUE, sep = ";", numerals = c("warn.loss"))

col_lbl_nome_curso <- col_lbl_nome_curso %>%
  dplyr::distinct(co_curso, .keep_all = TRUE)

write_csv2(col_lbl_nome_curso, file = "data_demo/lbl_nome_curso_df.csv") 
tibble::glimpse(cbo_2022)
#write.csv(enade_uf_df_consolidado, file = "data_demo/enade_uf_df_consolidado.csv", row.names = FALSE)

#colunas_ies_curso <- readRDS("data/censup_curso_13_23_consolidado.rds")
#tibble::glimpse(colunas_ies_curso)
#========================proc_enade enem=========================================
#função auxiliar para estabelecer escolaridade dos pais

#1.padronizar caracteres: estabelecer parâmetros para evitar erros comuns nesse tipo de tratamento
tem_superior <- function(x) { # coluna ou vetor a ser apontado para a função
  x <- base::tolower(trimws(as.character(x))) #parâmentro para padronizar string e remover eventuais espaços em branco
  out <- base::ifelse(x %in% c("e","f","g"), 1L, #categorias de interesse: superior e pós-graduação = tem superior
                      base::ifelse(x %in% c("a","b","c","d"), 0L, NA_integer_)) #categorias tratadas como uma só = sem superior
  return(out)
}

#função principal para consolidar escolaridade dos pais (3 grupos): Nenhum | Um | Ambos 
fun_esc_pais <- function(col_esc_pai, col_esc_mae) {
  escol_pai <- tem_superior(col_esc_pai) #roda a função auxiliar na coluna apontada para escolaridade do pai
  escol_mae <- tem_superior(col_esc_mae) #roda a função auxiliar na coluna apontada para escolaridade do mãe
  escol_combinada  <- escol_pai + escol_mae #soma das duas colunas 0+1 = 1 com superior | 1+0 = 1 com superior | 1+1 = dois com superior 
  saida <- dplyr::case_when(escol_combinada == 0L ~ "Nenhum", #saída consolidade em uma nova coluna 
                            escol_combinada == 1L ~ "Um",
                            escol_combinada >= 2L ~ "Ambos")
  base::factor(saida, levels = c("Nenhum","Um","Ambos")) #já converte em fator
}

#exemplo de uso
tibble::glimpse(enade_uf_df_consolidado)

#mesma lógica se aplica a coluna escolaridade dos pais no ENEM
enade_uf_df_consolidado <- enade_uf_df_consolidado %>%
  dplyr::mutate(esc_pais = fun_esc_pais(col_esc_pai = cat_esc_pai,  #apontamento da primeira coluna a ser tratada
                                        col_esc_mae = cat_esc_mae)) #apontamento da segunda coluna a ser tratada

#função para mapear renda familiar
#Combinando as categorias de renda de 2011 para deixar tudo igual 
enade_uf_df_consolidado <- enade_uf_df_consolidado %>%
  dplyr::mutate(cat_renda = case_when(nu_ano == "2011" & cat_renda %in% c("a", "b") ~ "a",#Up to three minimum 
                                      nu_ano == "2011" & cat_renda %in% c("c") ~ "b",#Three to six minimum wages
                                      nu_ano == "2011" & cat_renda == "d" ~ "c",#Six to ten minimum wages
                                      nu_ano == "2011" & cat_renda == "e" ~ "d",#Ten to thirty minimum wages
                                      nu_ano == "2011" & cat_renda == "f" ~ "e",#Thirty plus minimum wages  
                                      nu_ano == "2011" & cat_renda == "g" ~ "f",#Thirty plus minimum wages
                                      nu_ano == "2011" & cat_renda == "h" ~ "g",#Thirty plus minimum wages
                                      TRUE ~ NA_character_))

#enade_uf_df_consolidado %>%
#  dplyr::filter(nu_ano == "2011") %>% count(cat_renda)

#criar vetores para MW
letras <- letters[1:7]
letras
valores <- seq(1405, by = 937*1.501, length.out = length(letras)) #mudar sequencias de acordo com gradação
#criar vetor
vetor_letras <- setNames(valores, letras)
vetor_letras
#printar
for (i in seq_along(vetor_letras)) {
  cat(names(vetor_letras)[i], "=", vetor_letras[i], ",")
}

#usar valor superior them dividir por mw
fun_renda_mw <- function(col_renda, mw) { #parametros = coluna renda, valor do salário minimo
  lower <- c(a = 1405 ,b = 2811.5 ,c = 4217.5 ,d = 5622 ,E = 9370 ,F =  28110 ,G = Inf) #colar vetor númerico com base nas categorias de renda
  
  x <- tolower(trimws(as.character(col_renda))) #parâmentro para padronizar string e remover eventuais espaços em branco
  renda_lower <- lower[x] #parâmentro para padronizar string lower_case
  renda_mw <- renda_lower / mw #divide o valor de cada categoria pelo valor do MW imputado
  saida <- dplyr::case_when(renda_mw <= 3 ~ "≤3 SM",
                            renda_mw >= 3 & renda_mw <= 6 ~ "3–6 SM",
                            renda_mw >= 6 & renda_mw <= 10 ~ "6–10 SM",
                            renda_mw >= 10 & renda_mw <= 30 ~"10≤30 SM",
                            TRUE ~ "30+ SM") 
  base::factor(saida, levels = c("≤3 SM","3–6 SM","6–10 SM", "10≤30 SM", "30+ SM")) #já converte em fator
  
  return(saida)
}

#exemplo de uso
tibble::glimpse(enade_uf_df_consolidado)

enade_uf_df_consolidado <- enade_uf_df_consolidado %>%
  dplyr::filter(!is.na(cat_renda)) %>% #filtrar valores NA por conta de G ~ Inf
  dplyr::mutate(renda_familiar = fun_renda_mw(col_renda = cat_renda, mw = 937))



#verificar
enade_uf_df_consolidado %>% dplyr::count(esc_pais, sort=TRUE) %>%
  dplyr::mutate(percentual = n / sum(n) * 100,
                n_acumulado = cumsum(n),
                pct_acumulado = cumsum(percentual))


#função para passar escore com "." como marcador decimal 
parse_escore <- function(col_escore) {
  if (base::is.numeric(col_escore)) return(col_escore) #verificar se a coluna é numérica
  escore_chr <- base::as.character(col_escore) #converte em character para varrer todos os valores possíveis
  escore_chr[escore_chr %in% c("", " ", "-", "NA", "N/A")] <- NA #aponta valores a ser desconsiderados 
  # parseia números com vírgula decimal e ponto de milhar
  readr::parse_number(escore_chr, locale = readr::locale(decimal_mark = "."))
}

#exemplo de uso -> verifique colunas 
tibble::glimpse(enade_uf_df_consolidado)

#roda em complemento à uma função nativa do dplyr
enade_uf_df_consolidado <- enade_uf_df_consolidado %>% 
  dplyr::mutate(escore_geral_norm = parse_escore(nt_ger),#coluna 1 - escore geral 
                escore_fg_norm = parse_escore(nt_fg),#coluna 2 - escore de formação geral 
                escore_ce_norm = parse_escore(nt_ce))#coluna 3 - escore do componente específico


df_dispersao <- enade_uf_df_consolidado %>%
  dplyr::filter(tp_pres == "555" & escore_fg_norm > 0 & escore_ce_norm > 0) %>%
  dplyr::group_by(co_ies) %>%
  tidyr::drop_na(escore_fg_norm, escore_ce_norm) %>%
  dplyr::summarise(mediana_ce = median(escore_ce_norm),
                   mediana_fg = median(escore_fg_norm)) #%>%

tibble::glimpse(df_dispersao)
class(df_dispersao)

df_dispersao %>% 
  ggplot(aes(x = mediana_ce,
             y = mediana_fg)) +
  geom_point(size = 3) +
  labs(x = "Mediana CE",
       y = "Mediana FG") +
  theme_minimal()

# tidyr::pivot_longer(cols = c(taxa_presenca, taxa_ausencia),
#                     names_to = "status",
#                     values_to = "percentual") %>%
# dplyr::mutate(status = recode(status,
#                                "taxa_presenca" = "Presente (prova válida)",
#                                "taxa_ausencia" = "Ausente ou inválida"))

enade_uf_df_consolidado <- enade_uf_df_consolidado %>%
  dplyr::rename(cat_esc_pais = esc_pais, 
                cat_renda_familiar_fct = renda_familiar, 
                cat_tp_cor_raca = tp_cor_raca, 
                cat_sexo = tp_sexo)

tibble::glimpse(enade_uf_df_consolidado)
library(readr)
write_csv2(enade_uf_df_consolidado, file = "data_demo/demo_enade_uf_df.csv") 
enade_uf_df_consolidado <- readr::read_csv2("data_demo/demo_enade_uf_df.csv")