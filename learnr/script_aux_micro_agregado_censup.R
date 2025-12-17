

##===============script_aux_micro_agregado_censup==============================


##===============figura tipo financiamento global==============================
setwd("/cloud/project/learnr")

censup_micro_agregado_consol <- readRDS(file = "data/raw/censup_micro_consol.rds") 
tibble::glimpse(censup_micro_agregado_consol)
censup_micro_agregado_consol %>% dplyr::count(tp_categoria_administrativa_fct)


#tipo de financiamento estudantil 
df_tp_finan <- censup_micro_agregado_consol %>%
  dplyr::filter(tp_categoria_administrativa_fct %in% c("Públicas(outras)",
                                                       "Privada com fins lucrativos",
                                                       "Privada sem fins lucrativos")) %>%
  dplyr::group_by(nu_ano_censo, tp_categoria_administrativa_fct) %>% 
  dplyr::summarise(num_formados = sum(qt_conc),
                   num_formados_finan = sum(qt_conc_financ),
                   num_formados_finam_reemb = sum(qt_conc_financ_reemb),
                   num_formados_finam_nreemb = sum(qt_conc_financ_nreemb),
                   pct_finan = num_formados_finan / num_formados,
                   .groups = 'drop') %>%
  tidyr::pivot_longer(cols = c(pct_finan),
                      names_to = "tipo_final",
                      values_to = "percentual") %>%
  dplyr::mutate(tipo_apoio = recode(apoio,      
                                    "perc_com_apoio" = "Com apoio social",
                                    "perc_sem_apoio" = "Sem apoio social"))

rm(df_tp_finan)

df_tp_finan <- censup_micro_agregado_consol %>%
  dplyr::filter(tp_categoria_administrativa_fct %in% c("Públicas(outras)",
                                                       "Privada com fins lucrativos",
                                                       "Privada sem fins lucrativos")) %>%
  dplyr::group_by(nu_ano_censo) %>% 
  dplyr::summarise(num_formados  = sum(qt_conc, na.rm = TRUE),
    num_formados_finan = sum(qt_conc_financ, na.rm = TRUE),
    .groups = "drop") %>%
  dplyr::mutate(
    # quem formou sem financiamento (garante que não fique negativo)
    num_formados_sem_finan = pmax(num_formados - num_formados_finan, 0),
    # percentuais
    perc_com_apoio = dplyr::if_else(num_formados > 0,
                                    num_formados_finan / num_formados,
                                    NA_real_),
    perc_sem_apoio = dplyr::if_else(num_formados > 0,
                                    num_formados_sem_finan / num_formados,
                                    NA_real_)) %>%
  tidyr::pivot_longer(cols = c(perc_com_apoio, perc_sem_apoio),
    names_to  = "apoio",
    values_to = "percentual") %>%
  dplyr::mutate(tipo_apoio = 
                  dplyr::recode(apoio,
                                "perc_com_apoio" = "Com financiamento estudantil",
                                "perc_sem_apoio" = "Sem financiamento estudantil"))

saveRDS(df_tp_finan, file = "data/raw/df_tp_finan.rds")

# Gráfico
df_tp_finan %>%
  ggplot2::ggplot(aes(y = percentual, x = tipo_apoio, fill = tipo_apoio)) +
  ggplot2::geom_col(show.legend = TRUE, width = 0.8) +
  ggplot2::facet_wrap( ~ nu_ano_censo, ncol = 3) +
  coord_flip(clip = "off") +
  ggplot2::geom_text(data = df_tp_finan %>%
                       mutate(lbl = sprintf("%s  %s | %s",
                                            percent(percentual, accuracy = 0.1),
                                            comma(num_formados_finan, big.mark = ".", decimal.mark = ","),
                                            comma(num_formados, big.mark = ".", decimal.mark = ","))),
                     aes(x = tipo_apoio, y = percentual, label = lbl, group = tipo_apoio),  # 1.02 joga um pouquinho pra fora
                     inherit.aes = FALSE,
                     hjust = -0.3,
                     size = 3) +
  ggplot2::scale_y_continuous(labels = scales::label_percent(accuracy = 1, decimal.mark = ","),
                              limits = c(0, 1),# opcional, fixa 0–100%
                              breaks = seq(0, 1, by = 0.15))+ # 0%, 15%, 30%, ...
                             
  ggplot2::labs(title = "Proporção de formados com financiamento estudantil por categoria administrativa da IES (exceto federais)",
                subtitle = "Período de referência: 2013-2023 | nas colunas: percentual e n relativo (% e total de formados por categoria administrativa da IES (exceto federais)",
                x = NULL,
                y = NULL,
                fill = "Status",
                caption = "Fonte: microdados do Censo da Educação Superior | Elaboração: Evakub") +
  tema_padrao +
  ggplot2::theme(legend.position = "bottom",
                 legend.justification = "center",
                 axis.text.x = element_text(size = 10, face = "bold"),
                 axis.text.y = element_text(size = 10, face = "bold"),
                 panel.spacing = grid::unit(1, "lines"),
                 panel.widths = grid::unit(16, "in"),#ajustes gerais para melhorar representação facetada
                 panel.heights = grid::unit(7, "in"),#ajustes gerais para melhorar representação facetada
                 panel.spacing.y = grid::unit(0.5, "in"),
                 panel.spacing.x = grid::unit(0.5, "in"),
                 plot.margin = margin(t = 0.5, b = 0.5, r = 1.5, l = 1.5, unit = "in"))



##===============figura tipo financiamento espec==============================
df_finan_tipos <- censup_micro_agregado_consol %>%
  dplyr::filter(tp_categoria_administrativa_fct %in% c("Públicas(outras)",
                                                       "Privada com fins lucrativos",
                                                       "Privada sem fins lucrativos")) %>%
  dplyr::group_by(nu_ano_censo) %>%
  dplyr::summarise(num_formados = sum(qt_conc, na.rm = TRUE),
    num_finan_reemb = sum(qt_conc_financ_reemb, na.rm = TRUE),
    num_finan_nreemb = sum(qt_conc_financ_nreemb, na.rm = TRUE),.groups = "drop") %>%
  # passa para formato long só para os tipos de financiamento
  tidyr::pivot_longer(cols = c(num_finan_reemb, num_finan_nreemb),
    names_to  = "tipo_financiamento_raw",
    values_to = "num_formados_financ") %>%
  dplyr::mutate(
    # rótulos bonitos para o gráfico
    tipo_financiamento = dplyr::recode(tipo_financiamento_raw,
                                       "num_finan_reemb"  = "Financiamento reembolsável",
                                       "num_finan_nreemb" = "Financiamento não reembolsável"),
    # percentual desse tipo de financiamento sobre o total de formados
    percentual = dplyr::if_else(num_formados > 0, num_formados_financ / num_formados,NA_real_))


saveRDS(df_finan_tipos, file = "data/raw/df_finan_tipos.rds")

# Gráfico
df_finan_tipos %>%
  ggplot2::ggplot(aes(y = percentual, x = tipo_financiamento, fill = tipo_financiamento)) +
  ggplot2::geom_col(show.legend = TRUE, width = 0.8) +
  ggplot2::facet_wrap( ~ nu_ano_censo, ncol = 3) +
  coord_flip(clip = "off") +
  ggplot2::geom_text(data = df_finan_tipos %>%
                       mutate(lbl = sprintf("[%s | %s] <- %s",
                                            percent(percentual, accuracy = 0.1),
                                            comma(num_formados_financ, big.mark = ".", decimal.mark = ","),
                                            comma(num_formados, big.mark = ".", decimal.mark = ","))),
                     aes(x = tipo_financiamento, y = percentual, label = lbl, group = tipo_financiamento),  # 1.02 joga um pouquinho pra fora
                     inherit.aes = FALSE,
                     hjust = -0.3,
                     size = 3) +
  ggplot2::scale_y_continuous(labels = scales::label_percent(accuracy = 1, decimal.mark = ","),
                              limits = c(0, 1),# opcional, fixa 0–100%
                              breaks = seq(0, 1, by = 0.15))+ # 0%, 15%, 30%, ...
  
  ggplot2::labs(title = "Proporção de formados por tipo de financiamento estudantil e por tipo de financiamento (exceto federais)",
                subtitle = "Período de referência: 2013-2023 | nas colunas: [% | n relativo de formados por tipo de financiamento] <- total de formados no ano (exceto federais)",
                x = NULL,
                y = NULL,
                fill = "Status",
                caption = "Fonte: microdados do Censo da Educação Superior | Elaboração: Evakub") +
  tema_padrao +
  ggplot2::theme(legend.position = "bottom",
                 legend.justification = "center",
                 axis.text.x = element_text(size = 10, face = "bold"),
                 axis.text.y = element_text(size = 10, face = "bold"),
                 panel.spacing = grid::unit(1, "lines"),
                 panel.widths = grid::unit(16, "in"),#ajustes gerais para melhorar representação facetada
                 panel.heights = grid::unit(7, "in"),#ajustes gerais para melhorar representação facetada
                 panel.spacing.y = grid::unit(0.5, "in"),
                 panel.spacing.x = grid::unit(0.5, "in"),
                 plot.margin = margin(t = 0.5, b = 0.5, r = 1.5, l = 1.5, unit = "in"))


