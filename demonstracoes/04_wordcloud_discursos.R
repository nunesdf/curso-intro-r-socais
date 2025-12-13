# =============================================================================
# 04_WORDCLOUD_DISCURSOS.R
# Word Cloud Animada de Discursos Políticos
# =============================================================================
# Este script analisa discursos políticos ao longo do tempo e cria
# visualizações de nuvens de palavras mostrando como os temas dominantes
# mudaram ao longo dos anos.
#
# BIBLIOTECAS NECESSÁRIAS:
# install.packages(c("tidytext", "dplyr", "ggplot2", "ggwordcloud",
#                    "gganimate", "tidyr", "stringr"))
# =============================================================================

library(tidytext)
library(dplyr)
library(ggplot2)
library(ggwordcloud)
library(gganimate)
library(tidyr)
library(stringr)

# =============================================================================
# 1. CRIAR CORPUS DE DISCURSOS SIMULADOS
# =============================================================================

cat("📝 Gerando corpus de discursos políticos simulados...\n")

set.seed(42)

# Temas por período
temas_por_periodo <- list(
    "2015" = c(
        "ajuste", "fiscal", "economia", "crise", "inflação", "desemprego",
        "corrupção", "petrobras", "lava-jato", "impeachment"
    ),
    "2016" = c(
        "impeachment", "golpe", "democracia", "constituição", "política",
        "crise", "governo", "presidente", "congresso", "reforma"
    ),
    "2017" = c(
        "reforma", "trabalhista", "previdência", "emprego", "mercado",
        "crescimento", "investimento", "privatização", "estado", "cortes"
    ),
    "2018" = c(
        "eleições", "candidato", "voto", "campanha", "polarização",
        "segurança", "violência", "armas", "corrupção", "mudança"
    ),
    "2019" = c(
        "ministério", "governo", "economia", "reforma", "previdência",
        "privatização", "ambiente", "desmatamento", "educação", "saúde"
    ),
    "2020" = c(
        "pandemia", "covid", "vacina", "saúde", "auxílio", "emergencial",
        "isolamento", "lockdown", "morte", "hospital"
    ),
    "2021" = c(
        "vacina", "vacinação", "covid", "cpi", "corrupção", "economia",
        "inflação", "combustível", "fome", "pobreza"
    ),
    "2022" = c(
        "eleições", "democracia", "urnas", "voto", "campanha",
        "debate", "polarização", "fake-news", "economia", "emprego"
    ),
    "2023" = c(
        "governo", "ministério", "economia", "salário", "programa",
        "social", "arcabouço", "fiscal", "reforma", "tributária"
    )
)

# Palavras neutras comuns (para dar realismo)
palavras_neutras <- c(
    "brasil", "país", "povo", "nação", "cidadão",
    "governo", "estado", "sociedade", "população", "trabalho",
    "direito", "lei", "política", "público", "nacional"
)

# Gerar discursos
gerar_discurso <- function(ano, n_palavras = 100) {
    temas <- temas_por_periodo[[as.character(ano)]]

    # Misturar temas do ano + palavras neutras
    palavras <- c(
        sample(temas, n_palavras * 0.6, replace = TRUE),
        sample(palavras_neutras, n_palavras * 0.4, replace = TRUE)
    )

    paste(sample(palavras), collapse = " ")
}

# Criar dataframe de discursos
discursos <- tibble(
    ano = rep(2015:2023, each = 20), # 20 discursos por ano
    id_discurso = 1:180
) %>%
    rowwise() %>%
    mutate(texto = gerar_discurso(ano)) %>%
    ungroup()

cat("✅ Corpus criado:", nrow(discursos), "discursos\n")

# =============================================================================
# 2. ANÁLISE DE TEXT MINING
# =============================================================================

cat("🔍 Processando texto...\n")

# Tokenização
palavras <- discursos %>%
    unnest_tokens(palavra, texto) %>%
    # Remover stopwords em português
    filter(!palavra %in% c(
        "de", "a", "o", "que", "e", "do", "da", "em", "um",
        "para", "com", "não", "uma", "os", "as", "dos", "das",
        "por", "se", "na", "são", "ao", "mais", "foi", "tem",
        "seu", "sua", "ou", "ser", "quando", "muito", "nos",
        "já", "também", "só", "pelo", "pela", "até", "isso",
        "ela", "entre", "depois", "sem", "mesmo", "aos", "seus"
    ))

# Contagem por ano
contagem_ano <- palavras %>%
    count(ano, palavra) %>%
    group_by(ano) %>%
    mutate(
        total = sum(n),
        freq = n / total
    ) %>%
    slice_max(n, n = 25) %>%
    ungroup()

# =============================================================================
# 3. VISUALIZAÇÕES ESTÁTICAS
# =============================================================================

cat("🎨 Criando visualizações...\n")

# Word Cloud para um ano específico
p_2020 <- contagem_ano %>%
    filter(ano == 2020) %>%
    ggplot(aes(label = palavra, size = n, color = freq)) +
    geom_text_wordcloud_area(
        area_corr_power = 1,
        rm_outside = TRUE
    ) +
    scale_size_area(max_size = 20) +
    scale_color_gradient(low = "#3498DB", high = "#E74C3C") +
    labs(
        title = "Palavras mais frequentes em 2020",
        subtitle = "O ano da pandemia dominou os discursos políticos",
        caption = "Dados simulados | @CursoR_Sociologia"
    ) +
    theme_minimal() +
    theme(
        plot.title = element_text(size = 18, face = "bold", hjust = 0.5),
        plot.subtitle = element_text(size = 12, hjust = 0.5, color = "gray40"),
        plot.background = element_rect(fill = "white", color = NA)
    )

ggsave("wordcloud_2020.png", p_2020, width = 10, height = 8, dpi = 150)
cat("✅ Word cloud 2020 salva: wordcloud_2020.png\n")

# =============================================================================
# 4. EVOLUÇÃO TEMPORAL DE TEMAS
# =============================================================================

# Selecionar palavras-chave para acompanhar
palavras_chave <- c(
    "covid", "pandemia", "corrupção", "economia",
    "reforma", "eleições", "democracia"
)

evolucao <- palavras %>%
    filter(palavra %in% palavras_chave) %>%
    count(ano, palavra) %>%
    complete(ano, palavra, fill = list(n = 0)) %>%
    group_by(ano) %>%
    mutate(freq = n / sum(n)) %>%
    ungroup()

p_evolucao <- evolucao %>%
    ggplot(aes(x = ano, y = freq, color = palavra, group = palavra)) +
    geom_line(linewidth = 1.5) +
    geom_point(size = 3) +
    scale_color_brewer(palette = "Set1") +
    scale_x_continuous(breaks = 2015:2023) +
    labs(
        title = "Evolução dos Temas nos Discursos Políticos",
        subtitle = "Frequência relativa de palavras-chave (2015-2023)",
        x = "Ano",
        y = "Frequência Relativa",
        color = "Tema",
        caption = "Observe o pico de 'covid/pandemia' em 2020-2021"
    ) +
    theme_minimal() +
    theme(
        plot.title = element_text(size = 16, face = "bold"),
        plot.subtitle = element_text(size = 11, color = "gray40"),
        legend.position = "right",
        plot.background = element_rect(fill = "white", color = NA)
    )

ggsave("evolucao_temas.png", p_evolucao, width = 12, height = 6, dpi = 150)
cat("✅ Evolução de temas salva: evolucao_temas.png\n")

# =============================================================================
# 5. ANIMAÇÃO DE WORD CLOUDS
# =============================================================================

cat("🎬 Criando animação de word clouds...\n")

# Preparar dados para animação
dados_animacao <- contagem_ano %>%
    group_by(ano) %>%
    mutate(
        # Posições aleatórias determinísticas para cada palavra
        x = runif(n(), -1, 1),
        y = runif(n(), -1, 1)
    ) %>%
    ungroup()

p_animado <- dados_animacao %>%
    ggplot(aes(x = x, y = y, label = palavra, size = n, color = freq)) +
    geom_text(fontface = "bold", alpha = 0.8) +
    scale_size_continuous(range = c(3, 15)) +
    scale_color_gradient(low = "#2980B9", high = "#C0392B") +
    xlim(-1.5, 1.5) +
    ylim(-1.5, 1.5) +
    labs(
        title = "Evolução dos Temas Políticos",
        subtitle = "Ano: {floor(frame_time)}",
        caption = "Tamanho = frequência da palavra"
    ) +
    theme_void() +
    theme(
        plot.title = element_text(size = 20, face = "bold", hjust = 0.5),
        plot.subtitle = element_text(size = 16, hjust = 0.5, color = "#E74C3C"),
        plot.caption = element_text(size = 10, color = "gray50"),
        plot.background = element_rect(fill = "white", color = NA),
        legend.position = "none"
    ) +
    transition_time(ano) +
    ease_aes("cubic-in-out")

anim <- animate(
    p_animado,
    nframes = 90,
    fps = 10,
    width = 600,
    height = 600,
    renderer = gifski_renderer()
)

anim_save("wordcloud_animada.gif", animation = anim)
cat("✅ Animação salva: wordcloud_animada.gif\n")

# =============================================================================
# 6. HEATMAP DE TEMAS POR ANO
# =============================================================================

# Top 8 palavras por ano
top_palavras <- contagem_ano %>%
    group_by(ano) %>%
    slice_max(n, n = 8) %>%
    ungroup()

# Criar matriz de frequência
matriz_freq <- top_palavras %>%
    select(ano, palavra, freq) %>%
    pivot_wider(names_from = ano, values_from = freq, values_fill = 0) %>%
    column_to_rownames("palavra") %>%
    as.matrix()

# Versão ggplot do heatmap
p_heatmap <- top_palavras %>%
    mutate(palavra = factor(palavra)) %>%
    ggplot(aes(x = factor(ano), y = reorder(palavra, n), fill = freq)) +
    geom_tile(color = "white", size = 0.5) +
    geom_text(aes(label = scales::percent(freq, accuracy = 0.1)),
        color = "white", size = 3
    ) +
    scale_fill_gradient(
        low = "#3498DB", high = "#E74C3C",
        name = "Frequência"
    ) +
    labs(
        title = "Principais Temas por Ano",
        subtitle = "Heatmap de frequência de palavras nos discursos políticos",
        x = "Ano",
        y = "Palavra"
    ) +
    theme_minimal() +
    theme(
        plot.title = element_text(size = 16, face = "bold"),
        axis.text.x = element_text(angle = 45, hjust = 1),
        legend.position = "right",
        plot.background = element_rect(fill = "white", color = NA)
    )

ggsave("heatmap_temas.png", p_heatmap, width = 14, height = 10, dpi = 150)
cat("✅ Heatmap salvo: heatmap_temas.png\n")

# =============================================================================
# MENSAGEM FINAL
# =============================================================================

cat("\n")
cat("═══════════════════════════════════════════════════════════════════\n")
cat("🎉 DEMONSTRAÇÃO CONCLUÍDA!\n")
cat("═══════════════════════════════════════════════════════════════════\n")
cat("\n")
cat("📊 Arquivos gerados:\n")
cat("   • wordcloud_2020.png (nuvem estática)\n")
cat("   • wordcloud_animada.gif (animação temporal)\n")
cat("   • evolucao_temas.png (gráfico de linhas)\n")
cat("   • heatmap_temas.png (heatmap de frequências)\n")
cat("\n")
cat("💡 O que você aprendeu:\n")
cat("   • Tokenização com {tidytext}\n")
cat("   • Remoção de stopwords\n")
cat("   • Criação de word clouds com {ggwordcloud}\n")
cat("   • Análise de frequência de termos\n")
cat("   • Animação de text mining com {gganimate}\n")
cat("\n")
cat("═══════════════════════════════════════════════════════════════════\n")
