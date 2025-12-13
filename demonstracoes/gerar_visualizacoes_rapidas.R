# =============================================================================
# GERAR VISUALIZAÇÕES ESTÁTICAS RÁPIDAS
# =============================================================================
# Script otimizado que gera apenas visualizações estáticas (sem animações)
# para integração rápida nos slides.
# =============================================================================

library(ggplot2)
library(dplyr)

# Diretório de trabalho
setwd("/Users/leomartinsjf/Downloads/Intro_R_Slides-master/demonstracoes")

cat("═══════════════════════════════════════════════════════════════════\n")
cat("🚀 GERANDO VISUALIZAÇÕES ESTÁTICAS RÁPIDAS\n")
cat("═══════════════════════════════════════════════════════════════════\n\n")

# =============================================================================
# 1. MAPA DA VIOLÊNCIA (ESTÁTICO)
# =============================================================================
cat("1️⃣ Mapa da Violência...\n")

if (!file.exists("mapa_violencia_2022.png")) {
    library(sf)
    library(geobr)
    library(viridis)

    estados <- read_state(year = 2020, showProgress = FALSE)

    set.seed(42)
    siglas <- estados$abbrev_state

    taxas <- c(
        AC = 22, AL = 55, AP = 38, AM = 28, BA = 42, CE = 50, DF = 20, ES = 35,
        GO = 38, MA = 30, MT = 32, MS = 22, MG = 18, PA = 42, PB = 35, PR = 25,
        PE = 45, PI = 20, RJ = 40, RN = 45, RS = 25, RO = 32, RR = 28, SC = 12,
        SP = 10, SE = 45, TO = 25
    )

    estados$taxa <- taxas[estados$abbrev_state]

    p <- ggplot(estados) +
        geom_sf(aes(fill = taxa), color = "white", size = 0.3) +
        scale_fill_viridis(option = "inferno", name = "Taxa\n(por 100 mil)") +
        labs(
            title = "Taxa de Homicídios por Estado - Brasil 2022",
            subtitle = "Dados simulados baseados no Atlas da Violência",
            caption = "@CursoR_Sociologia"
        ) +
        theme_void() +
        theme(
            plot.title = element_text(size = 16, face = "bold", hjust = 0.5),
            plot.subtitle = element_text(size = 11, hjust = 0.5, color = "gray40"),
            plot.background = element_rect(fill = "white", color = NA)
        )

    ggsave("mapa_violencia_2022.png", p, width = 10, height = 8, dpi = 150)
}
cat("   ✅ mapa_violencia_2022.png\n\n")

# =============================================================================
# 2. REDE DE DEPUTADOS
# =============================================================================
cat("2️⃣ Rede de Deputados...\n")

library(igraph)
library(ggraph)
library(tidygraph)

set.seed(42)

partidos <- tibble(
    partido = c(
        "PT", "PSOL", "PDT", "PL", "PP", "REPUBLICANOS",
        "MDB", "PSDB", "UNIÃO", "PSD"
    ),
    cor = c(
        "#E31C23", "#FFED00", "#ED1C24", "#1E3A8A", "#003366", "#00923F",
        "#009FE3", "#0047AB", "#1E40AF", "#00529B"
    ),
    espectro = c(
        "esquerda", "esquerda", "esquerda", "direita", "direita",
        "direita", "centro", "centro", "direita", "centro"
    )
)

n_deputados <- 40
deputados <- tibble(
    id = 1:n_deputados,
    nome = paste0("Dep.", sprintf("%02d", 1:n_deputados)),
    partido = sample(partidos$partido, n_deputados, replace = TRUE)
) %>%
    left_join(partidos, by = "partido")

# Criar conexões
n_votacoes <- 30
votos <- matrix(0, nrow = n_deputados, ncol = n_votacoes)
for (i in 1:n_deputados) {
    espectro_dep <- deputados$espectro[i]
    for (j in 1:n_votacoes) {
        prob_sim <- ifelse(espectro_dep == "esquerda",
            ifelse(j %% 3 == 0, 0.8, 0.2),
            ifelse(espectro_dep == "direita",
                ifelse(j %% 3 == 0, 0.2, 0.8), 0.5
            )
        )
        votos[i, j] <- rbinom(1, 1, prob_sim)
    }
}

adj_matrix <- matrix(0, nrow = n_deputados, ncol = n_deputados)
for (i in 1:(n_deputados - 1)) {
    for (j in (i + 1):n_deputados) {
        sim <- sum(votos[i, ] == votos[j, ]) / n_votacoes
        if (sim > 0.70) {
            adj_matrix[i, j] <- sim
            adj_matrix[j, i] <- sim
        }
    }
}

g <- graph_from_adjacency_matrix(adj_matrix, mode = "undirected", weighted = TRUE, diag = FALSE)
V(g)$partido <- deputados$partido
V(g)$espectro <- deputados$espectro

tg <- as_tbl_graph(g) %>%
    activate(nodes) %>%
    mutate(partido = deputados$partido, espectro = deputados$espectro, grau = centrality_degree())

cores_partidos <- setNames(partidos$cor, partidos$partido)

p_rede <- tg %>%
    ggraph(layout = "fr") +
    geom_edge_link(aes(alpha = weight), color = "gray70", width = 0.3) +
    geom_node_point(aes(color = partido, size = grau), alpha = 0.85) +
    scale_color_manual(values = cores_partidos, name = "Partido") +
    scale_size_continuous(range = c(3, 10), name = "Conexões") +
    labs(
        title = "Rede de Votação de Deputados",
        subtitle = "Conexões por similaridade de votos (>70%)",
        caption = "@CursoR_Sociologia"
    ) +
    theme_graph() +
    theme(
        plot.title = element_text(size = 14, face = "bold", hjust = 0.5),
        plot.background = element_rect(fill = "white", color = NA)
    ) +
    guides(edge_alpha = "none")

ggsave("rede_deputados.png", p_rede, width = 12, height = 9, dpi = 150)
cat("   ✅ rede_deputados.png\n\n")

# =============================================================================
# 3. WORD CLOUD
# =============================================================================
cat("3️⃣ Word Cloud...\n")

library(ggwordcloud)

palavras_2020 <- tibble(
    palavra = c(
        "pandemia", "covid", "vacina", "saúde", "auxílio", "emergencial",
        "isolamento", "hospital", "morte", "lockdown", "economia",
        "crise", "governo", "brasil", "população"
    ),
    n = c(150, 140, 100, 90, 85, 80, 70, 65, 60, 55, 50, 45, 40, 35, 30)
)

p_cloud <- ggplot(palavras_2020, aes(label = palavra, size = n, color = n)) +
    geom_text_wordcloud_area(rm_outside = TRUE) +
    scale_size_area(max_size = 18) +
    scale_color_gradient(low = "#3498DB", high = "#E74C3C") +
    labs(
        title = "Palavras mais frequentes - 2020",
        subtitle = "O ano da pandemia dominou os discursos",
        caption = "@CursoR_Sociologia"
    ) +
    theme_minimal() +
    theme(
        plot.title = element_text(size = 16, face = "bold", hjust = 0.5),
        plot.subtitle = element_text(size = 11, hjust = 0.5, color = "gray40"),
        plot.background = element_rect(fill = "white", color = NA)
    )

ggsave("wordcloud_2020.png", p_cloud, width = 10, height = 8, dpi = 150)
cat("   ✅ wordcloud_2020.png\n\n")

# =============================================================================
# 4. SIMULAÇÃO DE DESIGUALDADE
# =============================================================================
cat("4️⃣ Simulação de Desigualdade...\n")

library(tidyr)

set.seed(42)
n_ind <- 50
n_rod <- 30
ri <- 100

riqueza <- matrix(ri, nrow = n_rod + 1, ncol = n_ind)

calcular_gini <- function(x) {
    x <- sort(x)
    n <- length(x)
    g <- (2 * sum((1:n) * x) - (n + 1) * sum(x)) / (n * sum(x))
    return(g)
}

gini <- numeric(n_rod + 1)
gini[1] <- 0

for (t in 2:(n_rod + 1)) {
    for (i in 1:n_ind) {
        retorno <- riqueza[t - 1, i] * 0.05
        choque <- rnorm(1, 0, riqueza[t - 1, i] * 0.10)
        riqueza[t, i] <- max(1, riqueza[t - 1, i] + retorno + choque)
    }
    gini[t] <- calcular_gini(riqueza[t, ])
}

df_gini <- tibble(rodada = 0:n_rod, gini = gini)

p_gini <- ggplot(df_gini, aes(x = rodada, y = gini)) +
    geom_line(color = "#E74C3C", linewidth = 1.5) +
    geom_area(alpha = 0.2, fill = "#E74C3C") +
    geom_point(color = "#E74C3C", size = 2) +
    scale_y_continuous(limits = c(0, 0.8)) +
    labs(
        title = "Evolução da Desigualdade (Coeficiente de Gini)",
        subtitle = "De igualdade inicial para alta concentração",
        x = "Rodada (Anos)",
        y = "Coeficiente de Gini",
        caption = "Efeito Matthew: Pequenas diferenças geram grande desigualdade"
    ) +
    theme_minimal() +
    theme(
        plot.title = element_text(size = 14, face = "bold"),
        plot.background = element_rect(fill = "white", color = NA)
    )

ggsave("evolucao_gini.png", p_gini, width = 10, height = 6, dpi = 150)
cat("   ✅ evolucao_gini.png\n\n")

# Trajetórias
df_riqueza <- as_tibble(riqueza) %>%
    mutate(rodada = 0:n_rod) %>%
    pivot_longer(cols = -rodada, names_to = "ind", values_to = "riqueza")

p_traj <- ggplot(df_riqueza, aes(x = rodada, y = riqueza, group = ind)) +
    geom_line(alpha = 0.4, color = "#3498DB") +
    geom_hline(yintercept = ri, linetype = "dashed", color = "red", linewidth = 1) +
    scale_y_log10(labels = scales::dollar_format(prefix = "R$ ")) +
    labs(
        title = "Trajetórias de Riqueza ao Longo do Tempo",
        subtitle = "50 indivíduos começando com a mesma riqueza",
        x = "Rodada (Anos)",
        y = "Riqueza (escala log)",
        caption = "Linha vermelha = riqueza inicial igual"
    ) +
    theme_minimal() +
    theme(
        plot.title = element_text(size = 14, face = "bold"),
        plot.background = element_rect(fill = "white", color = NA)
    )

ggsave("trajetorias_riqueza.png", p_traj, width = 10, height = 6, dpi = 150)
cat("   ✅ trajetorias_riqueza.png\n\n")

# =============================================================================
# FINALIZAÇÃO
# =============================================================================
cat("═══════════════════════════════════════════════════════════════════\n")
cat("🎉 TODAS AS VISUALIZAÇÕES GERADAS!\n")
cat("═══════════════════════════════════════════════════════════════════\n\n")
cat("📊 Arquivos criados:\n")
cat("   • mapa_violencia_2022.png\n")
cat("   • rede_deputados.png\n")
cat("   • wordcloud_2020.png\n")
cat("   • evolucao_gini.png\n")
cat("   • trajetorias_riqueza.png\n\n")
