# =============================================================================
# 03_REDE_DEPUTADOS.R
# Visualização de Redes de Votação de Deputados
# =============================================================================
# Este script cria uma visualização de rede mostrando como deputados se
# conectam baseado em votações similares, com clusters por partido.
#
# BIBLIOTECAS NECESSÁRIAS:
# install.packages(c("igraph", "ggraph", "tidygraph", "dplyr", "ggplot2"))
# =============================================================================

library(igraph)
library(ggraph)
library(tidygraph)
library(dplyr)
library(ggplot2)

# =============================================================================
# 1. CRIAR DADOS SIMULADOS DE DEPUTADOS
# =============================================================================

set.seed(42)

# Partidos e suas cores (aproximadas às cores reais)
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

# Criar 60 deputados simulados
n_deputados <- 60

deputados <- tibble(
    id = 1:n_deputados,
    nome = paste0("Dep.", sprintf("%02d", 1:n_deputados)),
    partido = sample(partidos$partido, n_deputados,
        replace = TRUE,
        prob = c(
            0.15, 0.05, 0.08, 0.18, 0.10, 0.08,
            0.12, 0.06, 0.10, 0.08
        )
    )
) %>%
    left_join(partidos, by = "partido")

# =============================================================================
# 2. SIMULAR VOTAÇÕES E CRIAR CONEXÕES
# =============================================================================

# Simular 50 votações
n_votacoes <- 50

# Matriz de votos (1 = sim, 0 = não)
votos <- matrix(0, nrow = n_deputados, ncol = n_votacoes)

for (i in 1:n_deputados) {
    espectro_dep <- deputados$espectro[i]

    for (j in 1:n_votacoes) {
        # Votações tendem a ser alinhadas por espectro
        if (espectro_dep == "esquerda") {
            prob_sim <- ifelse(j %% 3 == 0, 0.8, 0.2) # Esquerda vota sim em 1/3 das votações
        } else if (espectro_dep == "direita") {
            prob_sim <- ifelse(j %% 3 == 0, 0.2, 0.8) # Direita vota ao contrário
        } else {
            prob_sim <- 0.5 # Centro é mais variável
        }
        votos[i, j] <- rbinom(1, 1, prob_sim)
    }
}

# Calcular similaridade de votação (índice de concordância)
calcular_similaridade <- function(v1, v2) {
    sum(v1 == v2) / length(v1)
}

# Criar matriz de adjacência baseada em similaridade
adj_matrix <- matrix(0, nrow = n_deputados, ncol = n_deputados)

for (i in 1:(n_deputados - 1)) {
    for (j in (i + 1):n_deputados) {
        sim <- calcular_similaridade(votos[i, ], votos[j, ])
        # Só cria aresta se similaridade > 70%
        if (sim > 0.70) {
            adj_matrix[i, j] <- sim
            adj_matrix[j, i] <- sim
        }
    }
}

# =============================================================================
# 3. CRIAR GRAFO
# =============================================================================

# Criar grafo a partir da matriz
g <- graph_from_adjacency_matrix(
    adj_matrix,
    mode = "undirected",
    weighted = TRUE,
    diag = FALSE
)

# Adicionar atributos dos nós
V(g)$name <- deputados$nome
V(g)$partido <- deputados$partido
V(g)$cor <- deputados$cor
V(g)$espectro <- deputados$espectro

# Converter para tidygraph para usar ggraph
tg <- as_tbl_graph(g) %>%
    activate(nodes) %>%
    mutate(
        partido = deputados$partido,
        espectro = deputados$espectro,
        grau = centrality_degree()
    )

# =============================================================================
# 4. CRIAR VISUALIZAÇÃO
# =============================================================================

cat("🕸️ Criando visualização de rede...\n")

# Paleta de cores por partido
cores_partidos <- setNames(partidos$cor, partidos$partido)

# Visualização principal
p_rede <- tg %>%
    ggraph(layout = "fr") + # Layout força-direcionada (Fruchterman-Reingold)
    # Arestas (conexões)
    geom_edge_link(
        aes(alpha = weight),
        color = "gray70",
        width = 0.3
    ) +
    # Nós (deputados)
    geom_node_point(
        aes(color = partido, size = grau),
        alpha = 0.85
    ) +
    # Labels para nós com mais conexões
    geom_node_text(
        aes(label = ifelse(grau > quantile(grau, 0.85), name, "")),
        size = 2.5,
        repel = TRUE
    ) +
    scale_color_manual(values = cores_partidos, name = "Partido") +
    scale_size_continuous(range = c(3, 10), name = "Conexões") +
    scale_edge_alpha_continuous(range = c(0.1, 0.4)) +
    labs(
        title = "Rede de Votação de Deputados",
        subtitle = "Conexões baseadas em similaridade de votos (>70% concordância)",
        caption = "Dados simulados | Tamanho = número de conexões | @CursoR_Sociologia"
    ) +
    theme_graph(base_family = "sans") +
    theme(
        plot.title = element_text(size = 16, face = "bold", hjust = 0.5),
        plot.subtitle = element_text(size = 11, hjust = 0.5, color = "gray40"),
        plot.caption = element_text(size = 9, color = "gray50"),
        legend.position = "right",
        plot.background = element_rect(fill = "white", color = NA)
    ) +
    guides(edge_alpha = "none")

# Salvar
ggsave("rede_deputados.png", p_rede, width = 14, height = 10, dpi = 150)
cat("✅ Rede salva: rede_deputados.png\n")

# =============================================================================
# 5. ANÁLISE ADICIONAL: REDE POR ESPECTRO
# =============================================================================

p_espectro <- tg %>%
    ggraph(layout = "fr") +
    geom_edge_link(
        aes(alpha = weight),
        color = "gray80",
        width = 0.2
    ) +
    geom_node_point(
        aes(color = espectro, size = grau),
        alpha = 0.8
    ) +
    scale_color_manual(
        values = c("esquerda" = "#E74C3C", "centro" = "#F39C12", "direita" = "#3498DB"),
        name = "Espectro"
    ) +
    scale_size_continuous(range = c(3, 10), name = "Conexões") +
    labs(
        title = "Polarização Política na Câmara",
        subtitle = "Deputados agrupados por espectro ideológico",
        caption = "Observe como esquerda e direita formam clusters separados"
    ) +
    theme_graph() +
    theme(
        plot.title = element_text(size = 16, face = "bold", hjust = 0.5),
        plot.subtitle = element_text(size = 11, hjust = 0.5, color = "gray40"),
        plot.background = element_rect(fill = "white", color = NA)
    )

ggsave("rede_espectro.png", p_espectro, width = 12, height = 10, dpi = 150)
cat("✅ Rede por espectro salva: rede_espectro.png\n")

# =============================================================================
# 6. ESTATÍSTICAS DA REDE
# =============================================================================

cat("\n")
cat("═══════════════════════════════════════════════════════════════════\n")
cat("📊 ESTATÍSTICAS DA REDE\n")
cat("═══════════════════════════════════════════════════════════════════\n")
cat("\n")
cat("🔢 Número de deputados:", vcount(g), "\n")
cat("🔗 Número de conexões:", ecount(g), "\n")
cat("📏 Densidade da rede:", round(edge_density(g), 3), "\n")
cat("🎯 Clustering médio:", round(transitivity(g, type = "average"), 3), "\n")
cat("\n")

# Top 5 deputados mais conectados
top_conectados <- deputados %>%
    mutate(grau = degree(g)) %>%
    arrange(desc(grau)) %>%
    head(5)

cat("🏆 Top 5 deputados mais conectados:\n")
for (i in 1:5) {
    cat(sprintf(
        "   %d. %s (%s) - %d conexões\n",
        i, top_conectados$nome[i], top_conectados$partido[i], top_conectados$grau[i]
    ))
}

cat("\n")
cat("═══════════════════════════════════════════════════════════════════\n")
cat("🎉 DEMONSTRAÇÃO CONCLUÍDA!\n")
cat("═══════════════════════════════════════════════════════════════════\n")
cat("\n")
cat("📊 Arquivos gerados:\n")
cat("   • rede_deputados.png (rede por partido)\n")
cat("   • rede_espectro.png (rede por espectro político)\n")
cat("\n")
cat("💡 O que você aprendeu:\n")
cat("   • Criar grafos com {igraph}\n")
cat("   • Visualizar redes com {ggraph}\n")
cat("   • Calcular métricas de centralidade\n")
cat("   • Identificar clusters e comunidades\n")
cat("\n")
