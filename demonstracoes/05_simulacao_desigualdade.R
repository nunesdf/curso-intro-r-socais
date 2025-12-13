# =============================================================================
# 05_SIMULACAO_DESIGUALDADE.R
# Simulação do Efeito Matthew - Como pequenas diferenças geram desigualdade
# =============================================================================
# Este script demonstra como pequenas vantagens iniciais podem levar a
# grandes desigualdades ao longo do tempo, através de uma simulação
# inspirada no conceito sociológico do "Efeito Matthew".
#
# BIBLIOTECAS NECESSÁRIAS:
# install.packages(c("ggplot2", "dplyr", "gganimate", "tidyr", "ggridges"))
# =============================================================================

library(ggplot2)
library(dplyr)
library(gganimate)
library(tidyr)
library(ggridges)

# =============================================================================
# O EFEITO MATTHEW
# =============================================================================
# "Pois àquele que tem será dado mais, e terá em abundância.
#  Mas àquele que não tem, até o que tem lhe será tirado."
#                                          - Mateus 25:29
#
# Conceito cunhado pelo sociólogo Robert K. Merton (1968) para descrever
# como pequenas vantagens iniciais se acumulam em grandes diferenças.
# =============================================================================

cat("═══════════════════════════════════════════════════════════════════\n")
cat("📊 SIMULAÇÃO: O EFEITO MATTHEW E A DESIGUALDADE\n")
cat("═══════════════════════════════════════════════════════════════════\n\n")

set.seed(42)

# =============================================================================
# 1. PARÂMETROS DA SIMULAÇÃO
# =============================================================================

n_individuos <- 100 # Número de indivíduos
n_rodadas <- 50 # Número de rodadas (anos)
riqueza_inicial <- 100 # Riqueza inicial igual para todos
taxa_retorno <- 0.05 # Taxa de retorno do capital (5%)
variabilidade <- 0.10 # Variabilidade aleatória (choque)

cat("⚙️ Parâmetros:\n")
cat(sprintf("   • %d indivíduos\n", n_individuos))
cat(sprintf("   • %d rodadas temporais\n", n_rodadas))
cat(sprintf("   • Riqueza inicial: R$ %.0f (igual para todos)\n", riqueza_inicial))
cat(sprintf("   • Taxa de retorno: %.0f%%\n", taxa_retorno * 100))
cat(sprintf("   • Variabilidade: %.0f%%\n\n", variabilidade * 100))

# =============================================================================
# 2. FUNÇÃO DE SIMULAÇÃO
# =============================================================================

simular_desigualdade <- function(n_ind, n_rod, ri_inicial, taxa, var) {
    # Matriz para armazenar resultados
    riqueza <- matrix(0, nrow = n_rod + 1, ncol = n_ind)
    riqueza[1, ] <- ri_inicial

    # Coeficiente de Gini por rodada
    gini <- numeric(n_rod + 1)

    calcular_gini <- function(x) {
        x <- sort(x)
        n <- length(x)
        g <- (2 * sum((1:n) * x) - (n + 1) * sum(x)) / (n * sum(x))
        return(g)
    }

    gini[1] <- calcular_gini(riqueza[1, ])

    # Simulação
    for (t in 2:(n_rod + 1)) {
        for (i in 1:n_ind) {
            # Retorno proporcional à riqueza atual (quem tem mais, ganha mais)
            retorno <- riqueza[t - 1, i] * taxa

            # Choque aleatório (sorte/azar)
            choque <- rnorm(1, mean = 0, sd = riqueza[t - 1, i] * var)

            # Nova riqueza (mínimo de 1 para não zerar)
            riqueza[t, i] <- max(1, riqueza[t - 1, i] + retorno + choque)
        }
        gini[t] <- calcular_gini(riqueza[t, ])
    }

    list(riqueza = riqueza, gini = gini)
}

# =============================================================================
# 3. EXECUTAR SIMULAÇÃO
# =============================================================================

cat("🎲 Executando simulação...\n")

resultado <- simular_desigualdade(
    n_individuos, n_rodadas, riqueza_inicial, taxa_retorno, variabilidade
)

cat("✅ Simulação concluída!\n\n")

# Converter para dataframe
df_riqueza <- as_tibble(resultado$riqueza) %>%
    mutate(rodada = 0:n_rodadas) %>%
    pivot_longer(
        cols = -rodada,
        names_to = "individuo",
        values_to = "riqueza"
    ) %>%
    mutate(individuo = as.numeric(gsub("V", "", individuo)))

df_gini <- tibble(
    rodada = 0:n_rodadas,
    gini = resultado$gini
)

# =============================================================================
# 4. ESTATÍSTICAS FINAIS
# =============================================================================

riqueza_final <- resultado$riqueza[n_rodadas + 1, ]

cat("📊 RESULTADOS APÓS", n_rodadas, "RODADAS:\n")
cat("─────────────────────────────────────\n")
cat(sprintf("   • Riqueza mínima: R$ %.0f\n", min(riqueza_final)))
cat(sprintf("   • Riqueza máxima: R$ %.0f\n", max(riqueza_final)))
cat(sprintf("   • Riqueza média: R$ %.0f\n", mean(riqueza_final)))
cat(sprintf("   • Riqueza mediana: R$ %.0f\n", median(riqueza_final)))
cat(sprintf("   • Desvio padrão: R$ %.0f\n\n", sd(riqueza_final)))

# Concentração
top10 <- sum(sort(riqueza_final, decreasing = TRUE)[1:10])
total <- sum(riqueza_final)

cat(sprintf(
    "   🏆 Os 10%% mais ricos possuem: %.1f%% da riqueza total\n",
    100 * top10 / total
))
cat(sprintf(
    "   📈 Coeficiente de Gini final: %.3f\n\n",
    resultado$gini[n_rodadas + 1]
))

# =============================================================================
# 5. VISUALIZAÇÕES
# =============================================================================

cat("🎨 Criando visualizações...\n")

# 5.1 Trajetórias individuais
p_trajetorias <- df_riqueza %>%
    ggplot(aes(x = rodada, y = riqueza, group = individuo)) +
    geom_line(alpha = 0.3, color = "#3498DB") +
    geom_hline(
        yintercept = riqueza_inicial, linetype = "dashed",
        color = "red", linewidth = 1
    ) +
    annotate("text",
        x = 5, y = riqueza_inicial + 20,
        label = "Riqueza inicial (igual para todos)",
        color = "red", hjust = 0
    ) +
    scale_y_log10(labels = scales::dollar_format(prefix = "R$ ")) +
    labs(
        title = "Trajetórias de Riqueza ao Longo do Tempo",
        subtitle = paste0(
            "100 indivíduos começando com a mesma riqueza - ",
            "Escala logarítmica"
        ),
        x = "Rodada (Anos)",
        y = "Riqueza (log)",
        caption = "Efeito Matthew: Pequenas diferenças se amplificam"
    ) +
    theme_minimal() +
    theme(
        plot.title = element_text(size = 16, face = "bold"),
        plot.subtitle = element_text(size = 11, color = "gray40"),
        plot.background = element_rect(fill = "white", color = NA)
    )

ggsave("trajetorias_riqueza.png", p_trajetorias, width = 12, height = 7, dpi = 150)
cat("   ✅ Trajetórias salvas: trajetorias_riqueza.png\n")

# 5.2 Evolução do Gini
p_gini <- df_gini %>%
    ggplot(aes(x = rodada, y = gini)) +
    geom_line(color = "#E74C3C", linewidth = 1.5) +
    geom_point(color = "#E74C3C", size = 2) +
    geom_area(alpha = 0.2, fill = "#E74C3C") +
    scale_y_continuous(limits = c(0, 1)) +
    labs(
        title = "Evolução da Desigualdade (Coeficiente de Gini)",
        subtitle = "De igualdade perfeita (0) para alta concentração",
        x = "Rodada (Anos)",
        y = "Coeficiente de Gini",
        caption = "0 = igualdade perfeita | 1 = desigualdade máxima"
    ) +
    theme_minimal() +
    theme(
        plot.title = element_text(size = 16, face = "bold"),
        plot.subtitle = element_text(size = 11, color = "gray40"),
        plot.background = element_rect(fill = "white", color = NA)
    )

ggsave("evolucao_gini.png", p_gini, width = 10, height = 6, dpi = 150)
cat("   ✅ Gini salvo: evolucao_gini.png\n")

# 5.3 Distribuição ao longo do tempo (ridgeline plot)
p_ridge <- df_riqueza %>%
    filter(rodada %in% c(0, 10, 20, 30, 40, 50)) %>%
    mutate(rodada = factor(rodada)) %>%
    ggplot(aes(x = riqueza, y = rodada, fill = rodada)) +
    geom_density_ridges(alpha = 0.7, scale = 2) +
    scale_fill_viridis_d(option = "plasma") +
    scale_x_log10(labels = scales::dollar_format(prefix = "R$ ")) +
    labs(
        title = "Como a Distribuição Muda ao Longo do Tempo",
        subtitle = "De uma distribuição concentrada para uma cauda longa",
        x = "Riqueza (escala log)",
        y = "Rodada",
        fill = "Rodada"
    ) +
    theme_minimal() +
    theme(
        plot.title = element_text(size = 16, face = "bold"),
        legend.position = "none",
        plot.background = element_rect(fill = "white", color = NA)
    )

ggsave("distribuicao_ridge.png", p_ridge, width = 10, height = 8, dpi = 150)
cat("   ✅ Ridgeline salvo: distribuicao_ridge.png\n")

# 5.4 Animação
cat("   🎬 Criando animação (pode demorar)...\n")

p_animado <- df_riqueza %>%
    ggplot(aes(x = riqueza)) +
    geom_histogram(aes(y = after_stat(density)),
        bins = 30, fill = "#3498DB", alpha = 0.7
    ) +
    geom_density(color = "#E74C3C", linewidth = 1.2) +
    scale_x_log10(labels = scales::dollar_format(prefix = "R$ ")) +
    labs(
        title = "Evolução da Distribuição de Riqueza",
        subtitle = "Rodada: {frame_time}",
        x = "Riqueza (escala log)",
        y = "Densidade",
        caption = "Observe como a distribuição 'estica' ao longo do tempo"
    ) +
    theme_minimal() +
    theme(
        plot.title = element_text(size = 18, face = "bold", hjust = 0.5),
        plot.subtitle = element_text(size = 14, hjust = 0.5, color = "#E74C3C"),
        plot.background = element_rect(fill = "white", color = NA)
    ) +
    transition_time(rodada) +
    ease_aes("cubic-in-out")

anim <- animate(
    p_animado,
    nframes = 100,
    fps = 10,
    width = 700,
    height = 500,
    renderer = gifski_renderer()
)

anim_save("desigualdade_animada.gif", animation = anim)
cat("   ✅ Animação salva: desigualdade_animada.gif\n")

# =============================================================================
# 6. COMPARAÇÃO: COM E SEM REDISTRIBUIÇÃO
# =============================================================================

cat("\n📊 Simulando cenário com política de redistribuição...\n")

# Simulação com imposto redistributivo
simular_com_redistribuicao <- function(n_ind, n_rod, ri_inicial, taxa, var, imposto) {
    riqueza <- matrix(0, nrow = n_rod + 1, ncol = n_ind)
    riqueza[1, ] <- ri_inicial
    gini <- numeric(n_rod + 1)

    calcular_gini <- function(x) {
        x <- sort(x)
        n <- length(x)
        g <- (2 * sum((1:n) * x) - (n + 1) * sum(x)) / (n * sum(x))
        return(g)
    }

    gini[1] <- calcular_gini(riqueza[1, ])

    for (t in 2:(n_rod + 1)) {
        for (i in 1:n_ind) {
            retorno <- riqueza[t - 1, i] * taxa
            choque <- rnorm(1, mean = 0, sd = riqueza[t - 1, i] * var)
            riqueza[t, i] <- max(1, riqueza[t - 1, i] + retorno + choque)
        }

        # REDISTRIBUIÇÃO: imposto sobre os ricos, transferência para os pobres
        arrecadado <- sum(riqueza[t, riqueza[t, ] > mean(riqueza[t, ])] * imposto)
        riqueza[t, riqueza[t, ] > mean(riqueza[t, ])] <-
            riqueza[t, riqueza[t, ] > mean(riqueza[t, ])] * (1 - imposto)

        # Distribuir para os mais pobres
        pobres <- which(riqueza[t, ] < mean(riqueza[t, ]))
        if (length(pobres) > 0) {
            riqueza[t, pobres] <- riqueza[t, pobres] + arrecadado / length(pobres)
        }

        gini[t] <- calcular_gini(riqueza[t, ])
    }

    list(riqueza = riqueza, gini = gini)
}

resultado_redis <- simular_com_redistribuicao(
    n_individuos, n_rodadas, riqueza_inicial, taxa_retorno, variabilidade, 0.02
)

# Comparar Ginis
df_comparacao <- tibble(
    rodada = 0:n_rodadas,
    `Sem Redistribuição` = resultado$gini,
    `Com Redistribuição (2%)` = resultado_redis$gini
) %>%
    pivot_longer(-rodada, names_to = "cenario", values_to = "gini")

p_comparacao <- df_comparacao %>%
    ggplot(aes(x = rodada, y = gini, color = cenario)) +
    geom_line(linewidth = 1.5) +
    scale_color_manual(values = c("#E74C3C", "#27AE60")) +
    scale_y_continuous(limits = c(0, 0.8)) +
    labs(
        title = "Impacto de Políticas Redistributivas",
        subtitle = "Comparação de cenários com e sem redistribuição",
        x = "Rodada (Anos)",
        y = "Coeficiente de Gini",
        color = "Cenário"
    ) +
    theme_minimal() +
    theme(
        plot.title = element_text(size = 16, face = "bold"),
        legend.position = "bottom",
        plot.background = element_rect(fill = "white", color = NA)
    )

ggsave("comparacao_redistribuicao.png", p_comparacao, width = 10, height = 6, dpi = 150)
cat("✅ Comparação salva: comparacao_redistribuicao.png\n")

# =============================================================================
# MENSAGEM FINAL
# =============================================================================

cat("\n")
cat("═══════════════════════════════════════════════════════════════════\n")
cat("🎉 DEMONSTRAÇÃO CONCLUÍDA!\n")
cat("═══════════════════════════════════════════════════════════════════\n")
cat("\n")
cat("📊 Arquivos gerados:\n")
cat("   • trajetorias_riqueza.png\n")
cat("   • evolucao_gini.png\n")
cat("   • distribuicao_ridge.png\n")
cat("   • desigualdade_animada.gif\n")
cat("   • comparacao_redistribuicao.png\n")
cat("\n")
cat("💡 O que você aprendeu:\n")
cat("   • Simulações Monte Carlo\n")
cat("   • Cálculo do Coeficiente de Gini\n")
cat("   • Visualização de distribuições (ridgeline plots)\n")
cat("   • Animação de dados temporais\n")
cat("   • Modelagem de sistemas dinâmicos\n")
cat("\n")
cat("📚 Conceitos sociológicos explorados:\n")
cat("   • Efeito Matthew (Robert K. Merton)\n")
cat("   • Acumulação de vantagens\n")
cat("   • Desigualdade estrutural\n")
cat("   • Políticas redistributivas\n")
cat("\n")
cat("═══════════════════════════════════════════════════════════════════\n")
