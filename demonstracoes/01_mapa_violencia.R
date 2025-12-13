# =============================================================================
# 01_MAPA_VIOLENCIA.R
# Mapa Animado da Violência no Brasil
# =============================================================================
# Este script cria uma visualização geoespacial animada mostrando a evolução
# das taxas de homicídio por estado brasileiro ao longo de 10 anos.
#
# BIBLIOTECAS NECESSÁRIAS:
# install.packages(c("ggplot2", "gganimate", "sf", "geobr", "dplyr", "viridis"))
# =============================================================================

# Carregar bibliotecas
library(ggplot2)
library(gganimate)
library(sf)
library(geobr)
library(dplyr)
library(viridis)

# -----------------------------------------------------------------------------
# 1. CARREGAR MAPA DO BRASIL
# -----------------------------------------------------------------------------
cat("📍 Baixando mapa do Brasil (pode demorar na primeira vez)...\n")

# Obter geometria dos estados brasileiros
estados <- read_state(year = 2020, showProgress = FALSE)

# -----------------------------------------------------------------------------
# 2. CRIAR DADOS SIMULADOS DE VIOLÊNCIA
# -----------------------------------------------------------------------------
# Dados representativos baseados em estatísticas reais do Atlas da Violência
# Taxas por 100 mil habitantes

set.seed(42)

# Lista de estados
siglas <- c(
    "AC", "AL", "AP", "AM", "BA", "CE", "DF", "ES", "GO", "MA",
    "MT", "MS", "MG", "PA", "PB", "PR", "PE", "PI", "RJ", "RN",
    "RS", "RO", "RR", "SC", "SP", "SE", "TO"
)

# Taxas base (aproximadas ao real) por estado
taxas_base <- c(
    AC = 22, AL = 55, AP = 38, AM = 28, BA = 42, CE = 50, DF = 20, ES = 35,
    GO = 38, MA = 30, MT = 32, MS = 22, MG = 18, PA = 42, PB = 35, PR = 25,
    PE = 45, PI = 20, RJ = 40, RN = 45, RS = 25, RO = 32, RR = 28, SC = 12,
    SP = 10, SE = 45, TO = 25
)

# Criar dados para 10 anos (2013-2022)
anos <- 2013:2022

dados_violencia <- expand.grid(
    abbrev_state = siglas,
    ano = anos,
    stringsAsFactors = FALSE
) %>%
    mutate(
        taxa_base = taxas_base[abbrev_state],
        # Simular tendência temporal com alguma variação
        tendencia = case_when(
            abbrev_state %in% c("CE", "RN", "SE") ~ 0.03, # Aumento
            abbrev_state %in% c("SP", "RJ", "ES") ~ -0.04, # Queda
            TRUE ~ runif(n(), -0.02, 0.02) # Variação leve
        ),
        taxa = taxa_base * (1 + tendencia * (ano - 2013)) + rnorm(n(), 0, 3),
        taxa = pmax(taxa, 5) # Mínimo de 5
    ) %>%
    select(abbrev_state, ano, taxa)

# -----------------------------------------------------------------------------
# 3. UNIR DADOS COM GEOMETRIA
# -----------------------------------------------------------------------------
dados_mapa <- estados %>%
    left_join(dados_violencia, by = "abbrev_state")

# -----------------------------------------------------------------------------
# 4. CRIAR VISUALIZAÇÃO ESTÁTICA (preview)
# -----------------------------------------------------------------------------
cat("🎨 Criando visualização...\n")

# Visualização para um ano específico
p_estatico <- dados_mapa %>%
    filter(ano == 2022) %>%
    ggplot() +
    geom_sf(aes(fill = taxa), color = "white", size = 0.3) +
    scale_fill_viridis(
        option = "inferno",
        name = "Taxa de\nHomicídios\n(por 100 mil)",
        limits = c(5, 60)
    ) +
    labs(
        title = "Taxa de Homicídios por Estado - Brasil 2022",
        subtitle = "Dados simulados baseados no Atlas da Violência",
        caption = "Fonte: Simulação para fins didáticos | @CursoR_Sociologia"
    ) +
    theme_void() +
    theme(
        plot.title = element_text(size = 18, face = "bold", hjust = 0.5),
        plot.subtitle = element_text(size = 12, hjust = 0.5, color = "gray40"),
        plot.caption = element_text(size = 9, color = "gray50"),
        legend.position = "right",
        legend.title = element_text(size = 10, face = "bold"),
        plot.background = element_rect(fill = "white", color = NA),
        plot.margin = margin(20, 20, 20, 20)
    )

# Salvar versão estática
ggsave("mapa_violencia_2022.png", p_estatico, width = 10, height = 8, dpi = 150)
cat("✅ Mapa estático salvo: mapa_violencia_2022.png\n")

# -----------------------------------------------------------------------------
# 5. CRIAR ANIMAÇÃO
# -----------------------------------------------------------------------------
cat("🎬 Criando animação (isso pode demorar alguns minutos)...\n")

p_animado <- dados_mapa %>%
    ggplot() +
    geom_sf(aes(fill = taxa), color = "white", size = 0.3) +
    scale_fill_viridis(
        option = "inferno",
        name = "Taxa de\nHomicídios\n(por 100 mil)",
        limits = c(5, 60)
    ) +
    labs(
        title = "Evolução da Violência no Brasil",
        subtitle = "Ano: {floor(frame_time)}",
        caption = "Dados simulados | Taxas por 100 mil habitantes"
    ) +
    theme_void() +
    theme(
        plot.title = element_text(size = 20, face = "bold", hjust = 0.5),
        plot.subtitle = element_text(size = 16, hjust = 0.5, color = "#E74C3C"),
        plot.caption = element_text(size = 10, color = "gray50"),
        legend.position = "right",
        legend.title = element_text(size = 11, face = "bold"),
        plot.background = element_rect(fill = "white", color = NA),
        plot.margin = margin(20, 20, 20, 20)
    ) +
    # Animação
    transition_time(ano) +
    ease_aes("cubic-in-out")

# Renderizar animação
anim <- animate(
    p_animado,
    nframes = 100,
    fps = 10,
    width = 800,
    height = 600,
    renderer = gifski_renderer()
)

# Salvar
anim_save("mapa_violencia_animado.gif", animation = anim)
cat("✅ Animação salva: mapa_violencia_animado.gif\n")

# -----------------------------------------------------------------------------
# MENSAGEM FINAL
# -----------------------------------------------------------------------------
cat("\n")
cat("═══════════════════════════════════════════════════════════════════\n")
cat("🎉 DEMONSTRAÇÃO CONCLUÍDA!\n")
cat("═══════════════════════════════════════════════════════════════════\n")
cat("\n")
cat("📊 Arquivos gerados:\n")
cat("   • mapa_violencia_2022.png (mapa estático)\n")
cat("   • mapa_violencia_animado.gif (animação 10 anos)\n")
cat("\n")
cat("💡 O que você aprendeu:\n")
cat("   • Carregar dados geoespaciais com {geobr}\n")
cat("   • Criar mapas com {ggplot2} + {sf}\n")
cat("   • Animar visualizações com {gganimate}\n")
cat("   • Usar paletas de cores profissionais com {viridis}\n")
cat("\n")
cat("═══════════════════════════════════════════════════════════════════\n")
