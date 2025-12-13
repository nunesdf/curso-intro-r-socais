# =============================================================================
# render_all.R - Renderiza todas as demonstrações
# =============================================================================
# Este script executa todos os projetos de demonstração e gera suas visualizações.
#
# Uso:
#   source("render_all.R")
#   # ou via Make: make demos
# =============================================================================

cat("═══════════════════════════════════════════════════════════════════════════\n")
cat("                    Renderizando Demonstrações do Curso                    \n")
cat("═══════════════════════════════════════════════════════════════════════════\n\n")

# Configuração
options(warn = 1) # Mostra warnings imediatamente

# Lista de scripts de demonstração
demo_scripts <- c(
    "01_mapa_violencia.R",
    "03_rede_deputados.R",
    "04_wordcloud_discursos.R",
    "05_simulacao_desigualdade.R"
)

# Função para executar script com tratamento de erro
run_demo <- function(script) {
    cat(sprintf("\n📊 Executando: %s\n", script))
    cat(paste(rep("-", 60), collapse = ""), "\n")

    if (!file.exists(script)) {
        cat(sprintf("⚠️  Arquivo não encontrado: %s\n", script))
        return(FALSE)
    }

    tryCatch(
        {
            source(script, local = new.env())
            cat(sprintf("✅ Concluído: %s\n", script))
            return(TRUE)
        },
        error = function(e) {
            cat(sprintf("❌ Erro em %s: %s\n", script, e$message))
            return(FALSE)
        }
    )
}

# Executa cada demonstração
results <- sapply(demo_scripts, run_demo)

# Renderiza slides motivacionais
cat("\n📊 Renderizando slides: 00_Poder_do_R.Rmd\n")
cat(paste(rep("-", 60), collapse = ""), "\n")

if (file.exists("00_Poder_do_R.Rmd")) {
    tryCatch(
        {
            rmarkdown::render("00_Poder_do_R.Rmd", quiet = TRUE)
            cat("✅ Slides motivacionais renderizados\n")
        },
        error = function(e) {
            cat(sprintf("❌ Erro ao renderizar slides: %s\n", e$message))
        }
    )
}

# Resumo
cat("\n═══════════════════════════════════════════════════════════════════════════\n")
cat("                              RESUMO                                       \n")
cat("═══════════════════════════════════════════════════════════════════════════\n")
cat(sprintf("✅ Sucesso: %d\n", sum(results)))
cat(sprintf("❌ Falha:   %d\n", sum(!results)))
cat("\n")

# Lista arquivos gerados
cat("📁 Visualizações geradas:\n")
pngs <- list.files(pattern = "\\.png$")
gifs <- list.files(pattern = "\\.gif$")
for (f in c(pngs, gifs)) {
    cat(sprintf("   → %s\n", f))
}
