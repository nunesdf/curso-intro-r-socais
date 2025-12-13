# =============================================================================
# Makefile - Build Unificado do Curso de R
# =============================================================================
# Uso:
#   make all      - Constrói tudo (site, livro, slides)
#   make site     - Apenas o site Quarto
#   make livro    - Apenas o livro Quarto
#   make slides   - Apenas os slides PDF
#   make demos    - Executa as demonstrações
#   make clean    - Remove arquivos gerados
#   make watch    - Modo preview do site
# =============================================================================

.PHONY: all site livro slides demos clean watch help

# Cores para output
CYAN := \033[0;36m
GREEN := \033[0;32m
YELLOW := \033[0;33m
NC := \033[0m # No Color

# Encontra todos os arquivos Rmd na raiz
RMD_FILES := $(wildcard *.Rmd)
PDF_FILES := $(RMD_FILES:.Rmd=.pdf)

# =============================================================================
# TARGETS PRINCIPAIS
# =============================================================================

all: site livro slides
	@echo "$(GREEN)✓ Build completo finalizado!$(NC)"

help:
	@echo "$(CYAN)Comandos disponíveis:$(NC)"
	@echo "  make all     - Constrói tudo (site, livro, slides)"
	@echo "  make site    - Apenas o site Quarto"
	@echo "  make livro   - Apenas o livro Quarto"
	@echo "  make slides  - Apenas os slides PDF"
	@echo "  make demos   - Executa as demonstrações"
	@echo "  make clean   - Remove arquivos gerados"
	@echo "  make watch   - Modo preview do site"

# =============================================================================
# SITE QUARTO
# =============================================================================

site:
	@echo "$(CYAN)📦 Construindo site...$(NC)"
	cd site && quarto render
	@echo "$(GREEN)✓ Site gerado em site/_site/$(NC)"

watch:
	@echo "$(CYAN)👁️ Iniciando preview do site...$(NC)"
	cd site && quarto preview

# =============================================================================
# LIVRO QUARTO
# =============================================================================

livro:
	@echo "$(CYAN)📚 Construindo livro...$(NC)"
	cd livro && quarto render
	@echo "$(GREEN)✓ Livro gerado em livro/_book/$(NC)"

livro-pdf:
	@echo "$(CYAN)📚 Construindo livro PDF...$(NC)"
	cd livro && quarto render --to pdf
	@echo "$(GREEN)✓ PDF do livro gerado$(NC)"

# =============================================================================
# SLIDES R MARKDOWN
# =============================================================================

slides: $(PDF_FILES)
	@echo "$(GREEN)✓ Todos os slides gerados$(NC)"

%.pdf: %.Rmd
	@echo "$(CYAN)📊 Renderizando $<...$(NC)"
	Rscript -e "rmarkdown::render('$<')"

# =============================================================================
# DEMONSTRAÇÕES
# =============================================================================

demos:
	@echo "$(CYAN)🚀 Executando demonstrações...$(NC)"
	cd demonstracoes && Rscript render_all.R
	@echo "$(GREEN)✓ Demonstrações executadas$(NC)"

# =============================================================================
# LIMPEZA
# =============================================================================

clean:
	@echo "$(YELLOW)🧹 Limpando arquivos gerados...$(NC)"
	rm -rf site/_site site/_freeze
	rm -rf livro/_book livro/_freeze
	rm -f *.pdf *.tex *.log
	rm -rf *_files *_cache
	@echo "$(GREEN)✓ Limpeza concluída$(NC)"

clean-cache:
	@echo "$(YELLOW)🧹 Limpando caches...$(NC)"
	rm -rf site/_freeze livro/_freeze
	rm -rf *_cache site/modulos/*_cache livro/*_cache
	@echo "$(GREEN)✓ Caches removidos$(NC)"

# =============================================================================
# VERIFICAÇÃO
# =============================================================================

check:
	@echo "$(CYAN)🔍 Verificando ambiente...$(NC)"
	@which quarto > /dev/null && echo "✓ Quarto instalado" || echo "✗ Quarto não encontrado"
	@which Rscript > /dev/null && echo "✓ R instalado" || echo "✗ R não encontrado"
	@echo "$(GREEN)✓ Verificação concluída$(NC)"
