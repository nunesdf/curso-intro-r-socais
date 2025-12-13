# 🚀 Demonstrações Impressionantes em R

Esta pasta contém **5 projetos de demonstração** que mostram o poder do R para análise de dados sociológicos. Cada projeto foi criado para inspirar e motivar estudantes iniciantes a aprenderem R.

## 📦 Instalação de Dependências

Antes de executar os projetos, instale todas as dependências necessárias:

```r
# Pacotes base
install.packages(c("tidyverse", "dplyr", "ggplot2"))

# Para mapas animados (Projeto 1)
install.packages(c("gganimate", "sf", "geobr", "viridis", "gifski"))

# Para dashboard Shiny (Projeto 2)
install.packages(c("shiny", "bslib", "plotly", "DT", "bsicons"))

# Para análise de redes (Projeto 3)
install.packages(c("igraph", "ggraph", "tidygraph"))

# Para text mining (Projeto 4)
install.packages(c("tidytext", "ggwordcloud"))

# Para simulações (Projeto 5)
install.packages(c("ggridges"))
```

---

## 🗂️ Projetos

### 01. 🗺️ Mapa Animado da Violência no Brasil
**Arquivo:** `01_mapa_violencia.R`

Cria um mapa animado mostrando a evolução das taxas de homicídio por estado brasileiro ao longo de 10 anos.

**O que você aprende:**
- Carregar dados geoespaciais com `{geobr}`
- Criar mapas com `{ggplot2}` + `{sf}`
- Animar visualizações com `{gganimate}`

**Executar:**
```r
source("demonstracoes/01_mapa_violencia.R")
```

---

### 02. 📊 Dashboard Interativo de Indicadores Sociais
**Pasta:** `02_dashboard_social/`

Um dashboard Shiny completo para explorar indicadores sociais brasileiros com filtros interativos, gráficos dinâmicos e tabelas.

**O que você aprende:**
- Framework Shiny para apps web
- Design moderno com `{bslib}` (Bootstrap 5)
- Gráficos interativos com `{plotly}`
- Tabelas com busca e filtros com `{DT}`

**Executar:**
```r
shiny::runApp("demonstracoes/02_dashboard_social")
```

---

### 03. 🕸️ Rede de Votação de Deputados
**Arquivo:** `03_rede_deputados.R`

Visualização de redes mostrando como deputados se conectam baseado em votações similares, com clusters coloridos por partido.

**O que você aprende:**
- Criar e manipular grafos com `{igraph}`
- Visualizar redes elegantes com `{ggraph}`
- Calcular métricas de centralidade
- Identificar comunidades e clusters

**Executar:**
```r
source("demonstracoes/03_rede_deputados.R")
```

---

### 04. 💬 Word Cloud Animada de Discursos Políticos
**Arquivo:** `04_wordcloud_discursos.R`

Análise de text mining de discursos políticos ao longo do tempo, mostrando como os temas dominantes mudaram de 2015 a 2023.

**O que você aprende:**
- Tokenização e limpeza de texto com `{tidytext}`
- Criação de word clouds com `{ggwordcloud}`
- Análise de frequência de termos
- Animação de dados textuais

**Executar:**
```r
source("demonstracoes/04_wordcloud_discursos.R")
```

---

### 05. 📈 Simulação de Desigualdade Social (Efeito Matthew)
**Arquivo:** `05_simulacao_desigualdade.R`

Uma simulação Monte Carlo que demonstra como pequenas diferenças iniciais levam a grandes desigualdades ao longo do tempo.

**O que você aprende:**
- Simulações Monte Carlo
- Cálculo do Coeficiente de Gini
- Visualização de distribuições (ridgeline plots)
- Modelagem de sistemas dinâmicos
- Avaliação de políticas redistributivas

**Conceitos sociológicos:**
- Efeito Matthew (Robert K. Merton)
- Acumulação de vantagens
- Desigualdade estrutural

**Executar:**
```r
source("demonstracoes/05_simulacao_desigualdade.R")
```

---

## 🎓 Aula: O Poder do R
**Arquivo:** `00_Poder_do_R.Rmd`

Slides de apresentação que introduzem o curso mostrando o potencial do R para pesquisa social.

**Renderizar:**
```r
rmarkdown::render("demonstracoes/00_Poder_do_R.Rmd")
```

---

## 📝 Notas

- Todos os dados são **simulados** para fins didáticos
- Os projetos foram projetados para serem **auto-contidos** e **comentados**
- Cada script inclui uma seção "O que você aprendeu" no final

---

**Desenvolvido para o Curso de R para Sociologia | 2024**
