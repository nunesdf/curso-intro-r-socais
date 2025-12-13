# Introdução ao R - Slides

Curso introdutório de R para cientistas sociais, com foco em aplicações para a sociologia.

## 🌐 Site do Curso

O curso está disponível como um **site web interativo** na pasta `site/`.

### Preview Local

```bash
cd site
quarto preview
```

### Publicar no GitHub Pages

O repositório inclui um workflow do GitHub Actions para deploy automático:

1. Faça push para a branch `main`
2. O site será publicado automaticamente em: `https://seu-usuario.github.io/intro-r-ciencias-sociais/`

Alternativamente, use o comando manual:

```bash
cd site
quarto publish gh-pages
```

## 📚 Conteúdo do Curso

1. **O Básico** - Tipos de dados, objetos, importação e exportação
2. **Manipulação de Dados** - Tidyverse, pipes, filtragem, agrupamento
3. **Compreendendo Dados** - Estatísticas descritivas e visualizações
4. **Análises Básicas** - Testes t, ANOVA, regressão linear
5. **Modelos Lineares Generalizados** - Logística, Poisson, beta
6. **Modelos Multinível** - GEE e efeitos mistos
7. **Outras Técnicas** - Mediação, SEM, Machine Learning
8. **Funções** - Criando suas próprias funções
9. **Visualização Avançada** - ggplot2 avançado
10. **Text Mining** - Análise de texto

## 🚀 Demonstrações

A pasta `demonstracoes/` contém 5 projetos impressionantes para motivar alunos:

- Mapa animado da violência
- Dashboard Shiny interativo
- Rede de votação de deputados
- Word cloud de discursos políticos
- Simulação de desigualdade social

## 📖 Livro

O conteúdo também está disponível como livro Quarto em `livro/`.

## Contexto

Os exemplos utilizam dados sociológicos simulados, incluindo variáveis como:
- Estratificação e classe social
- Participação cívica e política
- Alienação social e bem-estar subjetivo
- Composição familiar e redes sociais

## Autor Original

Tyson S. Barrett - Utah State University (versão em inglês, 2017)

## Tradução e Adaptação

Versão em português com exemplos adaptados para o contexto da sociologia brasileira.

