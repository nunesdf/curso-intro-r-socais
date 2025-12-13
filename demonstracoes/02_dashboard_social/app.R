# =============================================================================
# DASHBOARD INTERATIVO DE INDICADORES SOCIAIS
# =============================================================================
# Um dashboard Shiny moderno para explorar indicadores sociais brasileiros
# com visualizações interativas e design responsivo.
#
# PARA EXECUTAR:
# 1. Abra este arquivo no RStudio
# 2. Clique em "Run App" ou execute: shiny::runApp()
#
# BIBLIOTECAS NECESSÁRIAS:
# install.packages(c("shiny", "bslib", "ggplot2", "dplyr", "plotly", "DT"))
# =============================================================================

library(shiny)
library(bslib)
library(ggplot2)
library(dplyr)
library(plotly)
library(DT)

# =============================================================================
# DADOS SIMULADOS
# =============================================================================
# Dados representativos de indicadores sociais brasileiros

set.seed(123)

# Estados brasileiros
estados <- c(
    "AC", "AL", "AP", "AM", "BA", "CE", "DF", "ES", "GO", "MA",
    "MT", "MS", "MG", "PA", "PB", "PR", "PE", "PI", "RJ", "RN",
    "RS", "RO", "RR", "SC", "SP", "SE", "TO"
)

nomes_estados <- c(
    "Acre", "Alagoas", "Amapá", "Amazonas", "Bahia", "Ceará", "Distrito Federal",
    "Espírito Santo", "Goiás", "Maranhão", "Mato Grosso", "Mato Grosso do Sul",
    "Minas Gerais", "Pará", "Paraíba", "Paraná", "Pernambuco", "Piauí",
    "Rio de Janeiro", "Rio Grande do Norte", "Rio Grande do Sul", "Rondônia",
    "Roraima", "Santa Catarina", "São Paulo", "Sergipe", "Tocantins"
)

regioes <- c(
    "Norte", "Nordeste", "Norte", "Norte", "Nordeste", "Nordeste", "Centro-Oeste",
    "Sudeste", "Centro-Oeste", "Nordeste", "Centro-Oeste", "Centro-Oeste",
    "Sudeste", "Norte", "Nordeste", "Sul", "Nordeste", "Nordeste",
    "Sudeste", "Nordeste", "Sul", "Norte", "Norte", "Sul", "Sudeste",
    "Nordeste", "Norte"
)

# Gerar dados para múltiplos anos
anos <- 2015:2023

dados <- expand.grid(
    sigla = estados,
    ano = anos,
    stringsAsFactors = FALSE
) %>%
    mutate(
        nome = nomes_estados[match(sigla, estados)],
        regiao = regioes[match(sigla, estados)],
        # Taxa de homicídios (por 100 mil)
        taxa_homicidio = case_when(
            regiao == "Nordeste" ~ rnorm(n(), 45, 8),
            regiao == "Norte" ~ rnorm(n(), 35, 6),
            regiao == "Sudeste" ~ rnorm(n(), 20, 5),
            regiao == "Sul" ~ rnorm(n(), 18, 4),
            TRUE ~ rnorm(n(), 28, 5)
        ) %>% pmax(8),
        # IDH (0-1)
        idh = case_when(
            regiao == "Sudeste" ~ rnorm(n(), 0.78, 0.03),
            regiao == "Sul" ~ rnorm(n(), 0.77, 0.03),
            regiao == "Centro-Oeste" ~ rnorm(n(), 0.75, 0.03),
            regiao == "Norte" ~ rnorm(n(), 0.68, 0.04),
            TRUE ~ rnorm(n(), 0.66, 0.04)
        ) %>% pmin(0.95) %>% pmax(0.55),
        # Taxa de desemprego (%)
        desemprego = case_when(
            regiao == "Nordeste" ~ rnorm(n(), 14, 3),
            regiao == "Norte" ~ rnorm(n(), 12, 2),
            TRUE ~ rnorm(n(), 10, 2)
        ) %>% pmax(4) %>% pmin(22),
        # Renda média (R$)
        renda_media = case_when(
            sigla == "DF" ~ rnorm(n(), 4500, 300),
            regiao == "Sudeste" ~ rnorm(n(), 2800, 400),
            regiao == "Sul" ~ rnorm(n(), 2600, 350),
            regiao == "Centro-Oeste" ~ rnorm(n(), 2400, 300),
            TRUE ~ rnorm(n(), 1800, 300)
        ) %>% pmax(1200),
        # Taxa de pobreza (%)
        pobreza = case_when(
            regiao == "Nordeste" ~ rnorm(n(), 35, 8),
            regiao == "Norte" ~ rnorm(n(), 28, 6),
            TRUE ~ rnorm(n(), 15, 5)
        ) %>% pmax(3) %>% pmin(55)
    )

# =============================================================================
# UI - INTERFACE DO USUÁRIO
# =============================================================================

ui <- page_navbar(
    title = tags$span(
        tags$img(src = "https://www.r-project.org/logo/Rlogo.svg", height = "30px"),
        " Dashboard Indicadores Sociais"
    ),
    theme = bs_theme(
        version = 5,
        bootswatch = "flatly",
        primary = "#2C3E50",
        secondary = "#18BC9C",
        success = "#18BC9C",
        font_scale = 0.95
    ),
    bg = "#2C3E50",

    # ----- ABA 1: VISÃO GERAL -----
    nav_panel(
        title = "📊 Visão Geral",
        layout_sidebar(
            sidebar = sidebar(
                title = "Filtros",
                width = 280,
                selectInput(
                    "regiao",
                    "Região:",
                    choices = c("Todas" = "Todas", unique(regioes)),
                    selected = "Todas"
                ),
                sliderInput(
                    "ano_geral",
                    "Ano:",
                    min = 2015,
                    max = 2023,
                    value = 2023,
                    step = 1,
                    sep = "",
                    animate = animationOptions(interval = 1000)
                ),
                hr(),
                tags$div(
                    class = "text-muted small",
                    tags$p("💡 Use o botão de play para animar os dados ao longo do tempo."),
                    tags$p("📝 Dados simulados para fins didáticos.")
                )
            ),
            # Conteúdo principal
            layout_columns(
                col_widths = c(3, 3, 3, 3),
                value_box(
                    title = "Taxa Média de Homicídios",
                    value = textOutput("box_homicidio"),
                    showcase = bsicons::bs_icon("exclamation-triangle-fill"),
                    theme = "danger"
                ),
                value_box(
                    title = "IDH Médio",
                    value = textOutput("box_idh"),
                    showcase = bsicons::bs_icon("graph-up"),
                    theme = "success"
                ),
                value_box(
                    title = "Taxa de Desemprego",
                    value = textOutput("box_desemprego"),
                    showcase = bsicons::bs_icon("briefcase"),
                    theme = "warning"
                ),
                value_box(
                    title = "Renda Média",
                    value = textOutput("box_renda"),
                    showcase = bsicons::bs_icon("currency-dollar"),
                    theme = "primary"
                )
            ),
            layout_columns(
                col_widths = c(6, 6),
                card(
                    card_header("Homicídios por Estado"),
                    plotlyOutput("plot_homicidio", height = "350px")
                ),
                card(
                    card_header("Relação IDH x Homicídios"),
                    plotlyOutput("plot_scatter", height = "350px")
                )
            )
        )
    ),

    # ----- ABA 2: EVOLUÇÃO TEMPORAL -----
    nav_panel(
        title = "📈 Evolução Temporal",
        layout_sidebar(
            sidebar = sidebar(
                title = "Configurações",
                width = 280,
                selectInput(
                    "indicador",
                    "Indicador:",
                    choices = c(
                        "Taxa de Homicídios" = "taxa_homicidio",
                        "IDH" = "idh",
                        "Desemprego (%)" = "desemprego",
                        "Renda Média (R$)" = "renda_media",
                        "Pobreza (%)" = "pobreza"
                    )
                ),
                selectizeInput(
                    "estados_selecionados",
                    "Estados (máx. 5):",
                    choices = setNames(estados, nomes_estados),
                    selected = c("SP", "RJ", "BA", "CE", "RS"),
                    multiple = TRUE,
                    options = list(maxItems = 5)
                )
            ),
            card(
                card_header("Evolução ao Longo do Tempo"),
                plotlyOutput("plot_evolucao", height = "450px")
            )
        )
    ),

    # ----- ABA 3: TABELA DE DADOS -----
    nav_panel(
        title = "📋 Dados",
        card(
            card_header("Tabela de Dados Completa"),
            DTOutput("tabela_dados")
        )
    ),

    # ----- ABA 4: SOBRE -----
    nav_panel(
        title = "ℹ️ Sobre",
        card(
            card_header("Sobre este Dashboard"),
            card_body(
                tags$h4("🎓 Dashboard de Indicadores Sociais Brasileiros"),
                tags$p(
                    "Este dashboard foi criado como demonstração do poder do R para análise ",
                    "de dados sociológicos. Ele mostra como é possível criar interfaces ",
                    "interativas e profissionais com poucas linhas de código."
                ),
                tags$hr(),
                tags$h5("📚 O que você aprende com este exemplo:"),
                tags$ul(
                    tags$li(tags$strong("Shiny"), " - Framework para criação de aplicações web interativas"),
                    tags$li(tags$strong("bslib"), " - Design moderno com Bootstrap 5"),
                    tags$li(tags$strong("plotly"), " - Gráficos interativos com hover e zoom"),
                    tags$li(tags$strong("DT"), " - Tabelas interativas com busca e ordenação"),
                    tags$li(tags$strong("dplyr"), " - Manipulação eficiente de dados")
                ),
                tags$hr(),
                tags$h5("🚀 Próximos passos:"),
                tags$p(
                    "Com as habilidades do curso, você poderá criar dashboards similares ",
                    "para suas próprias pesquisas, usando dados reais de fontes como o IBGE, ",
                    "IPEA, Atlas da Violência, e muito mais!"
                ),
                tags$hr(),
                tags$p(
                    class = "text-muted",
                    "Desenvolvido para o Curso de R para Sociologia | 2024"
                )
            )
        )
    )
)

# =============================================================================
# SERVER - LÓGICA DO SERVIDOR
# =============================================================================

server <- function(input, output, session) {
    # Dados filtrados reativos
    dados_filtrados <- reactive({
        df <- dados %>% filter(ano == input$ano_geral)
        if (input$regiao != "Todas") {
            df <- df %>% filter(regiao == input$regiao)
        }
        df
    })

    # ----- VALUE BOXES -----
    output$box_homicidio <- renderText({
        paste0(round(mean(dados_filtrados()$taxa_homicidio), 1), " por 100 mil")
    })

    output$box_idh <- renderText({
        round(mean(dados_filtrados()$idh), 3)
    })

    output$box_desemprego <- renderText({
        paste0(round(mean(dados_filtrados()$desemprego), 1), "%")
    })

    output$box_renda <- renderText({
        paste0("R$ ", format(round(mean(dados_filtrados()$renda_media)), big.mark = "."))
    })

    # ----- GRÁFICO DE BARRAS -----
    output$plot_homicidio <- renderPlotly({
        p <- dados_filtrados() %>%
            arrange(desc(taxa_homicidio)) %>%
            head(10) %>%
            ggplot(aes(x = reorder(sigla, taxa_homicidio), y = taxa_homicidio, fill = regiao)) +
            geom_col() +
            coord_flip() +
            scale_fill_brewer(palette = "Set2") +
            labs(x = NULL, y = "Taxa por 100 mil", fill = "Região") +
            theme_minimal() +
            theme(legend.position = "bottom")

        ggplotly(p) %>% layout(legend = list(orientation = "h", y = -0.2))
    })

    # ----- SCATTER PLOT -----
    output$plot_scatter <- renderPlotly({
        p <- dados_filtrados() %>%
            ggplot(aes(x = idh, y = taxa_homicidio, color = regiao, text = nome)) +
            geom_point(size = 3, alpha = 0.7) +
            geom_smooth(method = "lm", se = FALSE, color = "gray40", linetype = "dashed") +
            scale_color_brewer(palette = "Set2") +
            labs(x = "IDH", y = "Taxa de Homicídios", color = "Região") +
            theme_minimal()

        ggplotly(p, tooltip = c("text", "x", "y")) %>%
            layout(legend = list(orientation = "h", y = -0.2))
    })

    # ----- GRÁFICO DE EVOLUÇÃO -----
    output$plot_evolucao <- renderPlotly({
        req(input$estados_selecionados)

        indicador <- input$indicador

        p <- dados %>%
            filter(sigla %in% input$estados_selecionados) %>%
            ggplot(aes(x = ano, y = .data[[indicador]], color = nome, group = nome)) +
            geom_line(linewidth = 1.2) +
            geom_point(size = 2) +
            scale_color_brewer(palette = "Set1") +
            labs(x = "Ano", y = names(which(c(
                "taxa_homicidio" = "Taxa de Homicídios",
                "idh" = "IDH",
                "desemprego" = "Desemprego (%)",
                "renda_media" = "Renda Média (R$)",
                "pobreza" = "Pobreza (%)"
            ) == indicador)), color = "Estado") +
            theme_minimal() +
            theme(legend.position = "right")

        ggplotly(p)
    })

    # ----- TABELA DE DADOS -----
    output$tabela_dados <- renderDT({
        dados %>%
            select(ano, sigla, nome, regiao, taxa_homicidio, idh, desemprego, renda_media, pobreza) %>%
            mutate(
                taxa_homicidio = round(taxa_homicidio, 1),
                idh = round(idh, 3),
                desemprego = round(desemprego, 1),
                renda_media = round(renda_media, 0),
                pobreza = round(pobreza, 1)
            ) %>%
            rename(
                Ano = ano,
                UF = sigla,
                Estado = nome,
                `Região` = regiao,
                `Homicídios (por 100k)` = taxa_homicidio,
                IDH = idh,
                `Desemprego (%)` = desemprego,
                `Renda (R$)` = renda_media,
                `Pobreza (%)` = pobreza
            ) %>%
            datatable(
                filter = "top",
                options = list(
                    pageLength = 15,
                    language = list(url = "//cdn.datatables.net/plug-ins/1.10.11/i18n/Portuguese-Brasil.json")
                )
            )
    })
}

# =============================================================================
# EXECUTAR APLICAÇÃO
# =============================================================================

shinyApp(ui = ui, server = server)
