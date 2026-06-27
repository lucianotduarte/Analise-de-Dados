# ============================================================
# 29_dashboard_plausibilidade_shiny.R
# RGPH4 - Protótipo de dashboard Shiny para plausibilidade
# ============================================================
# Objetivo:
# - Criar um painel interativo em R Shiny para consulta dos alertas de
#   plausibilidade preparados no script 28;
# - Ler o pacote RDS gerado em:
#     output_plausibilidade_rgph4/dashboard/insumos_dashboard_plausibilidade_<id_execucao>.rds
# - Permitir filtros por região, setor, DR, agente, tablet, módulo, tipo de
#   alerta, regra e gravidade;
# - Disponibilizar abas para visão geral, alertas detalhados, território,
#   agentes/tablets, regras, pauta diária e casos prioritários.
#
# Este script é um protótipo funcional de dashboard. Ele não cria novas regras
# de validação nem altera os alertas já produzidos.
#
# Deve ser executado depois de:
#   20_configuracao_plausibilidade.R
#   21_preparar_base_validos_plausibilidade.R
#   22_criar_variaveis_derivadas_plausibilidade.R
#   22b_criar_indicador_idade_presumida.R
#   23_analisar_nao_declarados_elegiveis.R
#   24_detectar_atipicos_univariados.R
#   24b_regras_univariadas_documento.R
#   25_detectar_combinacoes_estranhas.R
#   25b_detectar_combinacoes_estranhas_parte2.R
#   26_analisar_concentracao_alertas_plausibilidade.R
#   27_gerar_relatorio_diario_plausibilidade.R
#   28_preparar_insumos_dashboard_plausibilidade.R
#
# Como executar:
#   source("29_dashboard_plausibilidade_shiny.R")
#
# Alternativamente:
#   shiny::runApp("caminho/para/pasta/do/app")
# ============================================================


# ------------------------------------------------------------
# 1. Pacotes necessários
# ------------------------------------------------------------

pacotes_necessarios <- c("shiny", "dplyr", "DT", "ggplot2", "stringr")
pacotes_ausentes <- pacotes_necessarios[!sapply(pacotes_necessarios, requireNamespace, quietly = TRUE)]

if (length(pacotes_ausentes) > 0) {
  stop(
    paste0(
      "Pacotes necessários não instalados: ",
      paste(pacotes_ausentes, collapse = ", "),
      ". Instale antes de executar o dashboard."
    )
  )
}

library(shiny)
library(dplyr)
library(DT)
library(ggplot2)
library(stringr)

options(shiny.maxRequestSize = 200 * 1024^2)


# ------------------------------------------------------------
# 2. Configuração e localização do pacote de insumos
# ------------------------------------------------------------

if (!exists("id_execucao_plausibilidade")) {
  id_execucao_plausibilidade <- NA_character_
}

if (!exists("pasta_dashboard_plausibilidade")) {
  if (exists("pasta_saida_plausibilidade")) {
    pasta_dashboard_plausibilidade <- file.path(pasta_saida_plausibilidade, "dashboard")
  } else if (exists("pasta_output_plausibilidade")) {
    pasta_dashboard_plausibilidade <- file.path(pasta_output_plausibilidade, "dashboard")
  } else {
    pasta_dashboard_plausibilidade <- file.path(getwd(), "output_plausibilidade_rgph4", "dashboard")
  }
}

obter_pacote_dashboard <- function(pasta, id_execucao = NA_character_) {
  
  if (!dir.exists(pasta)) {
    stop(paste0("Pasta do dashboard não encontrada: ", pasta))
  }
  
  if (!is.na(id_execucao) && nzchar(id_execucao)) {
    arquivo_esperado <- file.path(
      pasta,
      paste0("insumos_dashboard_plausibilidade_", id_execucao, ".rds")
    )
    
    if (file.exists(arquivo_esperado)) {
      return(arquivo_esperado)
    }
  }
  
  arquivos <- list.files(
    path = pasta,
    pattern = "^insumos_dashboard_plausibilidade_.*\\.rds$",
    full.names = TRUE
  )
  
  if (length(arquivos) == 0) {
    stop(
      paste0(
        "Nenhum pacote de insumos encontrado em ", pasta,
        ". Execute antes o script 28_preparar_insumos_dashboard_plausibilidade.R."
      )
    )
  }
  
  arquivos[which.max(file.info(arquivos)$mtime)]
}

arquivo_pacote_dashboard <- obter_pacote_dashboard(
  pasta_dashboard_plausibilidade,
  id_execucao_plausibilidade
)

insumos_dashboard <- readRDS(arquivo_pacote_dashboard)


# ------------------------------------------------------------
# 3. Funções auxiliares do dashboard
# ------------------------------------------------------------

campo_vazio_dashboard <- function(x) {
  is.na(x) | trimws(as.character(x)) == ""
}

pegar_tabela <- function(lista, nome) {
  if (!nome %in% names(lista)) return(data.frame())
  df <- lista[[nome]]
  if (is.null(df)) return(data.frame())
  as.data.frame(df, stringsAsFactors = FALSE)
}

valor_seguro <- function(x, padrao = "") {
  if (length(x) == 0 || is.null(x) || is.na(x)) return(padrao)
  as.character(x)
}

coluna_ou_na <- function(df, coluna) {
  if (is.null(df) || nrow(df) == 0) return(character(0))
  if (coluna %in% names(df)) return(as.character(df[[coluna]]))
  rep(NA_character_, nrow(df))
}

valores_filtro <- function(df, coluna) {
  if (!(coluna %in% names(df))) return(character(0))
  valores <- sort(unique(as.character(df[[coluna]])))
  valores <- valores[!is.na(valores) & trimws(valores) != ""]
  valores
}

filtrar_in <- function(df, coluna, valores) {
  if (is.null(df) || nrow(df) == 0) return(df)
  if (!(coluna %in% names(df))) return(df)
  if (is.null(valores) || length(valores) == 0 || "Todos" %in% valores) return(df)
  df[df[[coluna]] %in% valores, , drop = FALSE]
}

criar_kpi <- function(titulo, valor, subtitulo = NULL, classe = "kpi") {
  div(
    class = classe,
    div(class = "kpi_valor", valor),
    div(class = "kpi_titulo", titulo),
    if (!is.null(subtitulo)) div(class = "kpi_subtitulo", subtitulo)
  )
}

grafico_barras <- function(df, eixo_x, valor_y = "alertas", titulo = "") {
  
  if (is.null(df) || nrow(df) == 0 || !(eixo_x %in% names(df)) || !(valor_y %in% names(df))) {
    return(ggplot() + theme_void() + labs(title = "Sem dados para exibir"))
  }
  
  df_plot <- df %>%
    mutate(
      .eixo = as.character(.data[[eixo_x]]),
      .valor = suppressWarnings(as.numeric(.data[[valor_y]]))
    ) %>%
    filter(!is.na(.valor)) %>%
    arrange(desc(.valor)) %>%
    head(20)
  
  if (nrow(df_plot) == 0) {
    return(ggplot() + theme_void() + labs(title = "Sem dados para exibir"))
  }
  
  ggplot(df_plot, aes(x = reorder(.eixo, .valor), y = .valor)) +
    geom_col() +
    coord_flip() +
    labs(x = NULL, y = valor_y, title = titulo) +
    theme_minimal(base_size = 12)
}

formatar_tabela <- function(df, page_length = 15) {
  DT::datatable(
    df,
    rownames = FALSE,
    filter = "top",
    extensions = c("Buttons"),
    options = list(
      pageLength = page_length,
      scrollX = TRUE,
      dom = "Bfrtip",
      buttons = c("copy", "csv", "excel")
    )
  )
}


# ------------------------------------------------------------
# 4. Carregar tabelas do pacote
# ------------------------------------------------------------

metricas <- pegar_tabela(insumos_dashboard, "metricas")
sumario_executivo <- pegar_tabela(insumos_dashboard, "sumario_executivo")
pauta_diaria <- pegar_tabela(insumos_dashboard, "pauta_diaria")
alertas <- pegar_tabela(insumos_dashboard, "alertas")
casos_prioritarios <- pegar_tabela(insumos_dashboard, "casos_prioritarios")
resumo_origem <- pegar_tabela(insumos_dashboard, "resumo_origem")
resumo_tipo <- pegar_tabela(insumos_dashboard, "resumo_tipo")
resumo_modulo <- pegar_tabela(insumos_dashboard, "resumo_modulo")
resumo_regra <- pegar_tabela(insumos_dashboard, "resumo_regra")
resumo_regiao <- pegar_tabela(insumos_dashboard, "resumo_regiao")
resumo_setor <- pegar_tabela(insumos_dashboard, "resumo_setor")
resumo_dr <- pegar_tabela(insumos_dashboard, "resumo_dr")
resumo_dr_modulo <- pegar_tabela(insumos_dashboard, "resumo_dr_modulo")
resumo_agente <- pegar_tabela(insumos_dashboard, "resumo_agente")
resumo_agente_modulo <- pegar_tabela(insumos_dashboard, "resumo_agente_modulo")
resumo_tablet <- pegar_tabela(insumos_dashboard, "resumo_tablet")
resumo_versao_app <- pegar_tabela(insumos_dashboard, "resumo_versao_app")
resumo_versao_xml <- pegar_tabela(insumos_dashboard, "resumo_versao_xml")
arquivos_entrada <- pegar_tabela(insumos_dashboard, "arquivos_entrada")

metadata <- if ("metadata" %in% names(insumos_dashboard)) insumos_dashboard$metadata else list()

id_execucao_dash <- valor_seguro(metadata$id_execucao, id_execucao_plausibilidade)
data_preparacao_dash <- valor_seguro(metadata$data_preparacao, as.character(Sys.time()))

# Métricas principais.
get_metrica <- function(nome, padrao = 0) {
  if (is.null(metricas) || nrow(metricas) == 0) return(padrao)
  if (!all(c("indicador", "valor") %in% names(metricas))) return(padrao)
  valor <- metricas$valor[metricas$indicador == nome]
  if (length(valor) == 0) return(padrao)
  valor[1]
}


# ------------------------------------------------------------
# 5. UI do dashboard
# ------------------------------------------------------------

ui <- fluidPage(
  tags$head(
    tags$style(HTML("
      body { background-color: #f5f7fb; color: #1f2933; }
      .titulo-principal { color: #12355b; font-weight: 700; margin-bottom: 2px; }
      .subtitulo { color: #52606d; margin-bottom: 20px; }
      .kpi-grid { display: grid; grid-template-columns: repeat(auto-fit, minmax(170px, 1fr)); gap: 12px; margin-bottom: 18px; }
      .kpi { background: white; border-radius: 10px; padding: 14px; box-shadow: 0 1px 5px rgba(0,0,0,0.08); border-left: 6px solid #486581; }
      .kpi.alerta { border-left-color: #f39c12; }
      .kpi.problema { border-left-color: #c0392b; }
      .kpi.operacional { border-left-color: #2f80ed; }
      .kpi.ok { border-left-color: #27ae60; }
      .kpi_valor { font-size: 26px; font-weight: bold; }
      .kpi_titulo { color: #52606d; font-size: 13px; }
      .kpi_subtitulo { color: #829ab1; font-size: 11px; margin-top: 3px; }
      .painel { background: white; border-radius: 10px; padding: 14px; box-shadow: 0 1px 5px rgba(0,0,0,0.06); margin-bottom: 16px; }
      .nota { background: #fff7e6; border-left: 5px solid #f39c12; padding: 12px 14px; margin: 14px 0; border-radius: 8px; }
      .sidebar { background: white; border-radius: 10px; padding: 12px; box-shadow: 0 1px 5px rgba(0,0,0,0.06); }
      .nav-tabs > li > a { color: #12355b; }
    "))
  ),
  
  titlePanel(
    div(
      h2("Dashboard de Plausibilidade - RGPH4", class = "titulo-principal"),
      div(
        paste0("Execução: ", id_execucao_dash, " | Preparação: ", data_preparacao_dash),
        class = "subtitulo"
      )
    )
  ),
  
  sidebarLayout(
    sidebarPanel(
      class = "sidebar",
      h4("Filtros dos alertas"),
      selectizeInput(
        "filtro_regiao",
        "Região",
        choices = c("Todos", valores_filtro(alertas, "COD_REGIAO")),
        selected = "Todos",
        multiple = TRUE
      ),
      selectizeInput(
        "filtro_setor",
        "Setor",
        choices = c("Todos", valores_filtro(alertas, "COD_SETOR")),
        selected = "Todos",
        multiple = TRUE
      ),
      selectizeInput(
        "filtro_dr",
        "DR",
        choices = c("Todos", valores_filtro(alertas, "COD_DR")),
        selected = "Todos",
        multiple = TRUE
      ),
      selectizeInput(
        "filtro_agente",
        "Agente",
        choices = c("Todos", valores_filtro(alertas, "agente")),
        selected = "Todos",
        multiple = TRUE
      ),
      selectizeInput(
        "filtro_tablet",
        "Tablet",
        choices = c("Todos", valores_filtro(alertas, "tablet")),
        selected = "Todos",
        multiple = TRUE
      ),
      selectizeInput(
        "filtro_modulo",
        "Módulo",
        choices = c("Todos", valores_filtro(alertas, "modulo")),
        selected = "Todos",
        multiple = TRUE
      ),
      selectizeInput(
        "filtro_tipo",
        "Tipo de alerta",
        choices = c("Todos", valores_filtro(alertas, "tipo_alerta")),
        selected = "Todos",
        multiple = TRUE
      ),
      selectizeInput(
        "filtro_gravidade",
        "Gravidade",
        choices = c("Todos", valores_filtro(alertas, "gravidade_plausibilidade")),
        selected = "Todos",
        multiple = TRUE
      ),
      selectizeInput(
        "filtro_regra",
        "Regra / controle",
        choices = c("Todos", valores_filtro(alertas, "nome_controle")),
        selected = "Todos",
        multiple = TRUE
      ),
      checkboxInput("somente_prioritarios", "Mostrar somente prioritários/críticos", value = FALSE),
      width = 3
    ),
    
    mainPanel(
      width = 9,
      
      div(
        class = "kpi-grid",
        criar_kpi("Alertas totais", get_metrica("total_alertas"), classe = "kpi problema"),
        criar_kpi("Prioritários", get_metrica("total_prioritarios"), classe = "kpi alerta"),
        criar_kpi("Críticos", get_metrica("total_criticos"), classe = "kpi problema"),
        criar_kpi("DRs com alertas", get_metrica("total_drs_com_alertas"), classe = "kpi operacional"),
        criar_kpi("Agentes", get_metrica("total_agentes_com_alertas"), classe = "kpi operacional"),
        criar_kpi("Regras", get_metrica("total_regras_com_alertas"), classe = "kpi operacional")
      ),
      
      tabsetPanel(
        tabPanel(
          "Visão geral",
          br(),
          div(class = "painel", h4("Pauta diária da sala de veille"), DTOutput("tabela_pauta")),
          div(class = "painel", h4("Síntese executiva"), DTOutput("tabela_sumario")),
          fluidRow(
            column(6, div(class = "painel", plotOutput("grafico_modulo", height = "380px"))),
            column(6, div(class = "painel", plotOutput("grafico_regiao", height = "380px")))
          )
        ),
        
        tabPanel(
          "Alertas filtrados",
          br(),
          div(class = "nota", textOutput("texto_total_filtrado")),
          div(class = "painel", DTOutput("tabela_alertas"))
        ),
        
        tabPanel(
          "Casos prioritários",
          br(),
          div(class = "painel", DTOutput("tabela_prioritarios"))
        ),
        
        tabPanel(
          "Território",
          br(),
          fluidRow(
            column(6, div(class = "painel", h4("Regiões"), DTOutput("tabela_regiao"))),
            column(6, div(class = "painel", h4("Setores"), DTOutput("tabela_setor")))
          ),
          div(class = "painel", h4("DRs"), DTOutput("tabela_dr")),
          div(class = "painel", h4("DR x módulo"), DTOutput("tabela_dr_modulo"))
        ),
        
        tabPanel(
          "Operacional",
          br(),
          fluidRow(
            column(6, div(class = "painel", plotOutput("grafico_agente", height = "380px"))),
            column(6, div(class = "painel", plotOutput("grafico_tablet", height = "380px")))
          ),
          div(class = "painel", h4("Agentes"), DTOutput("tabela_agente")),
          div(class = "painel", h4("Agente x módulo"), DTOutput("tabela_agente_modulo")),
          div(class = "painel", h4("Tablets"), DTOutput("tabela_tablet"))
        ),
        
        tabPanel(
          "Regras e módulos",
          br(),
          fluidRow(
            column(6, div(class = "painel", h4("Módulos"), DTOutput("tabela_modulo"))),
            column(6, div(class = "painel", h4("Tipos de alerta"), DTOutput("tabela_tipo")))
          ),
          div(class = "painel", h4("Regras / controles"), DTOutput("tabela_regra")),
          div(class = "painel", h4("Origem dos alertas"), DTOutput("tabela_origem"))
        ),
        
        tabPanel(
          "Versões e arquivos",
          br(),
          fluidRow(
            column(6, div(class = "painel", h4("Versão do app"), DTOutput("tabela_versao_app"))),
            column(6, div(class = "painel", h4("Versão do XML"), DTOutput("tabela_versao_xml")))
          ),
          div(class = "painel", h4("Arquivos de entrada"), DTOutput("tabela_arquivos")),
          div(class = "painel", verbatimTextOutput("info_pacote"))
        )
      )
    )
  )
)


# ------------------------------------------------------------
# 6. Servidor do dashboard
# ------------------------------------------------------------

server <- function(input, output, session) {
  
  alertas_filtrados <- reactive({
    df <- alertas
    
    df <- filtrar_in(df, "COD_REGIAO", input$filtro_regiao)
    df <- filtrar_in(df, "COD_SETOR", input$filtro_setor)
    df <- filtrar_in(df, "COD_DR", input$filtro_dr)
    df <- filtrar_in(df, "agente", input$filtro_agente)
    df <- filtrar_in(df, "tablet", input$filtro_tablet)
    df <- filtrar_in(df, "modulo", input$filtro_modulo)
    df <- filtrar_in(df, "tipo_alerta", input$filtro_tipo)
    df <- filtrar_in(df, "gravidade_plausibilidade", input$filtro_gravidade)
    df <- filtrar_in(df, "nome_controle", input$filtro_regra)
    
    if (isTRUE(input$somente_prioritarios)) {
      if ("alerta_prioritario" %in% names(df)) {
        df <- df[suppressWarnings(as.numeric(df$alerta_prioritario)) == 1, , drop = FALSE]
      } else if ("prioridade_num" %in% names(df)) {
        df <- df[suppressWarnings(as.numeric(df$prioridade_num)) <= 2, , drop = FALSE]
      }
    }
    
    df
  })
  
  output$texto_total_filtrado <- renderText({
    df <- alertas_filtrados()
    total <- nrow(df)
    
    prioritarios <- if ("alerta_prioritario" %in% names(df)) {
      sum(suppressWarnings(as.numeric(df$alerta_prioritario)) == 1, na.rm = TRUE)
    } else if ("prioridade_num" %in% names(df)) {
      sum(suppressWarnings(as.numeric(df$prioridade_num)) <= 2, na.rm = TRUE)
    } else {
      0
    }
    
    criticos <- if ("gravidade_plausibilidade" %in% names(df)) {
      sum(df$gravidade_plausibilidade == "Crítico de plausibilidade", na.rm = TRUE)
    } else {
      0
    }
    
    paste0("Alertas filtrados: ", total, " | Prioritários: ", prioritarios, " | Críticos: ", criticos)
  })
  
  output$tabela_pauta <- renderDT({ formatar_tabela(pauta_diaria, 10) })
  output$tabela_sumario <- renderDT({ formatar_tabela(sumario_executivo, 15) })
  output$tabela_alertas <- renderDT({ formatar_tabela(alertas_filtrados(), 20) })
  output$tabela_prioritarios <- renderDT({ formatar_tabela(casos_prioritarios, 20) })
  
  output$tabela_regiao <- renderDT({ formatar_tabela(resumo_regiao, 15) })
  output$tabela_setor <- renderDT({ formatar_tabela(resumo_setor, 15) })
  output$tabela_dr <- renderDT({ formatar_tabela(resumo_dr, 20) })
  output$tabela_dr_modulo <- renderDT({ formatar_tabela(resumo_dr_modulo, 20) })
  
  output$tabela_agente <- renderDT({ formatar_tabela(resumo_agente, 20) })
  output$tabela_agente_modulo <- renderDT({ formatar_tabela(resumo_agente_modulo, 20) })
  output$tabela_tablet <- renderDT({ formatar_tabela(resumo_tablet, 20) })
  
  output$tabela_modulo <- renderDT({ formatar_tabela(resumo_modulo, 15) })
  output$tabela_tipo <- renderDT({ formatar_tabela(resumo_tipo, 15) })
  output$tabela_regra <- renderDT({ formatar_tabela(resumo_regra, 20) })
  output$tabela_origem <- renderDT({ formatar_tabela(resumo_origem, 15) })
  
  output$tabela_versao_app <- renderDT({ formatar_tabela(resumo_versao_app, 15) })
  output$tabela_versao_xml <- renderDT({ formatar_tabela(resumo_versao_xml, 15) })
  output$tabela_arquivos <- renderDT({ formatar_tabela(arquivos_entrada, 20) })
  
  output$grafico_modulo <- renderPlot({
    grafico_barras(resumo_modulo, "modulo", "alertas", "Top módulos com alertas")
  })
  
  output$grafico_regiao <- renderPlot({
    grafico_barras(resumo_regiao, "COD_REGIAO", "alertas", "Top regiões com alertas")
  })
  
  output$grafico_agente <- renderPlot({
    grafico_barras(resumo_agente, "agente", "alertas", "Top agentes com alertas")
  })
  
  output$grafico_tablet <- renderPlot({
    grafico_barras(resumo_tablet, "tablet", "alertas", "Top tablets com alertas")
  })
  
  output$info_pacote <- renderPrint({
    cat("Arquivo do pacote de insumos:\n")
    cat(arquivo_pacote_dashboard, "\n\n")
    cat("Pasta do dashboard:\n")
    cat(pasta_dashboard_plausibilidade, "\n\n")
    cat("Objetos disponíveis no pacote:\n")
    print(names(insumos_dashboard))
  })
}


# ------------------------------------------------------------
# 7. Executar aplicação
# ------------------------------------------------------------

shinyApp(ui = ui, server = server)
