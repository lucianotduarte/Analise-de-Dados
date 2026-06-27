# ============================================================
# 28_preparar_insumos_dashboard_plausibilidade.R
# RGPH4 - Preparação de insumos para dashboard de plausibilidade
# ============================================================
# Objetivo:
# - Preparar bases consolidadas e padronizadas para uso em dashboard R Shiny,
#   Power BI, relatório interativo ou outra plataforma de monitoramento;
# - Utilizar como fonte principal os produtos dos scripts 26 e 27;
# - Gerar um pacote RDS único com todas as tabelas necessárias ao dashboard;
# - Gerar CSVs padronizados para integração com outras ferramentas;
# - Gerar um HTML simples de conferência dos insumos preparados.
#
# Este script não cria novas regras de plausibilidade.
# Ele organiza as saídas existentes em formato próprio para visualização.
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
# ============================================================


# ------------------------------------------------------------
# 1. Pacotes necessários
# ------------------------------------------------------------

library(dplyr)
library(readr)
library(stringr)


# ------------------------------------------------------------
# 2. Verificações iniciais
# ------------------------------------------------------------

if (!exists("id_execucao_plausibilidade")) {
  stop("Objeto 'id_execucao_plausibilidade' não existe. Execute antes o script 20_configuracao_plausibilidade.R.")
}

if (!exists("data_hora_execucao_plausibilidade")) {
  data_hora_execucao_plausibilidade <- Sys.time()
}

if (!exists("pasta_concentracao_alertas")) {
  if (exists("pasta_saida_plausibilidade")) {
    pasta_concentracao_alertas <- file.path(pasta_saida_plausibilidade, "concentracao_alertas")
  } else if (exists("pasta_output_plausibilidade")) {
    pasta_concentracao_alertas <- file.path(pasta_output_plausibilidade, "concentracao_alertas")
  } else {
    pasta_concentracao_alertas <- file.path(getwd(), "output_plausibilidade_rgph4", "concentracao_alertas")
  }
}

if (!exists("pasta_relatorio_diario")) {
  if (exists("pasta_saida_plausibilidade")) {
    pasta_relatorio_diario <- file.path(pasta_saida_plausibilidade, "relatorio_diario")
  } else if (exists("pasta_output_plausibilidade")) {
    pasta_relatorio_diario <- file.path(pasta_output_plausibilidade, "relatorio_diario")
  } else {
    pasta_relatorio_diario <- file.path(getwd(), "output_plausibilidade_rgph4", "relatorio_diario")
  }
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

if (!dir.exists(pasta_dashboard_plausibilidade)) {
  dir.create(pasta_dashboard_plausibilidade, recursive = TRUE, showWarnings = FALSE)
}

if (!exists("opcoes_plausibilidade")) {
  opcoes_plausibilidade <- list(
    mostrar_mensagens_console = TRUE,
    limite_linhas_listagem_html = 500
  )
}

if (is.null(opcoes_plausibilidade$limite_linhas_listagem_html)) {
  opcoes_plausibilidade$limite_linhas_listagem_html <- 500
}

if (!exists("parametros_dashboard_plausibilidade")) {
  parametros_dashboard_plausibilidade <- list(
    limite_alertas_detalhados_dashboard = 50000,
    limite_casos_prioritarios_dashboard = 10000,
    top_n_rankings_dashboard = 100
  )
}


# ------------------------------------------------------------
# 3. Funções auxiliares
# ------------------------------------------------------------

if (!exists("campo_vazio")) {
  campo_vazio <- function(x) {
    is.na(x) | trimws(as.character(x)) == ""
  }
}

escapar_html_local <- function(x) {
  x <- as.character(x)
  x[is.na(x)] <- ""
  x <- gsub("&", "&amp;", x, fixed = TRUE)
  x <- gsub("<", "&lt;", x, fixed = TRUE)
  x <- gsub(">", "&gt;", x, fixed = TRUE)
  x <- gsub('"', "&quot;", x, fixed = TRUE)
  return(x)
}

gerar_linhas_tabela_html_local <- function(df, colunas, mensagem_vazia = "Nenhum registro encontrado.") {
  
  if (is.null(df) || nrow(df) == 0) {
    return(paste0(
      "<tr><td colspan='", length(colunas), "' class='sem-registros'>",
      mensagem_vazia,
      "</td></tr>"
    ))
  }
  
  colunas_existentes <- colunas[colunas %in% names(df)]
  
  if (length(colunas_existentes) == 0) {
    return(paste0(
      "<tr><td colspan='", length(colunas), "' class='sem-registros'>",
      mensagem_vazia,
      "</td></tr>"
    ))
  }
  
  linhas <- apply(df[, colunas_existentes, drop = FALSE], 1, function(linha) {
    celulas <- paste0("<td>", escapar_html_local(linha), "</td>", collapse = "")
    paste0("<tr>", celulas, "</tr>")
  })
  
  paste(linhas, collapse = "\n")
}

criar_nome_arquivo_local <- function(pasta, prefixo, extensao = "csv") {
  file.path(pasta, paste0(prefixo, "_", id_execucao_plausibilidade, ".", extensao))
}

salvar_csv_seguro_local <- function(df, arquivo) {
  if (!dir.exists(dirname(arquivo))) {
    dir.create(dirname(arquivo), recursive = TRUE, showWarnings = FALSE)
  }
  readr::write_csv2(df, arquivo)
  return(arquivo)
}

salvar_rds_seguro_local <- function(objeto, arquivo) {
  if (!dir.exists(dirname(arquivo))) {
    dir.create(dirname(arquivo), recursive = TRUE, showWarnings = FALSE)
  }
  saveRDS(objeto, arquivo)
  return(arquivo)
}

arquivo_ou_mais_recente <- function(pasta, nome_esperado, padrao_alternativo) {
  arquivo <- file.path(pasta, nome_esperado)
  
  if (file.exists(arquivo)) {
    return(arquivo)
  }
  
  arquivos <- list.files(pasta, pattern = padrao_alternativo, full.names = TRUE)
  
  if (length(arquivos) == 0) {
    return(NA_character_)
  }
  
  arquivos[which.max(file.info(arquivos)$mtime)]
}

ler_csv_ou_vazio <- function(arquivo) {
  if (is.na(arquivo) || !file.exists(arquivo)) {
    return(data.frame(stringsAsFactors = FALSE))
  }
  as.data.frame(readr::read_csv(arquivo, show_col_types = FALSE), stringsAsFactors = FALSE)
}

padronizar_num <- function(x) {
  suppressWarnings(as.numeric(x))
}

limitar_linhas <- function(df, limite) {
  if (is.null(df) || nrow(df) == 0) return(data.frame(stringsAsFactors = FALSE))
  head(df, limite)
}

adicionar_metadata_execucao <- function(df) {
  if (is.null(df) || nrow(df) == 0) return(df)
  df$id_execucao_dashboard <- id_execucao_plausibilidade
  df$data_preparacao_dashboard <- as.character(data_hora_execucao_plausibilidade)
  df
}

if (!exists("estilo_html_plausibilidade")) {
  estilo_html_plausibilidade <- "
  <style>
    body { font-family: Arial, Helvetica, sans-serif; margin: 28px; background: #f5f7fb; color: #1f2933; }
    h1 { color: #12355b; margin-bottom: 4px; }
    h2 { color: #12355b; margin-top: 28px; border-bottom: 2px solid #d9e2ec; padding-bottom: 6px; }
    .subtitulo { color: #52606d; margin-top: 0; }
    .cards { display: grid; grid-template-columns: repeat(auto-fit, minmax(180px, 1fr)); gap: 14px; margin: 22px 0; }
    .card { background: white; border-radius: 10px; padding: 16px; box-shadow: 0 1px 5px rgba(0,0,0,0.08); border-left: 6px solid #486581; }
    .card.problema { border-left-color: #c0392b; }
    .card.alerta { border-left-color: #f39c12; }
    .card.operacional { border-left-color: #2f80ed; }
    .card.ok { border-left-color: #27ae60; }
    .numero { font-size: 26px; font-weight: bold; margin-bottom: 4px; }
    .rotulo { color: #52606d; font-size: 13px; }
    .nota { background: #fff7e6; border-left: 5px solid #f39c12; padding: 12px 14px; margin: 18px 0; border-radius: 8px; }
    table { border-collapse: collapse; width: 100%; background: white; margin-top: 10px; box-shadow: 0 1px 4px rgba(0,0,0,0.05); }
    th, td { border: 1px solid #d9e2ec; padding: 7px 8px; font-size: 12px; vertical-align: top; }
    th { background: #12355b; color: white; text-align: left; }
    tr:nth-child(even) td { background: #f8fafc; }
    .sem-registros { text-align: center; color: #52606d; font-style: italic; }
    .rodape { margin-top: 28px; color: #52606d; font-size: 12px; }
  </style>"
}


# ------------------------------------------------------------
# 4. Localizar arquivos de entrada
# ------------------------------------------------------------

arquivo_alertas_consolidados <- arquivo_ou_mais_recente(
  pasta_concentracao_alertas,
  paste0("alertas_plausibilidade_consolidados_", id_execucao_plausibilidade, ".csv"),
  "^alertas_plausibilidade_consolidados_.*\\.csv$"
)

arquivo_casos_prioritarios <- arquivo_ou_mais_recente(
  pasta_concentracao_alertas,
  paste0("casos_prioritarios_sala_veille_", id_execucao_plausibilidade, ".csv"),
  "^casos_prioritarios_sala_veille_.*\\.csv$"
)

arquivo_resumo_origem <- arquivo_ou_mais_recente(
  pasta_concentracao_alertas,
  paste0("resumo_alertas_por_origem_", id_execucao_plausibilidade, ".csv"),
  "^resumo_alertas_por_origem_.*\\.csv$"
)

arquivo_resumo_tipo <- arquivo_ou_mais_recente(
  pasta_concentracao_alertas,
  paste0("resumo_alertas_por_tipo_", id_execucao_plausibilidade, ".csv"),
  "^resumo_alertas_por_tipo_.*\\.csv$"
)

arquivo_resumo_modulo <- arquivo_ou_mais_recente(
  pasta_concentracao_alertas,
  paste0("resumo_alertas_por_modulo_", id_execucao_plausibilidade, ".csv"),
  "^resumo_alertas_por_modulo_.*\\.csv$"
)

arquivo_resumo_regra <- arquivo_ou_mais_recente(
  pasta_concentracao_alertas,
  paste0("resumo_alertas_por_regra_", id_execucao_plausibilidade, ".csv"),
  "^resumo_alertas_por_regra_.*\\.csv$"
)

arquivo_resumo_regiao <- arquivo_ou_mais_recente(
  pasta_concentracao_alertas,
  paste0("resumo_alertas_por_regiao_", id_execucao_plausibilidade, ".csv"),
  "^resumo_alertas_por_regiao_.*\\.csv$"
)

arquivo_resumo_setor <- arquivo_ou_mais_recente(
  pasta_concentracao_alertas,
  paste0("resumo_alertas_por_setor_", id_execucao_plausibilidade, ".csv"),
  "^resumo_alertas_por_setor_.*\\.csv$"
)

arquivo_resumo_dr <- arquivo_ou_mais_recente(
  pasta_concentracao_alertas,
  paste0("resumo_alertas_por_dr_", id_execucao_plausibilidade, ".csv"),
  "^resumo_alertas_por_dr_.*\\.csv$"
)

arquivo_resumo_dr_modulo <- arquivo_ou_mais_recente(
  pasta_concentracao_alertas,
  paste0("resumo_alertas_por_dr_modulo_", id_execucao_plausibilidade, ".csv"),
  "^resumo_alertas_por_dr_modulo_.*\\.csv$"
)

arquivo_resumo_agente <- arquivo_ou_mais_recente(
  pasta_concentracao_alertas,
  paste0("resumo_alertas_por_agente_", id_execucao_plausibilidade, ".csv"),
  "^resumo_alertas_por_agente_.*\\.csv$"
)

arquivo_resumo_agente_modulo <- arquivo_ou_mais_recente(
  pasta_concentracao_alertas,
  paste0("resumo_alertas_por_agente_modulo_", id_execucao_plausibilidade, ".csv"),
  "^resumo_alertas_por_agente_modulo_.*\\.csv$"
)

arquivo_resumo_tablet <- arquivo_ou_mais_recente(
  pasta_concentracao_alertas,
  paste0("resumo_alertas_por_tablet_", id_execucao_plausibilidade, ".csv"),
  "^resumo_alertas_por_tablet_.*\\.csv$"
)

arquivo_resumo_versao_app <- arquivo_ou_mais_recente(
  pasta_concentracao_alertas,
  paste0("resumo_alertas_por_versao_app_", id_execucao_plausibilidade, ".csv"),
  "^resumo_alertas_por_versao_app_.*\\.csv$"
)

arquivo_resumo_versao_xml <- arquivo_ou_mais_recente(
  pasta_concentracao_alertas,
  paste0("resumo_alertas_por_versao_xml_", id_execucao_plausibilidade, ".csv"),
  "^resumo_alertas_por_versao_xml_.*\\.csv$"
)

arquivo_sumario_executivo <- arquivo_ou_mais_recente(
  pasta_relatorio_diario,
  paste0("sumario_executivo_plausibilidade_", id_execucao_plausibilidade, ".csv"),
  "^sumario_executivo_plausibilidade_.*\\.csv$"
)

arquivo_pauta_diaria <- arquivo_ou_mais_recente(
  pasta_relatorio_diario,
  paste0("pauta_diaria_sala_veille_", id_execucao_plausibilidade, ".csv"),
  "^pauta_diaria_sala_veille_.*\\.csv$"
)


# ------------------------------------------------------------
# 5. Carregar tabelas
# ------------------------------------------------------------

alertas_consolidados <- ler_csv_ou_vazio(arquivo_alertas_consolidados)
casos_prioritarios <- ler_csv_ou_vazio(arquivo_casos_prioritarios)
resumo_origem <- ler_csv_ou_vazio(arquivo_resumo_origem)
resumo_tipo <- ler_csv_ou_vazio(arquivo_resumo_tipo)
resumo_modulo <- ler_csv_ou_vazio(arquivo_resumo_modulo)
resumo_regra <- ler_csv_ou_vazio(arquivo_resumo_regra)
resumo_regiao <- ler_csv_ou_vazio(arquivo_resumo_regiao)
resumo_setor <- ler_csv_ou_vazio(arquivo_resumo_setor)
resumo_dr <- ler_csv_ou_vazio(arquivo_resumo_dr)
resumo_dr_modulo <- ler_csv_ou_vazio(arquivo_resumo_dr_modulo)
resumo_agente <- ler_csv_ou_vazio(arquivo_resumo_agente)
resumo_agente_modulo <- ler_csv_ou_vazio(arquivo_resumo_agente_modulo)
resumo_tablet <- ler_csv_ou_vazio(arquivo_resumo_tablet)
resumo_versao_app <- ler_csv_ou_vazio(arquivo_resumo_versao_app)
resumo_versao_xml <- ler_csv_ou_vazio(arquivo_resumo_versao_xml)
sumario_executivo <- ler_csv_ou_vazio(arquivo_sumario_executivo)
pauta_diaria <- ler_csv_ou_vazio(arquivo_pauta_diaria)


# ------------------------------------------------------------
# 6. Preparar tabelas finais para dashboard
# ------------------------------------------------------------

# A tabela detalhada pode ser muito grande. Para dashboard, mantém-se um limite
# configurável, preservando prioridade, críticos e ordenação já definida.
if (nrow(alertas_consolidados) > 0) {
  if ("prioridade_num" %in% names(alertas_consolidados)) {
    alertas_consolidados <- alertas_consolidados %>%
      arrange(padronizar_num(prioridade_num), COD_REGIAO, COD_SETOR, COD_DR, modulo, nome_controle)
  }
}

alertas_dashboard <- limitar_linhas(
  alertas_consolidados,
  parametros_dashboard_plausibilidade$limite_alertas_detalhados_dashboard
)

casos_prioritarios_dashboard <- limitar_linhas(
  casos_prioritarios,
  parametros_dashboard_plausibilidade$limite_casos_prioritarios_dashboard
)

resumo_origem_dashboard <- limitar_linhas(resumo_origem, parametros_dashboard_plausibilidade$top_n_rankings_dashboard)
resumo_tipo_dashboard <- limitar_linhas(resumo_tipo, parametros_dashboard_plausibilidade$top_n_rankings_dashboard)
resumo_modulo_dashboard <- limitar_linhas(resumo_modulo, parametros_dashboard_plausibilidade$top_n_rankings_dashboard)
resumo_regra_dashboard <- limitar_linhas(resumo_regra, parametros_dashboard_plausibilidade$top_n_rankings_dashboard)
resumo_regiao_dashboard <- limitar_linhas(resumo_regiao, parametros_dashboard_plausibilidade$top_n_rankings_dashboard)
resumo_setor_dashboard <- limitar_linhas(resumo_setor, parametros_dashboard_plausibilidade$top_n_rankings_dashboard)
resumo_dr_dashboard <- limitar_linhas(resumo_dr, parametros_dashboard_plausibilidade$top_n_rankings_dashboard)
resumo_dr_modulo_dashboard <- limitar_linhas(resumo_dr_modulo, parametros_dashboard_plausibilidade$top_n_rankings_dashboard)
resumo_agente_dashboard <- limitar_linhas(resumo_agente, parametros_dashboard_plausibilidade$top_n_rankings_dashboard)
resumo_agente_modulo_dashboard <- limitar_linhas(resumo_agente_modulo, parametros_dashboard_plausibilidade$top_n_rankings_dashboard)
resumo_tablet_dashboard <- limitar_linhas(resumo_tablet, parametros_dashboard_plausibilidade$top_n_rankings_dashboard)
resumo_versao_app_dashboard <- limitar_linhas(resumo_versao_app, parametros_dashboard_plausibilidade$top_n_rankings_dashboard)
resumo_versao_xml_dashboard <- limitar_linhas(resumo_versao_xml, parametros_dashboard_plausibilidade$top_n_rankings_dashboard)

# Adiciona metadados de execução nas tabelas exportadas para facilitar leitura externa.
alertas_dashboard <- adicionar_metadata_execucao(alertas_dashboard)
casos_prioritarios_dashboard <- adicionar_metadata_execucao(casos_prioritarios_dashboard)
resumo_origem_dashboard <- adicionar_metadata_execucao(resumo_origem_dashboard)
resumo_tipo_dashboard <- adicionar_metadata_execucao(resumo_tipo_dashboard)
resumo_modulo_dashboard <- adicionar_metadata_execucao(resumo_modulo_dashboard)
resumo_regra_dashboard <- adicionar_metadata_execucao(resumo_regra_dashboard)
resumo_regiao_dashboard <- adicionar_metadata_execucao(resumo_regiao_dashboard)
resumo_setor_dashboard <- adicionar_metadata_execucao(resumo_setor_dashboard)
resumo_dr_dashboard <- adicionar_metadata_execucao(resumo_dr_dashboard)
resumo_dr_modulo_dashboard <- adicionar_metadata_execucao(resumo_dr_modulo_dashboard)
resumo_agente_dashboard <- adicionar_metadata_execucao(resumo_agente_dashboard)
resumo_agente_modulo_dashboard <- adicionar_metadata_execucao(resumo_agente_modulo_dashboard)
resumo_tablet_dashboard <- adicionar_metadata_execucao(resumo_tablet_dashboard)
resumo_versao_app_dashboard <- adicionar_metadata_execucao(resumo_versao_app_dashboard)
resumo_versao_xml_dashboard <- adicionar_metadata_execucao(resumo_versao_xml_dashboard)
sumario_executivo <- adicionar_metadata_execucao(sumario_executivo)
pauta_diaria <- adicionar_metadata_execucao(pauta_diaria)


# ------------------------------------------------------------
# 7. Métricas de controle para o dashboard
# ------------------------------------------------------------

total_alertas <- nrow(alertas_consolidados)

total_prioritarios <- if ("alerta_prioritario" %in% names(alertas_consolidados)) {
  sum(padronizar_num(alertas_consolidados$alerta_prioritario) == 1, na.rm = TRUE)
} else if ("prioridade_num" %in% names(alertas_consolidados)) {
  sum(padronizar_num(alertas_consolidados$prioridade_num) <= 2, na.rm = TRUE)
} else {
  0
}

total_criticos <- if ("gravidade_plausibilidade" %in% names(alertas_consolidados)) {
  sum(alertas_consolidados$gravidade_plausibilidade == "Crítico de plausibilidade", na.rm = TRUE)
} else {
  0
}

total_atencao <- if ("gravidade_plausibilidade" %in% names(alertas_consolidados)) {
  sum(alertas_consolidados$gravidade_plausibilidade == "Atenção", na.rm = TRUE)
} else {
  0
}

total_drs <- if ("COD_DR" %in% names(alertas_consolidados)) {
  length(unique(alertas_consolidados$COD_DR[!campo_vazio(alertas_consolidados$COD_DR) & alertas_consolidados$COD_DR != "NAO_IDENTIFICADO"]))
} else {
  0
}

total_agentes <- if ("agente" %in% names(alertas_consolidados)) {
  length(unique(alertas_consolidados$agente[!campo_vazio(alertas_consolidados$agente) & alertas_consolidados$agente != "NAO_IDENTIFICADO"]))
} else {
  0
}

total_tablets <- if ("tablet" %in% names(alertas_consolidados)) {
  length(unique(alertas_consolidados$tablet[!campo_vazio(alertas_consolidados$tablet) & alertas_consolidados$tablet != "NAO_IDENTIFICADO"]))
} else {
  0
}

total_regras <- if ("nome_controle" %in% names(alertas_consolidados)) {
  length(unique(alertas_consolidados$nome_controle[!campo_vazio(alertas_consolidados$nome_controle) & alertas_consolidados$nome_controle != "NAO_IDENTIFICADO"]))
} else {
  0
}

total_modulos <- if ("modulo" %in% names(alertas_consolidados)) {
  length(unique(alertas_consolidados$modulo[!campo_vazio(alertas_consolidados$modulo) & alertas_consolidados$modulo != "NAO_IDENTIFICADO"]))
} else {
  0
}

metricas_dashboard <- data.frame(
  indicador = c(
    "total_alertas",
    "total_prioritarios",
    "total_criticos",
    "total_atencao",
    "total_drs_com_alertas",
    "total_agentes_com_alertas",
    "total_tablets_com_alertas",
    "total_regras_com_alertas",
    "total_modulos_com_alertas",
    "linhas_alertas_dashboard",
    "linhas_casos_prioritarios_dashboard"
  ),
  valor = c(
    total_alertas,
    total_prioritarios,
    total_criticos,
    total_atencao,
    total_drs,
    total_agentes,
    total_tablets,
    total_regras,
    total_modulos,
    nrow(alertas_dashboard),
    nrow(casos_prioritarios_dashboard)
  ),
  id_execucao_dashboard = id_execucao_plausibilidade,
  data_preparacao_dashboard = as.character(data_hora_execucao_plausibilidade),
  stringsAsFactors = FALSE
)

arquivos_entrada_dashboard <- data.frame(
  produto = c(
    "alertas_consolidados",
    "casos_prioritarios",
    "resumo_origem",
    "resumo_tipo",
    "resumo_modulo",
    "resumo_regra",
    "resumo_regiao",
    "resumo_setor",
    "resumo_dr",
    "resumo_dr_modulo",
    "resumo_agente",
    "resumo_agente_modulo",
    "resumo_tablet",
    "resumo_versao_app",
    "resumo_versao_xml",
    "sumario_executivo",
    "pauta_diaria"
  ),
  arquivo = c(
    arquivo_alertas_consolidados,
    arquivo_casos_prioritarios,
    arquivo_resumo_origem,
    arquivo_resumo_tipo,
    arquivo_resumo_modulo,
    arquivo_resumo_regra,
    arquivo_resumo_regiao,
    arquivo_resumo_setor,
    arquivo_resumo_dr,
    arquivo_resumo_dr_modulo,
    arquivo_resumo_agente,
    arquivo_resumo_agente_modulo,
    arquivo_resumo_tablet,
    arquivo_resumo_versao_app,
    arquivo_resumo_versao_xml,
    arquivo_sumario_executivo,
    arquivo_pauta_diaria
  ),
  existe = file.exists(c(
    arquivo_alertas_consolidados,
    arquivo_casos_prioritarios,
    arquivo_resumo_origem,
    arquivo_resumo_tipo,
    arquivo_resumo_modulo,
    arquivo_resumo_regra,
    arquivo_resumo_regiao,
    arquivo_resumo_setor,
    arquivo_resumo_dr,
    arquivo_resumo_dr_modulo,
    arquivo_resumo_agente,
    arquivo_resumo_agente_modulo,
    arquivo_resumo_tablet,
    arquivo_resumo_versao_app,
    arquivo_resumo_versao_xml,
    arquivo_sumario_executivo,
    arquivo_pauta_diaria
  )),
  stringsAsFactors = FALSE
)


# ------------------------------------------------------------
# 8. Montar pacote único para dashboard
# ------------------------------------------------------------

insumos_dashboard_plausibilidade <- list(
  metadata = list(
    id_execucao = id_execucao_plausibilidade,
    data_preparacao = data_hora_execucao_plausibilidade,
    pasta_dashboard = pasta_dashboard_plausibilidade,
    pasta_concentracao_alertas = pasta_concentracao_alertas,
    pasta_relatorio_diario = pasta_relatorio_diario
  ),
  metricas = metricas_dashboard,
  sumario_executivo = sumario_executivo,
  pauta_diaria = pauta_diaria,
  alertas = alertas_dashboard,
  casos_prioritarios = casos_prioritarios_dashboard,
  resumo_origem = resumo_origem_dashboard,
  resumo_tipo = resumo_tipo_dashboard,
  resumo_modulo = resumo_modulo_dashboard,
  resumo_regra = resumo_regra_dashboard,
  resumo_regiao = resumo_regiao_dashboard,
  resumo_setor = resumo_setor_dashboard,
  resumo_dr = resumo_dr_dashboard,
  resumo_dr_modulo = resumo_dr_modulo_dashboard,
  resumo_agente = resumo_agente_dashboard,
  resumo_agente_modulo = resumo_agente_modulo_dashboard,
  resumo_tablet = resumo_tablet_dashboard,
  resumo_versao_app = resumo_versao_app_dashboard,
  resumo_versao_xml = resumo_versao_xml_dashboard,
  arquivos_entrada = arquivos_entrada_dashboard
)


# ------------------------------------------------------------
# 9. Salvar saídas do dashboard
# ------------------------------------------------------------

arquivo_pacote_dashboard <- criar_nome_arquivo_local(pasta_dashboard_plausibilidade, "insumos_dashboard_plausibilidade", "rds")
arquivo_metricas_dashboard <- criar_nome_arquivo_local(pasta_dashboard_plausibilidade, "dashboard_metricas", "csv")
arquivo_alertas_dashboard <- criar_nome_arquivo_local(pasta_dashboard_plausibilidade, "dashboard_alertas", "csv")
arquivo_casos_prioritarios_dashboard <- criar_nome_arquivo_local(pasta_dashboard_plausibilidade, "dashboard_casos_prioritarios", "csv")
arquivo_sumario_dashboard <- criar_nome_arquivo_local(pasta_dashboard_plausibilidade, "dashboard_sumario_executivo", "csv")
arquivo_pauta_dashboard <- criar_nome_arquivo_local(pasta_dashboard_plausibilidade, "dashboard_pauta_diaria", "csv")
arquivo_origem_dashboard <- criar_nome_arquivo_local(pasta_dashboard_plausibilidade, "dashboard_resumo_origem", "csv")
arquivo_tipo_dashboard <- criar_nome_arquivo_local(pasta_dashboard_plausibilidade, "dashboard_resumo_tipo", "csv")
arquivo_modulo_dashboard <- criar_nome_arquivo_local(pasta_dashboard_plausibilidade, "dashboard_resumo_modulo", "csv")
arquivo_regra_dashboard <- criar_nome_arquivo_local(pasta_dashboard_plausibilidade, "dashboard_resumo_regra", "csv")
arquivo_regiao_dashboard <- criar_nome_arquivo_local(pasta_dashboard_plausibilidade, "dashboard_resumo_regiao", "csv")
arquivo_setor_dashboard <- criar_nome_arquivo_local(pasta_dashboard_plausibilidade, "dashboard_resumo_setor", "csv")
arquivo_dr_dashboard <- criar_nome_arquivo_local(pasta_dashboard_plausibilidade, "dashboard_resumo_dr", "csv")
arquivo_agente_dashboard <- criar_nome_arquivo_local(pasta_dashboard_plausibilidade, "dashboard_resumo_agente", "csv")
arquivo_tablet_dashboard <- criar_nome_arquivo_local(pasta_dashboard_plausibilidade, "dashboard_resumo_tablet", "csv")
arquivo_versao_app_dashboard <- criar_nome_arquivo_local(pasta_dashboard_plausibilidade, "dashboard_resumo_versao_app", "csv")
arquivo_versao_xml_dashboard <- criar_nome_arquivo_local(pasta_dashboard_plausibilidade, "dashboard_resumo_versao_xml", "csv")
arquivo_entrada_dashboard <- criar_nome_arquivo_local(pasta_dashboard_plausibilidade, "dashboard_arquivos_entrada", "csv")
arquivo_html_dashboard <- criar_nome_arquivo_local(pasta_dashboard_plausibilidade, "relatorio_insumos_dashboard", "html")

salvar_rds_seguro_local(insumos_dashboard_plausibilidade, arquivo_pacote_dashboard)
salvar_csv_seguro_local(metricas_dashboard, arquivo_metricas_dashboard)
salvar_csv_seguro_local(alertas_dashboard, arquivo_alertas_dashboard)
salvar_csv_seguro_local(casos_prioritarios_dashboard, arquivo_casos_prioritarios_dashboard)
salvar_csv_seguro_local(sumario_executivo, arquivo_sumario_dashboard)
salvar_csv_seguro_local(pauta_diaria, arquivo_pauta_dashboard)
salvar_csv_seguro_local(resumo_origem_dashboard, arquivo_origem_dashboard)
salvar_csv_seguro_local(resumo_tipo_dashboard, arquivo_tipo_dashboard)
salvar_csv_seguro_local(resumo_modulo_dashboard, arquivo_modulo_dashboard)
salvar_csv_seguro_local(resumo_regra_dashboard, arquivo_regra_dashboard)
salvar_csv_seguro_local(resumo_regiao_dashboard, arquivo_regiao_dashboard)
salvar_csv_seguro_local(resumo_setor_dashboard, arquivo_setor_dashboard)
salvar_csv_seguro_local(resumo_dr_dashboard, arquivo_dr_dashboard)
salvar_csv_seguro_local(resumo_agente_dashboard, arquivo_agente_dashboard)
salvar_csv_seguro_local(resumo_tablet_dashboard, arquivo_tablet_dashboard)
salvar_csv_seguro_local(resumo_versao_app_dashboard, arquivo_versao_app_dashboard)
salvar_csv_seguro_local(resumo_versao_xml_dashboard, arquivo_versao_xml_dashboard)
salvar_csv_seguro_local(arquivos_entrada_dashboard, arquivo_entrada_dashboard)


# ------------------------------------------------------------
# 10. Relatório HTML de conferência
# ------------------------------------------------------------

html_dashboard <- paste0(
  "<!DOCTYPE html>
<html lang='pt'>
<head>
<meta charset='UTF-8'>
<title>Insumos do Dashboard de Plausibilidade - RGPH4</title>
", estilo_html_plausibilidade, "
</head>
<body>

<h1>Insumos do Dashboard de Plausibilidade - RGPH4</h1>
<p class='subtitulo'>Execução: ", escapar_html_local(as.character(data_hora_execucao_plausibilidade)), " | ID: ", escapar_html_local(id_execucao_plausibilidade), "</p>

<div class='cards'>
  <div class='card problema'><div class='numero'>", total_alertas, "</div><div class='rotulo'>Alertas totais de entrada</div></div>
  <div class='card alerta'><div class='numero'>", total_prioritarios, "</div><div class='rotulo'>Alertas prioritários</div></div>
  <div class='card problema'><div class='numero'>", total_criticos, "</div><div class='rotulo'>Alertas críticos</div></div>
  <div class='card operacional'><div class='numero'>", nrow(alertas_dashboard), "</div><div class='rotulo'>Linhas de alertas para dashboard</div></div>
  <div class='card operacional'><div class='numero'>", nrow(casos_prioritarios_dashboard), "</div><div class='rotulo'>Casos prioritários para dashboard</div></div>
  <div class='card operacional'><div class='numero'>", total_drs, "</div><div class='rotulo'>DRs com alertas</div></div>
  <div class='card operacional'><div class='numero'>", total_agentes, "</div><div class='rotulo'>Agentes com alertas</div></div>
  <div class='card operacional'><div class='numero'>", total_regras, "</div><div class='rotulo'>Regras com alertas</div></div>
</div>

<div class='nota'>
Este script prepara os insumos do dashboard. O pacote RDS contém todas as tabelas necessárias para uso direto em R Shiny. Os arquivos CSV permitem integração com Power BI, Excel ou outras ferramentas.
</div>

<h2>Métricas do dashboard</h2>
<table>
  <tr><th>Indicador</th><th>Valor</th><th>ID execução</th><th>Data preparação</th></tr>
  ", gerar_linhas_tabela_html_local(
    metricas_dashboard,
    c("indicador", "valor", "id_execucao_dashboard", "data_preparacao_dashboard"),
    "Nenhuma métrica disponível."
  ), "
</table>

<h2>Arquivos de entrada utilizados</h2>
<table>
  <tr><th>Produto</th><th>Arquivo</th><th>Existe</th></tr>
  ", gerar_linhas_tabela_html_local(
    arquivos_entrada_dashboard,
    c("produto", "arquivo", "existe"),
    "Nenhum arquivo de entrada registrado."
  ), "
</table>

<h2>Resumo por módulo</h2>
<table>
  <tr><th>Equipe</th><th>Módulo</th><th>Alertas</th><th>Prioritários</th><th>Críticos</th><th>% total</th></tr>
  ", gerar_linhas_tabela_html_local(
    head(resumo_modulo_dashboard, 30),
    c("equipe_responsavel", "modulo", "alertas", "prioritarios", "criticos", "percentual_total"),
    "Nenhum resumo por módulo disponível."
  ), "
</table>

<h2>Resumo por regra</h2>
<table>
  <tr><th>Equipe</th><th>Módulo</th><th>Regra</th><th>Tipo</th><th>Gravidade</th><th>Alertas</th><th>Prioritários</th><th>% total</th><th>Classificação</th></tr>
  ", gerar_linhas_tabela_html_local(
    head(resumo_regra_dashboard, 30),
    c("equipe_responsavel", "modulo", "nome_controle", "tipo_alerta", "gravidade_plausibilidade", "alertas", "prioritarios", "percentual_total", "classificacao_concentracao"),
    "Nenhum resumo por regra disponível."
  ), "
</table>

<h2>Resumo por DR</h2>
<table>
  <tr><th>Região</th><th>Setor</th><th>DR</th><th>Alertas</th><th>Prioritários</th><th>Críticos</th><th>% total</th><th>Classificação</th></tr>
  ", gerar_linhas_tabela_html_local(
    head(resumo_dr_dashboard, 30),
    c("COD_REGIAO", "COD_SETOR", "COD_DR", "alertas", "prioritarios", "criticos", "percentual_total", "classificacao_concentracao"),
    "Nenhum resumo por DR disponível."
  ), "
</table>

<h2>Resumo por agente</h2>
<table>
  <tr><th>Agente</th><th>Alertas</th><th>Prioritários</th><th>Críticos</th><th>% total</th><th>DRs</th><th>Regras</th><th>Classificação</th></tr>
  ", gerar_linhas_tabela_html_local(
    head(resumo_agente_dashboard, 30),
    c("agente", "alertas", "prioritarios", "criticos", "percentual_total", "drs_distintos", "regras_distintas", "classificacao_concentracao"),
    "Nenhum resumo por agente disponível."
  ), "
</table>

<h2>Arquivos gerados para o dashboard</h2>
<table>
  <tr><th>Produto</th><th>Arquivo</th></tr>
  <tr><td>Pacote RDS do dashboard</td><td>", escapar_html_local(arquivo_pacote_dashboard), "</td></tr>
  <tr><td>Métricas CSV</td><td>", escapar_html_local(arquivo_metricas_dashboard), "</td></tr>
  <tr><td>Alertas CSV</td><td>", escapar_html_local(arquivo_alertas_dashboard), "</td></tr>
  <tr><td>Casos prioritários CSV</td><td>", escapar_html_local(arquivo_casos_prioritarios_dashboard), "</td></tr>
  <tr><td>Sumário executivo CSV</td><td>", escapar_html_local(arquivo_sumario_dashboard), "</td></tr>
  <tr><td>Pauta diária CSV</td><td>", escapar_html_local(arquivo_pauta_dashboard), "</td></tr>
  <tr><td>Resumo por origem CSV</td><td>", escapar_html_local(arquivo_origem_dashboard), "</td></tr>
  <tr><td>Resumo por tipo CSV</td><td>", escapar_html_local(arquivo_tipo_dashboard), "</td></tr>
  <tr><td>Resumo por módulo CSV</td><td>", escapar_html_local(arquivo_modulo_dashboard), "</td></tr>
  <tr><td>Resumo por regra CSV</td><td>", escapar_html_local(arquivo_regra_dashboard), "</td></tr>
  <tr><td>Resumo por região CSV</td><td>", escapar_html_local(arquivo_regiao_dashboard), "</td></tr>
  <tr><td>Resumo por setor CSV</td><td>", escapar_html_local(arquivo_setor_dashboard), "</td></tr>
  <tr><td>Resumo por DR CSV</td><td>", escapar_html_local(arquivo_dr_dashboard), "</td></tr>
  <tr><td>Resumo por agente CSV</td><td>", escapar_html_local(arquivo_agente_dashboard), "</td></tr>
  <tr><td>Resumo por tablet CSV</td><td>", escapar_html_local(arquivo_tablet_dashboard), "</td></tr>
  <tr><td>Resumo por versão app CSV</td><td>", escapar_html_local(arquivo_versao_app_dashboard), "</td></tr>
  <tr><td>Resumo por versão XML CSV</td><td>", escapar_html_local(arquivo_versao_xml_dashboard), "</td></tr>
  <tr><td>Arquivos de entrada CSV</td><td>", escapar_html_local(arquivo_entrada_dashboard), "</td></tr>
  <tr><td>Relatório HTML de conferência</td><td>", escapar_html_local(arquivo_html_dashboard), "</td></tr>
</table>

<p class='rodape'>
Relatório gerado pela rotina 28_preparar_insumos_dashboard_plausibilidade.R.
</p>

</body>
</html>"
)

writeLines(html_dashboard, arquivo_html_dashboard, useBytes = TRUE)


# ------------------------------------------------------------
# 11. Mensagem final
# ------------------------------------------------------------

if (isTRUE(opcoes_plausibilidade$mostrar_mensagens_console)) {
  cat("============================================================\n")
  cat("Insumos para dashboard de plausibilidade preparados\n")
  cat("ID da execução:", id_execucao_plausibilidade, "\n")
  cat("Total de alertas de entrada:", total_alertas, "\n")
  cat("Alertas no dashboard:", nrow(alertas_dashboard), "\n")
  cat("Casos prioritários no dashboard:", nrow(casos_prioritarios_dashboard), "\n")
  cat("Pacote RDS:", arquivo_pacote_dashboard, "\n")
  cat("Relatório HTML:", arquivo_html_dashboard, "\n")
  cat("============================================================\n")
}
