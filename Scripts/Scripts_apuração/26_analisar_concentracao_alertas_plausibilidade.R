# ============================================================
# 26_analisar_concentracao_alertas_plausibilidade.R
# RGPH4 - Análise de concentração dos alertas de plausibilidade
# ============================================================
# Objetivo:
# - Consolidar os alertas gerados pelos scripts 23, 24, 24b, 25 e 25b;
# - Identificar concentração de alertas por região, setor, DR, agente, tablet,
#   módulo, tipo de alerta e regra;
# - Produzir rankings para orientar a sala de veille, supervisores e equipes
#   temáticas;
# - Gerar bases consolidadas em RDS/CSV e relatório HTML.
#
# Este script não cria novas regras de inconsistência individual.
# Ele analisa a distribuição e a concentração dos alertas já produzidos.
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
# ============================================================


# ------------------------------------------------------------
# Nomes dos arquivos de saída sem id_execucao_plausibilidade.
# O ID pode continuar como coluna nas tabelas e no texto dos relatórios,
# mas não deve ser acrescentado aos nomes dos arquivos.
# ------------------------------------------------------------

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

if (!exists("pasta_nao_declarados")) {
  stop("Objeto 'pasta_nao_declarados' não existe. Execute antes o script 20_configuracao_plausibilidade.R.")
}

if (!exists("pasta_atipicos_univariados")) {
  stop("Objeto 'pasta_atipicos_univariados' não existe. Execute antes o script 20_configuracao_plausibilidade.R.")
}

if (!exists("pasta_combinacoes_estranhas")) {
  stop("Objeto 'pasta_combinacoes_estranhas' não existe. Execute antes o script 20_configuracao_plausibilidade.R.")
}

if (!exists("pasta_alertas_plausibilidade")) {
  stop("Objeto 'pasta_alertas_plausibilidade' não existe. Execute antes o script 20_configuracao_plausibilidade.R.")
}

if (!exists("pasta_concentracao_alertas")) {
  pasta_concentracao_alertas <- file.path(pasta_alertas_plausibilidade, "concentracao_alertas")
}

if (!dir.exists(pasta_concentracao_alertas)) {
  dir.create(pasta_concentracao_alertas, recursive = TRUE, showWarnings = FALSE)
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

if (!exists("parametros_concentracao_alertas")) {
  parametros_concentracao_alertas <- list(
    top_n_rankings = 30,
    minimo_alertas_dr_prioritario = 10,
    minimo_alertas_agente_prioritario = 20,
    minimo_alertas_tablet_prioritario = 20,
    minimo_alertas_regra_prioritaria = 50,
    percentual_alertas_regiao_prioritario = 20,
    percentual_alertas_agente_prioritario = 5,
    percentual_alertas_tablet_prioritario = 5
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
  file.path(pasta, paste0(prefixo, ".", extensao))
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

ler_alerta_csv <- function(arquivo, origem_alerta) {
  
  if (is.na(arquivo) || !file.exists(arquivo)) {
    return(data.frame())
  }
  
  df <- suppressMessages(readr::read_csv(arquivo, show_col_types = FALSE))
  df <- as.data.frame(df, stringsAsFactors = FALSE)
  
  if (nrow(df) == 0) {
    return(data.frame())
  }
  
  df$origem_arquivo_alerta <- origem_alerta
  df$arquivo_origem <- arquivo
  
  return(df)
}

padronizar_colunas_alertas <- function(df) {
  
  colunas_padrao <- c(
    "id_execucao", "data_execucao", "origem_arquivo_alerta", "arquivo_origem",
    "equipe_responsavel", "modulo", "tipo_alerta", "nome_controle",
    "variavel_concernida", "valores_observados", "unidade_analise",
    "COD_REGIAO", "COD_SETOR", "COD_ZONA_CONTROLE", "COD_DR", "COD_LOC",
    "EDA000", "ALA000", "AFA000", "INA000", "IND0010", "EMA000", "MOA000",
    "agente", "controlador", "tablet", "versao_app", "versao_xml", "data_sincronizacao",
    "gravidade_plausibilidade", "prioridade", "acao_proposta", "status_alerta", "observacao_tecnica"
  )
  
  if (is.null(df) || nrow(df) == 0) {
    return(as.data.frame(setNames(replicate(length(colunas_padrao), character(0), simplify = FALSE), colunas_padrao), stringsAsFactors = FALSE))
  }
  
  for (col in colunas_padrao) {
    if (!(col %in% names(df))) {
      df[[col]] <- NA_character_
    }
  }
  
  df <- df[, colunas_padrao, drop = FALSE]
  
  df[] <- lapply(df, as.character)
  
  df$prioridade_num <- suppressWarnings(as.integer(df$prioridade))
  df$prioridade_num[is.na(df$prioridade_num) & df$gravidade_plausibilidade == "Crítico de plausibilidade"] <- 1L
  df$prioridade_num[is.na(df$prioridade_num) & df$gravidade_plausibilidade == "Prioritário"] <- 2L
  df$prioridade_num[is.na(df$prioridade_num) & df$gravidade_plausibilidade == "Atenção"] <- 3L
  df$prioridade_num[is.na(df$prioridade_num)] <- 4L
  
  df$alerta_prioritario <- ifelse(df$prioridade_num <= 2, 1L, 0L)
  
  df
}

percentual <- function(x, total) {
  if (is.na(total) || total == 0) return(rep(0, length(x)))
  round(100 * x / total, 2)
}

classificar_concentracao <- function(n_alertas, perc_alertas, tipo = "geral") {
  
  n_alertas <- ifelse(is.na(n_alertas), 0, n_alertas)
  perc_alertas <- ifelse(is.na(perc_alertas), 0, perc_alertas)
  
  if (tipo == "dr") {
    return(ifelse(n_alertas >= parametros_concentracao_alertas$minimo_alertas_dr_prioritario, "Prioritário", "Monitorar"))
  }
  
  if (tipo == "agente") {
    return(ifelse(
      n_alertas >= parametros_concentracao_alertas$minimo_alertas_agente_prioritario |
        perc_alertas >= parametros_concentracao_alertas$percentual_alertas_agente_prioritario,
      "Prioritário", "Monitorar"
    ))
  }
  
  if (tipo == "tablet") {
    return(ifelse(
      n_alertas >= parametros_concentracao_alertas$minimo_alertas_tablet_prioritario |
        perc_alertas >= parametros_concentracao_alertas$percentual_alertas_tablet_prioritario,
      "Prioritário", "Monitorar"
    ))
  }
  
  ifelse(n_alertas > 0, "Monitorar", "Sem alerta")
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
# 4. Carregar alertas dos scripts anteriores
# ------------------------------------------------------------

arquivo_23 <- arquivo_ou_mais_recente(
  pasta_nao_declarados,
  "alertas_nao_declarados.csv",
  "^alertas_nao_declarados_.*\\.csv$"
)

arquivo_24 <- arquivo_ou_mais_recente(
  pasta_atipicos_univariados,
  "alertas_atipicos_univariados.csv",
  "^alertas_atipicos_univariados_.*\\.csv$"
)

arquivo_24b <- arquivo_ou_mais_recente(
  pasta_atipicos_univariados,
  "alertas_univariadas_documento.csv",
  "^alertas_univariadas_documento_.*\\.csv$"
)

arquivo_25 <- arquivo_ou_mais_recente(
  pasta_combinacoes_estranhas,
  "alertas_combinacoes_estranhas.csv",
  "^alertas_combinacoes_estranhas_[0-9].*\\.csv$"
)

arquivo_25b <- arquivo_ou_mais_recente(
  pasta_combinacoes_estranhas,
  "alertas_combinacoes_estranhas_25b.csv",
  "^alertas_combinacoes_estranhas_25b_.*\\.csv$"
)

alertas_23 <- ler_alerta_csv(arquivo_23, "23_nao_declarados")
alertas_24 <- ler_alerta_csv(arquivo_24, "24_atipicos_univariados")
alertas_24b <- ler_alerta_csv(arquivo_24b, "24b_univariadas_documento")
alertas_25 <- ler_alerta_csv(arquivo_25, "25_combinacoes_parte1")
alertas_25b <- ler_alerta_csv(arquivo_25b, "25b_combinacoes_parte2")

alertas_consolidados <- bind_rows(
  padronizar_colunas_alertas(alertas_23),
  padronizar_colunas_alertas(alertas_24),
  padronizar_colunas_alertas(alertas_24b),
  padronizar_colunas_alertas(alertas_25),
  padronizar_colunas_alertas(alertas_25b)
)

if (nrow(alertas_consolidados) > 0) {
  alertas_consolidados <- alertas_consolidados %>%
    mutate(
      COD_REGIAO = ifelse(campo_vazio(COD_REGIAO), "NAO_IDENTIFICADO", COD_REGIAO),
      COD_SETOR = ifelse(campo_vazio(COD_SETOR), "NAO_IDENTIFICADO", COD_SETOR),
      COD_DR = ifelse(campo_vazio(COD_DR), "NAO_IDENTIFICADO", COD_DR),
      agente = ifelse(campo_vazio(agente), "NAO_IDENTIFICADO", agente),
      tablet = ifelse(campo_vazio(tablet), "NAO_IDENTIFICADO", tablet),
      modulo = ifelse(campo_vazio(modulo), "NAO_IDENTIFICADO", modulo),
      tipo_alerta = ifelse(campo_vazio(tipo_alerta), "NAO_IDENTIFICADO", tipo_alerta),
      nome_controle = ifelse(campo_vazio(nome_controle), "NAO_IDENTIFICADO", nome_controle),
      gravidade_plausibilidade = ifelse(campo_vazio(gravidade_plausibilidade), "NAO_IDENTIFICADO", gravidade_plausibilidade)
    ) %>%
    arrange(prioridade_num, COD_REGIAO, COD_SETOR, COD_DR, modulo, nome_controle)
}


# ------------------------------------------------------------
# 5. Resumos gerais
# ------------------------------------------------------------

total_alertas <- nrow(alertas_consolidados)
total_prioritarios <- sum(alertas_consolidados$alerta_prioritario == 1, na.rm = TRUE)
total_criticos <- sum(alertas_consolidados$gravidade_plausibilidade == "Crítico de plausibilidade", na.rm = TRUE)
total_modulos <- length(unique(alertas_consolidados$modulo[!campo_vazio(alertas_consolidados$modulo)]))
total_regras <- length(unique(alertas_consolidados$nome_controle[!campo_vazio(alertas_consolidados$nome_controle)]))
total_drs <- length(unique(alertas_consolidados$COD_DR[!campo_vazio(alertas_consolidados$COD_DR) & alertas_consolidados$COD_DR != "NAO_IDENTIFICADO"]))
total_agentes <- length(unique(alertas_consolidados$agente[!campo_vazio(alertas_consolidados$agente) & alertas_consolidados$agente != "NAO_IDENTIFICADO"]))

resumo_por_origem <- alertas_consolidados %>%
  group_by(origem_arquivo_alerta) %>%
  summarise(
    alertas = n(),
    prioritarios = sum(alerta_prioritario == 1, na.rm = TRUE),
    criticos = sum(gravidade_plausibilidade == "Crítico de plausibilidade", na.rm = TRUE),
    percentual_total = percentual(n(), total_alertas),
    .groups = "drop"
  ) %>%
  arrange(desc(alertas))

resumo_por_tipo <- alertas_consolidados %>%
  group_by(tipo_alerta, gravidade_plausibilidade) %>%
  summarise(
    alertas = n(),
    prioritarios = sum(alerta_prioritario == 1, na.rm = TRUE),
    percentual_total = percentual(n(), total_alertas),
    .groups = "drop"
  ) %>%
  arrange(desc(alertas))

resumo_por_modulo <- alertas_consolidados %>%
  group_by(equipe_responsavel, modulo) %>%
  summarise(
    alertas = n(),
    prioritarios = sum(alerta_prioritario == 1, na.rm = TRUE),
    criticos = sum(gravidade_plausibilidade == "Crítico de plausibilidade", na.rm = TRUE),
    percentual_total = percentual(n(), total_alertas),
    .groups = "drop"
  ) %>%
  arrange(desc(alertas))

resumo_por_regra <- alertas_consolidados %>%
  group_by(equipe_responsavel, modulo, nome_controle, tipo_alerta, gravidade_plausibilidade) %>%
  summarise(
    alertas = n(),
    prioritarios = sum(alerta_prioritario == 1, na.rm = TRUE),
    percentual_total = percentual(n(), total_alertas),
    .groups = "drop"
  ) %>%
  mutate(
    classificacao_concentracao = ifelse(
      alertas >= parametros_concentracao_alertas$minimo_alertas_regra_prioritaria,
      "Prioritário", "Monitorar"
    )
  ) %>%
  arrange(desc(alertas), equipe_responsavel, modulo)


# ------------------------------------------------------------
# 6. Concentração territorial
# ------------------------------------------------------------

resumo_por_regiao <- alertas_consolidados %>%
  group_by(COD_REGIAO) %>%
  summarise(
    alertas = n(),
    prioritarios = sum(alerta_prioritario == 1, na.rm = TRUE),
    criticos = sum(gravidade_plausibilidade == "Crítico de plausibilidade", na.rm = TRUE),
    percentual_total = percentual(n(), total_alertas),
    regras_distintas = n_distinct(nome_controle),
    modulos_distintos = n_distinct(modulo),
    .groups = "drop"
  ) %>%
  mutate(
    classificacao_concentracao = ifelse(
      percentual_total >= parametros_concentracao_alertas$percentual_alertas_regiao_prioritario,
      "Prioritário", "Monitorar"
    )
  ) %>%
  arrange(desc(alertas), COD_REGIAO)

resumo_por_setor <- alertas_consolidados %>%
  group_by(COD_REGIAO, COD_SETOR) %>%
  summarise(
    alertas = n(),
    prioritarios = sum(alerta_prioritario == 1, na.rm = TRUE),
    criticos = sum(gravidade_plausibilidade == "Crítico de plausibilidade", na.rm = TRUE),
    percentual_total = percentual(n(), total_alertas),
    regras_distintas = n_distinct(nome_controle),
    modulos_distintos = n_distinct(modulo),
    .groups = "drop"
  ) %>%
  arrange(desc(alertas), COD_REGIAO, COD_SETOR)

resumo_por_dr <- alertas_consolidados %>%
  group_by(COD_REGIAO, COD_SETOR, COD_DR) %>%
  summarise(
    alertas = n(),
    prioritarios = sum(alerta_prioritario == 1, na.rm = TRUE),
    criticos = sum(gravidade_plausibilidade == "Crítico de plausibilidade", na.rm = TRUE),
    percentual_total = percentual(n(), total_alertas),
    regras_distintas = n_distinct(nome_controle),
    modulos_distintos = n_distinct(modulo),
    .groups = "drop"
  ) %>%
  mutate(
    classificacao_concentracao = classificar_concentracao(alertas, percentual_total, "dr")
  ) %>%
  arrange(desc(alertas), COD_REGIAO, COD_SETOR, COD_DR)

resumo_dr_modulo <- alertas_consolidados %>%
  group_by(COD_REGIAO, COD_SETOR, COD_DR, equipe_responsavel, modulo) %>%
  summarise(
    alertas = n(),
    prioritarios = sum(alerta_prioritario == 1, na.rm = TRUE),
    criticos = sum(gravidade_plausibilidade == "Crítico de plausibilidade", na.rm = TRUE),
    .groups = "drop"
  ) %>%
  arrange(desc(alertas), COD_REGIAO, COD_SETOR, COD_DR)


# ------------------------------------------------------------
# 7. Concentração operacional: agente, tablet e versões
# ------------------------------------------------------------

resumo_por_agente <- alertas_consolidados %>%
  group_by(agente) %>%
  summarise(
    alertas = n(),
    prioritarios = sum(alerta_prioritario == 1, na.rm = TRUE),
    criticos = sum(gravidade_plausibilidade == "Crítico de plausibilidade", na.rm = TRUE),
    percentual_total = percentual(n(), total_alertas),
    regioes_distintas = n_distinct(COD_REGIAO),
    drs_distintos = n_distinct(COD_DR),
    regras_distintas = n_distinct(nome_controle),
    modulos_distintos = n_distinct(modulo),
    .groups = "drop"
  ) %>%
  mutate(
    classificacao_concentracao = classificar_concentracao(alertas, percentual_total, "agente")
  ) %>%
  arrange(desc(alertas), agente)

resumo_agente_modulo <- alertas_consolidados %>%
  group_by(agente, equipe_responsavel, modulo) %>%
  summarise(
    alertas = n(),
    prioritarios = sum(alerta_prioritario == 1, na.rm = TRUE),
    criticos = sum(gravidade_plausibilidade == "Crítico de plausibilidade", na.rm = TRUE),
    .groups = "drop"
  ) %>%
  arrange(desc(alertas), agente, modulo)

resumo_por_tablet <- alertas_consolidados %>%
  group_by(tablet) %>%
  summarise(
    alertas = n(),
    prioritarios = sum(alerta_prioritario == 1, na.rm = TRUE),
    criticos = sum(gravidade_plausibilidade == "Crítico de plausibilidade", na.rm = TRUE),
    percentual_total = percentual(n(), total_alertas),
    agentes_distintos = n_distinct(agente),
    drs_distintos = n_distinct(COD_DR),
    regras_distintas = n_distinct(nome_controle),
    modulos_distintos = n_distinct(modulo),
    .groups = "drop"
  ) %>%
  mutate(
    classificacao_concentracao = classificar_concentracao(alertas, percentual_total, "tablet")
  ) %>%
  arrange(desc(alertas), tablet)

resumo_por_versao_app <- alertas_consolidados %>%
  group_by(versao_app) %>%
  summarise(
    alertas = n(),
    prioritarios = sum(alerta_prioritario == 1, na.rm = TRUE),
    criticos = sum(gravidade_plausibilidade == "Crítico de plausibilidade", na.rm = TRUE),
    percentual_total = percentual(n(), total_alertas),
    agentes_distintos = n_distinct(agente),
    tablets_distintos = n_distinct(tablet),
    .groups = "drop"
  ) %>%
  arrange(desc(alertas), versao_app)

resumo_por_versao_xml <- alertas_consolidados %>%
  group_by(versao_xml) %>%
  summarise(
    alertas = n(),
    prioritarios = sum(alerta_prioritario == 1, na.rm = TRUE),
    criticos = sum(gravidade_plausibilidade == "Crítico de plausibilidade", na.rm = TRUE),
    percentual_total = percentual(n(), total_alertas),
    agentes_distintos = n_distinct(agente),
    tablets_distintos = n_distinct(tablet),
    .groups = "drop"
  ) %>%
  arrange(desc(alertas), versao_xml)


# ------------------------------------------------------------
# 8. Casos prioritários para a sala de veille
# ------------------------------------------------------------

casos_prioritarios <- alertas_consolidados %>%
  filter(alerta_prioritario == 1 | gravidade_plausibilidade == "Crítico de plausibilidade") %>%
  arrange(prioridade_num, COD_REGIAO, COD_SETOR, COD_DR, agente, modulo, nome_controle)

ranking_prioridade_dr <- resumo_por_dr %>%
  filter(classificacao_concentracao == "Prioritário" | prioritarios > 0 | criticos > 0) %>%
  arrange(desc(criticos), desc(prioritarios), desc(alertas), COD_REGIAO, COD_SETOR, COD_DR)

ranking_prioridade_agente <- resumo_por_agente %>%
  filter(classificacao_concentracao == "Prioritário" | prioritarios > 0 | criticos > 0) %>%
  arrange(desc(criticos), desc(prioritarios), desc(alertas), agente)

ranking_prioridade_tablet <- resumo_por_tablet %>%
  filter(classificacao_concentracao == "Prioritário" | prioritarios > 0 | criticos > 0) %>%
  arrange(desc(criticos), desc(prioritarios), desc(alertas), tablet)


# ------------------------------------------------------------
# 9. Salvar saídas
# ------------------------------------------------------------

arquivo_alertas_consolidados <- criar_nome_arquivo_local(pasta_concentracao_alertas, "alertas_plausibilidade_consolidados", "csv")
arquivo_alertas_consolidados_rds <- criar_nome_arquivo_local(pasta_concentracao_alertas, "alertas_plausibilidade_consolidados", "rds")
arquivo_casos_prioritarios <- criar_nome_arquivo_local(pasta_concentracao_alertas, "casos_prioritarios_sala_veille", "csv")
arquivo_casos_prioritarios_rds <- criar_nome_arquivo_local(pasta_concentracao_alertas, "casos_prioritarios_sala_veille", "rds")

arquivo_resumo_origem <- criar_nome_arquivo_local(pasta_concentracao_alertas, "resumo_alertas_por_origem", "csv")
arquivo_resumo_tipo <- criar_nome_arquivo_local(pasta_concentracao_alertas, "resumo_alertas_por_tipo", "csv")
arquivo_resumo_modulo <- criar_nome_arquivo_local(pasta_concentracao_alertas, "resumo_alertas_por_modulo", "csv")
arquivo_resumo_regra <- criar_nome_arquivo_local(pasta_concentracao_alertas, "resumo_alertas_por_regra", "csv")
arquivo_resumo_regiao <- criar_nome_arquivo_local(pasta_concentracao_alertas, "resumo_alertas_por_regiao", "csv")
arquivo_resumo_setor <- criar_nome_arquivo_local(pasta_concentracao_alertas, "resumo_alertas_por_setor", "csv")
arquivo_resumo_dr <- criar_nome_arquivo_local(pasta_concentracao_alertas, "resumo_alertas_por_dr", "csv")
arquivo_resumo_dr_modulo <- criar_nome_arquivo_local(pasta_concentracao_alertas, "resumo_alertas_por_dr_modulo", "csv")
arquivo_resumo_agente <- criar_nome_arquivo_local(pasta_concentracao_alertas, "resumo_alertas_por_agente", "csv")
arquivo_resumo_agente_modulo <- criar_nome_arquivo_local(pasta_concentracao_alertas, "resumo_alertas_por_agente_modulo", "csv")
arquivo_resumo_tablet <- criar_nome_arquivo_local(pasta_concentracao_alertas, "resumo_alertas_por_tablet", "csv")
arquivo_resumo_versao_app <- criar_nome_arquivo_local(pasta_concentracao_alertas, "resumo_alertas_por_versao_app", "csv")
arquivo_resumo_versao_xml <- criar_nome_arquivo_local(pasta_concentracao_alertas, "resumo_alertas_por_versao_xml", "csv")
arquivo_ranking_dr <- criar_nome_arquivo_local(pasta_concentracao_alertas, "ranking_prioridade_dr", "csv")
arquivo_ranking_agente <- criar_nome_arquivo_local(pasta_concentracao_alertas, "ranking_prioridade_agente", "csv")
arquivo_ranking_tablet <- criar_nome_arquivo_local(pasta_concentracao_alertas, "ranking_prioridade_tablet", "csv")
arquivo_html_concentracao <- criar_nome_arquivo_local(pasta_concentracao_alertas, "relatorio_concentracao_alertas", "html")

salvar_csv_seguro_local(alertas_consolidados, arquivo_alertas_consolidados)
salvar_rds_seguro_local(alertas_consolidados, arquivo_alertas_consolidados_rds)
salvar_csv_seguro_local(casos_prioritarios, arquivo_casos_prioritarios)
salvar_rds_seguro_local(casos_prioritarios, arquivo_casos_prioritarios_rds)

salvar_csv_seguro_local(resumo_por_origem, arquivo_resumo_origem)
salvar_csv_seguro_local(resumo_por_tipo, arquivo_resumo_tipo)
salvar_csv_seguro_local(resumo_por_modulo, arquivo_resumo_modulo)
salvar_csv_seguro_local(resumo_por_regra, arquivo_resumo_regra)
salvar_csv_seguro_local(resumo_por_regiao, arquivo_resumo_regiao)
salvar_csv_seguro_local(resumo_por_setor, arquivo_resumo_setor)
salvar_csv_seguro_local(resumo_por_dr, arquivo_resumo_dr)
salvar_csv_seguro_local(resumo_dr_modulo, arquivo_resumo_dr_modulo)
salvar_csv_seguro_local(resumo_por_agente, arquivo_resumo_agente)
salvar_csv_seguro_local(resumo_agente_modulo, arquivo_resumo_agente_modulo)
salvar_csv_seguro_local(resumo_por_tablet, arquivo_resumo_tablet)
salvar_csv_seguro_local(resumo_por_versao_app, arquivo_resumo_versao_app)
salvar_csv_seguro_local(resumo_por_versao_xml, arquivo_resumo_versao_xml)
salvar_csv_seguro_local(ranking_prioridade_dr, arquivo_ranking_dr)
salvar_csv_seguro_local(ranking_prioridade_agente, arquivo_ranking_agente)
salvar_csv_seguro_local(ranking_prioridade_tablet, arquivo_ranking_tablet)


# ------------------------------------------------------------
# 10. Relatório HTML
# ------------------------------------------------------------

top_n <- parametros_concentracao_alertas$top_n_rankings

top_origem <- head(resumo_por_origem, top_n)
top_tipo <- head(resumo_por_tipo, top_n)
top_modulo <- head(resumo_por_modulo, top_n)
top_regra <- head(resumo_por_regra, top_n)
top_regiao <- head(resumo_por_regiao, top_n)
top_setor <- head(resumo_por_setor, top_n)
top_dr <- head(resumo_por_dr, top_n)
top_agente <- head(resumo_por_agente, top_n)
top_tablet <- head(resumo_por_tablet, top_n)
top_prioritarios <- head(casos_prioritarios, opcoes_plausibilidade$limite_linhas_listagem_html)

html_concentracao <- paste0(
  "<!DOCTYPE html>
<html lang='pt'>
<head>
<meta charset='UTF-8'>
<title>Relatório de Concentração de Alertas - RGPH4</title>
", estilo_html_plausibilidade, "
</head>
<body>

<h1>Relatório de Concentração dos Alertas de Plausibilidade - RGPH4</h1>
<p class='subtitulo'>Execução: ", escapar_html_local(as.character(data_hora_execucao_plausibilidade)), " | ID: ", escapar_html_local(id_execucao_plausibilidade), "</p>

<div class='cards'>
  <div class='card problema'><div class='numero'>", total_alertas, "</div><div class='rotulo'>Alertas consolidados</div></div>
  <div class='card alerta'><div class='numero'>", total_prioritarios, "</div><div class='rotulo'>Alertas prioritários</div></div>
  <div class='card problema'><div class='numero'>", total_criticos, "</div><div class='rotulo'>Alertas críticos</div></div>
  <div class='card operacional'><div class='numero'>", total_modulos, "</div><div class='rotulo'>Módulos com alertas</div></div>
  <div class='card operacional'><div class='numero'>", total_regras, "</div><div class='rotulo'>Regras com alertas</div></div>
  <div class='card operacional'><div class='numero'>", total_drs, "</div><div class='rotulo'>DRs com alertas</div></div>
  <div class='card operacional'><div class='numero'>", total_agentes, "</div><div class='rotulo'>Agentes com alertas</div></div>
</div>

<div class='nota'>
Este relatório consolida os alertas dos scripts 23, 24, 24b, 25 e 25b. O objetivo é identificar concentração territorial, operacional e temática dos alertas para orientar a priorização da sala de veille. Concentração não significa erro automático; indica onde a equipe deve olhar primeiro.
</div>

<h2>Resumo por origem dos alertas</h2>
<table>
  <tr><th>Origem</th><th>Alertas</th><th>Prioritários</th><th>Críticos</th><th>% do total</th></tr>
  ", gerar_linhas_tabela_html_local(
    top_origem,
    c("origem_arquivo_alerta", "alertas", "prioritarios", "criticos", "percentual_total"),
    "Nenhum alerta por origem."
  ), "
</table>

<h2>Resumo por tipo de alerta</h2>
<table>
  <tr><th>Tipo de alerta</th><th>Gravidade</th><th>Alertas</th><th>Prioritários</th><th>% do total</th></tr>
  ", gerar_linhas_tabela_html_local(
    top_tipo,
    c("tipo_alerta", "gravidade_plausibilidade", "alertas", "prioritarios", "percentual_total"),
    "Nenhum alerta por tipo."
  ), "
</table>

<h2>Resumo por módulo</h2>
<table>
  <tr><th>Equipe</th><th>Módulo</th><th>Alertas</th><th>Prioritários</th><th>Críticos</th><th>% do total</th></tr>
  ", gerar_linhas_tabela_html_local(
    top_modulo,
    c("equipe_responsavel", "modulo", "alertas", "prioritarios", "criticos", "percentual_total"),
    "Nenhum alerta por módulo."
  ), "
</table>

<h2>Resumo por regra</h2>
<table>
  <tr><th>Equipe</th><th>Módulo</th><th>Regra</th><th>Tipo</th><th>Gravidade</th><th>Alertas</th><th>Prioritários</th><th>% do total</th><th>Classificação</th></tr>
  ", gerar_linhas_tabela_html_local(
    top_regra,
    c("equipe_responsavel", "modulo", "nome_controle", "tipo_alerta", "gravidade_plausibilidade", "alertas", "prioritarios", "percentual_total", "classificacao_concentracao"),
    "Nenhum alerta por regra."
  ), "
</table>

<h2>Concentração por região</h2>
<table>
  <tr><th>Região</th><th>Alertas</th><th>Prioritários</th><th>Críticos</th><th>% do total</th><th>Regras distintas</th><th>Módulos distintos</th><th>Classificação</th></tr>
  ", gerar_linhas_tabela_html_local(
    top_regiao,
    c("COD_REGIAO", "alertas", "prioritarios", "criticos", "percentual_total", "regras_distintas", "modulos_distintos", "classificacao_concentracao"),
    "Nenhum alerta por região."
  ), "
</table>

<h2>Concentração por setor</h2>
<table>
  <tr><th>Região</th><th>Setor</th><th>Alertas</th><th>Prioritários</th><th>Críticos</th><th>% do total</th><th>Regras distintas</th><th>Módulos distintos</th></tr>
  ", gerar_linhas_tabela_html_local(
    top_setor,
    c("COD_REGIAO", "COD_SETOR", "alertas", "prioritarios", "criticos", "percentual_total", "regras_distintas", "modulos_distintos"),
    "Nenhum alerta por setor."
  ), "
</table>

<h2>Ranking por DR</h2>
<table>
  <tr><th>Região</th><th>Setor</th><th>DR</th><th>Alertas</th><th>Prioritários</th><th>Críticos</th><th>% do total</th><th>Regras distintas</th><th>Módulos distintos</th><th>Classificação</th></tr>
  ", gerar_linhas_tabela_html_local(
    top_dr,
    c("COD_REGIAO", "COD_SETOR", "COD_DR", "alertas", "prioritarios", "criticos", "percentual_total", "regras_distintas", "modulos_distintos", "classificacao_concentracao"),
    "Nenhum alerta por DR."
  ), "
</table>

<h2>Ranking por agente</h2>
<table>
  <tr><th>Agente</th><th>Alertas</th><th>Prioritários</th><th>Críticos</th><th>% do total</th><th>Regiões</th><th>DRs</th><th>Regras</th><th>Módulos</th><th>Classificação</th></tr>
  ", gerar_linhas_tabela_html_local(
    top_agente,
    c("agente", "alertas", "prioritarios", "criticos", "percentual_total", "regioes_distintas", "drs_distintos", "regras_distintas", "modulos_distintos", "classificacao_concentracao"),
    "Nenhum alerta por agente."
  ), "
</table>

<h2>Ranking por tablet</h2>
<table>
  <tr><th>Tablet</th><th>Alertas</th><th>Prioritários</th><th>Críticos</th><th>% do total</th><th>Agentes</th><th>DRs</th><th>Regras</th><th>Módulos</th><th>Classificação</th></tr>
  ", gerar_linhas_tabela_html_local(
    top_tablet,
    c("tablet", "alertas", "prioritarios", "criticos", "percentual_total", "agentes_distintos", "drs_distintos", "regras_distintas", "modulos_distintos", "classificacao_concentracao"),
    "Nenhum alerta por tablet."
  ), "
</table>

<h2>Casos prioritários detalhados</h2>
<p class='subtitulo'>Mostrando no máximo ", opcoes_plausibilidade$limite_linhas_listagem_html, " linhas. Para a lista completa, usar o CSV de casos prioritários.</p>
<table>
  <tr>
    <th>Prioridade</th><th>Origem</th><th>Equipe</th><th>Módulo</th><th>Tipo</th><th>Controle</th><th>Região</th><th>Setor</th><th>DR</th><th>Agente</th><th>Tablet</th><th>Agregado</th><th>Indivíduo</th><th>Variáveis</th><th>Ação</th>
  </tr>
  ", gerar_linhas_tabela_html_local(
    top_prioritarios,
    c("prioridade_num", "origem_arquivo_alerta", "equipe_responsavel", "modulo", "tipo_alerta", "nome_controle", "COD_REGIAO", "COD_SETOR", "COD_DR", "agente", "tablet", "AFA000", "INA000", "variavel_concernida", "acao_proposta"),
    "Nenhum caso prioritário encontrado."
  ), "
</table>

<h2>Arquivos gerados</h2>
<table>
  <tr><th>Produto</th><th>Arquivo</th></tr>
  <tr><td>Alertas consolidados CSV</td><td>", escapar_html_local(arquivo_alertas_consolidados), "</td></tr>
  <tr><td>Alertas consolidados RDS</td><td>", escapar_html_local(arquivo_alertas_consolidados_rds), "</td></tr>
  <tr><td>Casos prioritários CSV</td><td>", escapar_html_local(arquivo_casos_prioritarios), "</td></tr>
  <tr><td>Casos prioritários RDS</td><td>", escapar_html_local(arquivo_casos_prioritarios_rds), "</td></tr>
  <tr><td>Resumo por origem CSV</td><td>", escapar_html_local(arquivo_resumo_origem), "</td></tr>
  <tr><td>Resumo por tipo CSV</td><td>", escapar_html_local(arquivo_resumo_tipo), "</td></tr>
  <tr><td>Resumo por módulo CSV</td><td>", escapar_html_local(arquivo_resumo_modulo), "</td></tr>
  <tr><td>Resumo por regra CSV</td><td>", escapar_html_local(arquivo_resumo_regra), "</td></tr>
  <tr><td>Resumo por região CSV</td><td>", escapar_html_local(arquivo_resumo_regiao), "</td></tr>
  <tr><td>Resumo por setor CSV</td><td>", escapar_html_local(arquivo_resumo_setor), "</td></tr>
  <tr><td>Resumo por DR CSV</td><td>", escapar_html_local(arquivo_resumo_dr), "</td></tr>
  <tr><td>Resumo por agente CSV</td><td>", escapar_html_local(arquivo_resumo_agente), "</td></tr>
  <tr><td>Resumo por tablet CSV</td><td>", escapar_html_local(arquivo_resumo_tablet), "</td></tr>
  <tr><td>Relatório HTML</td><td>", escapar_html_local(arquivo_html_concentracao), "</td></tr>
</table>

<p class='rodape'>
Relatório gerado pela rotina 26_analisar_concentracao_alertas_plausibilidade.R.
</p>

</body>
</html>"
)

writeLines(html_concentracao, arquivo_html_concentracao, useBytes = TRUE)


# ------------------------------------------------------------
# 11. Mensagem final
# ------------------------------------------------------------

if (isTRUE(opcoes_plausibilidade$mostrar_mensagens_console)) {
  cat("============================================================\n")
  cat("Análise de concentração dos alertas concluída\n")
  cat("ID da execução:", id_execucao_plausibilidade, "\n")
  cat("Total de alertas consolidados:", total_alertas, "\n")
  cat("Alertas prioritários:", total_prioritarios, "\n")
  cat("Alertas críticos:", total_criticos, "\n")
  cat("DRs com alertas:", total_drs, "\n")
  cat("Agentes com alertas:", total_agentes, "\n")
  cat("Alertas consolidados CSV:", arquivo_alertas_consolidados, "\n")
  cat("Casos prioritários CSV:", arquivo_casos_prioritarios, "\n")
  cat("Relatório HTML:", arquivo_html_concentracao, "\n")
  cat("============================================================\n")
}
