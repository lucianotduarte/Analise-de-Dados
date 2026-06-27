# ============================================================
# 27_gerar_relatorio_diario_plausibilidade.R
# RGPH4 - Relatório diário consolidado de plausibilidade
# ============================================================
# Objetivo:
# - Consolidar, em um produto diário, os principais resultados da análise
#   de plausibilidade;
# - Usar os alertas consolidados e rankings produzidos pelo script 26;
# - Gerar um relatório HTML executivo para a sala de veille;
# - Gerar tabelas de apoio para decisão diária: pauta da reunião, prioridades
#   por DR, agente, tablet, módulo, regra e casos críticos.
#
# Este script não cria novas regras de validação.
# Ele organiza os resultados já produzidos nos scripts anteriores.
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

# Pastas conforme estrutura definida no script 20_configuracao_plausibilidade.R
# Entrada do script 27: resultados consolidados do script 26
#   04_alertas_plausibilidade/concentracao_alertas
# Saída do script 27:
#   05_relatorios/relatorio_diario

if (!exists("pasta_alertas_plausibilidade")) {
  stop("Objeto 'pasta_alertas_plausibilidade' não existe. Execute antes o script 20_configuracao_plausibilidade.R.", call. = FALSE)
}

if (!exists("pasta_relatorios_plausibilidade")) {
  stop("Objeto 'pasta_relatorios_plausibilidade' não existe. Execute antes o script 20_configuracao_plausibilidade.R.", call. = FALSE)
}

pasta_concentracao_alertas <- file.path(
  pasta_alertas_plausibilidade,
  "concentracao_alertas"
)

pasta_relatorio_diario <- file.path(
  pasta_relatorios_plausibilidade,
  "relatorio_diario"
)

if (!dir.exists(pasta_relatorio_diario)) {
  dir.create(pasta_relatorio_diario, recursive = TRUE, showWarnings = FALSE)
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

if (!exists("parametros_relatorio_diario")) {
  parametros_relatorio_diario <- list(
    top_n_resumo_html = 20,
    limite_casos_prioritarios_html = 200,
    minimo_alertas_para_pauta_dr = 10,
    minimo_alertas_para_pauta_agente = 20,
    minimo_alertas_para_pauta_tablet = 20,
    minimo_alertas_para_pauta_regra = 50,
    max_itens_pauta = 80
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
  readr::write_csv(df, arquivo)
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

garantir_colunas <- function(df, colunas, valor_padrao = NA_character_) {
  if (is.null(df)) {
    df <- data.frame(stringsAsFactors = FALSE)
  }
  
  for (coluna in colunas) {
    if (!(coluna %in% names(df))) {
      df[[coluna]] <- valor_padrao
    }
  }
  
  df
}

primeiro_valor <- function(df, coluna, padrao = 0) {
  if (is.null(df) || nrow(df) == 0 || !(coluna %in% names(df))) return(padrao)
  x <- df[[coluna]][1]
  if (is.na(x)) return(padrao)
  x
}

if (!exists("estilo_html_plausibilidade")) {
  estilo_html_plausibilidade <- "
  <style>
    body { font-family: Arial, Helvetica, sans-serif; margin: 28px; background: #f5f7fb; color: #1f2933; }
    h1 { color: #12355b; margin-bottom: 4px; }
    h2 { color: #12355b; margin-top: 28px; border-bottom: 2px solid #d9e2ec; padding-bottom: 6px; }
    h3 { color: #334e68; margin-top: 20px; }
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
    .acao { background: #eef6ff; border-left: 5px solid #2f80ed; padding: 12px 14px; margin: 18px 0; border-radius: 8px; }
    table { border-collapse: collapse; width: 100%; background: white; margin-top: 10px; box-shadow: 0 1px 4px rgba(0,0,0,0.05); }
    th, td { border: 1px solid #d9e2ec; padding: 7px 8px; font-size: 12px; vertical-align: top; }
    th { background: #12355b; color: white; text-align: left; }
    tr:nth-child(even) td { background: #f8fafc; }
    .sem-registros { text-align: center; color: #52606d; font-style: italic; }
    .rodape { margin-top: 28px; color: #52606d; font-size: 12px; }
  </style>"
}


# ------------------------------------------------------------
# 4. Carregar saídas do script 26
# ------------------------------------------------------------

arquivo_alertas_consolidados <- arquivo_ou_mais_recente(
  pasta_concentracao_alertas,
  "alertas_plausibilidade_consolidados.csv",
  "^alertas_plausibilidade_consolidados_.*\\.csv$"
)

arquivo_casos_prioritarios <- arquivo_ou_mais_recente(
  pasta_concentracao_alertas,
  "casos_prioritarios_sala_veille.csv",
  "^casos_prioritarios_sala_veille_.*\\.csv$"
)

arquivo_resumo_origem <- arquivo_ou_mais_recente(
  pasta_concentracao_alertas,
  "resumo_alertas_por_origem.csv",
  "^resumo_alertas_por_origem_.*\\.csv$"
)

arquivo_resumo_tipo <- arquivo_ou_mais_recente(
  pasta_concentracao_alertas,
  "resumo_alertas_por_tipo.csv",
  "^resumo_alertas_por_tipo_.*\\.csv$"
)

arquivo_resumo_modulo <- arquivo_ou_mais_recente(
  pasta_concentracao_alertas,
  "resumo_alertas_por_modulo.csv",
  "^resumo_alertas_por_modulo_.*\\.csv$"
)

arquivo_resumo_regra <- arquivo_ou_mais_recente(
  pasta_concentracao_alertas,
  "resumo_alertas_por_regra.csv",
  "^resumo_alertas_por_regra_.*\\.csv$"
)

arquivo_resumo_regiao <- arquivo_ou_mais_recente(
  pasta_concentracao_alertas,
  "resumo_alertas_por_regiao.csv",
  "^resumo_alertas_por_regiao_.*\\.csv$"
)

arquivo_resumo_setor <- arquivo_ou_mais_recente(
  pasta_concentracao_alertas,
  "resumo_alertas_por_setor.csv",
  "^resumo_alertas_por_setor_.*\\.csv$"
)

arquivo_resumo_dr <- arquivo_ou_mais_recente(
  pasta_concentracao_alertas,
  "resumo_alertas_por_dr.csv",
  "^resumo_alertas_por_dr_.*\\.csv$"
)

arquivo_resumo_agente <- arquivo_ou_mais_recente(
  pasta_concentracao_alertas,
  "resumo_alertas_por_agente.csv",
  "^resumo_alertas_por_agente_.*\\.csv$"
)

arquivo_resumo_tablet <- arquivo_ou_mais_recente(
  pasta_concentracao_alertas,
  "resumo_alertas_por_tablet.csv",
  "^resumo_alertas_por_tablet_.*\\.csv$"
)

alertas_consolidados <- ler_csv_ou_vazio(arquivo_alertas_consolidados)
casos_prioritarios <- ler_csv_ou_vazio(arquivo_casos_prioritarios)
resumo_por_origem <- ler_csv_ou_vazio(arquivo_resumo_origem)
resumo_por_tipo <- ler_csv_ou_vazio(arquivo_resumo_tipo)
resumo_por_modulo <- ler_csv_ou_vazio(arquivo_resumo_modulo)
resumo_por_regra <- ler_csv_ou_vazio(arquivo_resumo_regra)
resumo_por_regiao <- ler_csv_ou_vazio(arquivo_resumo_regiao)
resumo_por_setor <- ler_csv_ou_vazio(arquivo_resumo_setor)
resumo_por_dr <- ler_csv_ou_vazio(arquivo_resumo_dr)
resumo_por_agente <- ler_csv_ou_vazio(arquivo_resumo_agente)
resumo_por_tablet <- ler_csv_ou_vazio(arquivo_resumo_tablet)

# ------------------------------------------------------------
# 4.1. Garantir colunas esperadas
# ------------------------------------------------------------
# Alguns resumos podem vir vazios ou sem todas as colunas esperadas,
# dependendo dos alertas encontrados no script 26. Esta padronização evita
# erro como: object 'COD_DR' not found.

resumo_por_origem <- garantir_colunas(
  resumo_por_origem,
  c("origem_arquivo_alerta", "alertas", "prioritarios", "criticos", "percentual_total")
)

resumo_por_tipo <- garantir_colunas(
  resumo_por_tipo,
  c("tipo_alerta", "gravidade_plausibilidade", "alertas", "prioritarios", "percentual_total")
)

resumo_por_modulo <- garantir_colunas(
  resumo_por_modulo,
  c("equipe_responsavel", "modulo", "alertas", "prioritarios", "criticos", "percentual_total")
)

resumo_por_regra <- garantir_colunas(
  resumo_por_regra,
  c("equipe_responsavel", "modulo", "nome_controle", "tipo_alerta", "gravidade_plausibilidade", "alertas", "prioritarios", "criticos", "percentual_total", "classificacao_concentracao")
)

resumo_por_regiao <- garantir_colunas(
  resumo_por_regiao,
  c("COD_REGIAO", "alertas", "prioritarios", "criticos", "percentual_total", "regras_distintas", "modulos_distintos", "classificacao_concentracao")
)

resumo_por_setor <- garantir_colunas(
  resumo_por_setor,
  c("COD_REGIAO", "COD_SETOR", "alertas", "prioritarios", "criticos", "percentual_total", "regras_distintas", "modulos_distintos")
)

resumo_por_dr <- garantir_colunas(
  resumo_por_dr,
  c("COD_REGIAO", "COD_SETOR", "COD_DR", "alertas", "prioritarios", "criticos", "percentual_total", "regras_distintas", "modulos_distintos", "classificacao_concentracao")
)

resumo_por_agente <- garantir_colunas(
  resumo_por_agente,
  c("agente", "alertas", "prioritarios", "criticos", "percentual_total", "regioes_distintas", "drs_distintos", "regras_distintas", "modulos_distintos", "classificacao_concentracao")
)

resumo_por_tablet <- garantir_colunas(
  resumo_por_tablet,
  c("tablet", "alertas", "prioritarios", "criticos", "percentual_total", "agentes_distintos", "drs_distintos", "regras_distintas", "modulos_distintos", "classificacao_concentracao")
)

if (nrow(alertas_consolidados) == 0) {
  warning("Nenhum alerta consolidado encontrado. Verifique se o script 26 foi executado corretamente.")
}


# ------------------------------------------------------------
# 5. Indicadores executivos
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

# Principal origem, módulo, regra, região, DR, agente e tablet.
principal_origem <- primeiro_valor(resumo_por_origem, "origem_arquivo_alerta", "NA")
principal_modulo <- primeiro_valor(resumo_por_modulo, "modulo", "NA")
principal_regra <- primeiro_valor(resumo_por_regra, "nome_controle", "NA")
principal_regiao <- primeiro_valor(resumo_por_regiao, "COD_REGIAO", "NA")
principal_dr <- primeiro_valor(resumo_por_dr, "COD_DR", "NA")
principal_agente <- primeiro_valor(resumo_por_agente, "agente", "NA")
principal_tablet <- primeiro_valor(resumo_por_tablet, "tablet", "NA")

sumario_executivo <- data.frame(
  indicador = c(
    "total_alertas",
    "total_alertas_prioritarios",
    "total_alertas_criticos",
    "total_alertas_atencao",
    "drs_com_alertas",
    "agentes_com_alertas",
    "tablets_com_alertas",
    "regras_com_alertas",
    "principal_origem_alerta",
    "principal_modulo_alerta",
    "principal_regra_alerta",
    "principal_regiao_alerta",
    "principal_dr_alerta",
    "principal_agente_alerta",
    "principal_tablet_alerta"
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
    principal_origem,
    principal_modulo,
    principal_regra,
    principal_regiao,
    principal_dr,
    principal_agente,
    principal_tablet
  ),
  stringsAsFactors = FALSE
)


# ------------------------------------------------------------
# 6. Preparar pauta diária da sala de veille
# ------------------------------------------------------------

pauta_dr <- if (nrow(resumo_por_dr) > 0) {
  resumo_por_dr %>%
    mutate(
      nivel_pauta = "DR",
      item_pauta = paste0("DR ", COD_DR, " - Região ", COD_REGIAO, " / Setor ", COD_SETOR),
      criterio = paste0("Alertas=", alertas, "; Prioritários=", prioritarios, "; Críticos=", criticos),
      acao_sugerida = ifelse(
        padronizar_num(criticos) > 0,
        "Verificar casos críticos e acionar supervisão de campo",
        ifelse(
          padronizar_num(prioritarios) > 0,
          "Revisar casos prioritários e orientar supervisor",
          "Monitorar concentração de alertas"
        )
      )
    ) %>%
    filter(
      padronizar_num(alertas) >= parametros_relatorio_diario$minimo_alertas_para_pauta_dr |
        padronizar_num(prioritarios) > 0 |
        padronizar_num(criticos) > 0
    ) %>%
    transmute(
      nivel_pauta,
      item_pauta,
      criterio,
      alertas = padronizar_num(alertas),
      prioritarios = padronizar_num(prioritarios),
      criticos = padronizar_num(criticos),
      acao_sugerida
    )
} else {
  data.frame()
}

pauta_agente <- if (nrow(resumo_por_agente) > 0) {
  resumo_por_agente %>%
    mutate(
      nivel_pauta = "Agente",
      item_pauta = paste0("Agente ", agente),
      criterio = paste0("Alertas=", alertas, "; Prioritários=", prioritarios, "; Críticos=", criticos),
      acao_sugerida = ifelse(
        padronizar_num(criticos) > 0,
        "Verificar padrão de preenchimento e acionar supervisor",
        ifelse(
          padronizar_num(alertas) >= parametros_relatorio_diario$minimo_alertas_para_pauta_agente,
          "Analisar concentração por módulo/regra e orientar recenseador",
          "Monitorar agente"
        )
      )
    ) %>%
    filter(
      agente != "NAO_IDENTIFICADO" &
        (
          padronizar_num(alertas) >= parametros_relatorio_diario$minimo_alertas_para_pauta_agente |
            padronizar_num(prioritarios) > 0 |
            padronizar_num(criticos) > 0
        )
    ) %>%
    transmute(
      nivel_pauta,
      item_pauta,
      criterio,
      alertas = padronizar_num(alertas),
      prioritarios = padronizar_num(prioritarios),
      criticos = padronizar_num(criticos),
      acao_sugerida
    )
} else {
  data.frame()
}

pauta_tablet <- if (nrow(resumo_por_tablet) > 0) {
  resumo_por_tablet %>%
    mutate(
      nivel_pauta = "Tablet",
      item_pauta = paste0("Tablet ", tablet),
      criterio = paste0("Alertas=", alertas, "; Prioritários=", prioritarios, "; Críticos=", criticos),
      acao_sugerida = ifelse(
        padronizar_num(criticos) > 0,
        "Verificar tablet, versão do app/XML e padrão de sincronização",
        ifelse(
          padronizar_num(alertas) >= parametros_relatorio_diario$minimo_alertas_para_pauta_tablet,
          "Verificar se há problema operacional concentrado no equipamento",
          "Monitorar tablet"
        )
      )
    ) %>%
    filter(
      tablet != "NAO_IDENTIFICADO" &
        (
          padronizar_num(alertas) >= parametros_relatorio_diario$minimo_alertas_para_pauta_tablet |
            padronizar_num(prioritarios) > 0 |
            padronizar_num(criticos) > 0
        )
    ) %>%
    transmute(
      nivel_pauta,
      item_pauta,
      criterio,
      alertas = padronizar_num(alertas),
      prioritarios = padronizar_num(prioritarios),
      criticos = padronizar_num(criticos),
      acao_sugerida
    )
} else {
  data.frame()
}

pauta_regra <- if (nrow(resumo_por_regra) > 0) {
  resumo_por_regra %>%
    mutate(
      nivel_pauta = "Regra",
      item_pauta = paste0(modulo, " - ", nome_controle),
      criterio = paste0("Alertas=", alertas, "; Prioritários=", prioritarios),
      criticos = if ("criticos" %in% names(.)) padronizar_num(criticos) else 0,
      acao_sugerida = ifelse(
        padronizar_num(alertas) >= parametros_relatorio_diario$minimo_alertas_para_pauta_regra,
        "Revisar regra com equipe temática e avaliar padrão territorial/operacional",
        "Monitorar regra"
      )
    ) %>%
    filter(
      padronizar_num(alertas) >= parametros_relatorio_diario$minimo_alertas_para_pauta_regra |
        padronizar_num(prioritarios) > 0
    ) %>%
    transmute(
      nivel_pauta,
      item_pauta,
      criterio,
      alertas = padronizar_num(alertas),
      prioritarios = padronizar_num(prioritarios),
      criticos = padronizar_num(criticos),
      acao_sugerida
    )
} else {
  data.frame()
}

pauta_diaria <- bind_rows(
  pauta_dr,
  pauta_agente,
  pauta_tablet,
  pauta_regra
) %>%
  arrange(desc(criticos), desc(prioritarios), desc(alertas), nivel_pauta, item_pauta) %>%
  head(parametros_relatorio_diario$max_itens_pauta)

if (nrow(pauta_diaria) == 0) {
  pauta_diaria <- data.frame(
    nivel_pauta = character(),
    item_pauta = character(),
    criterio = character(),
    alertas = numeric(),
    prioritarios = numeric(),
    criticos = numeric(),
    acao_sugerida = character(),
    stringsAsFactors = FALSE
  )
}


# ------------------------------------------------------------
# 7. Preparar tabelas principais para HTML
# ------------------------------------------------------------

top_n <- parametros_relatorio_diario$top_n_resumo_html

top_origem <- head(resumo_por_origem, top_n)
top_modulo <- head(resumo_por_modulo, top_n)
top_regra <- head(resumo_por_regra, top_n)
top_regiao <- head(resumo_por_regiao, top_n)
top_dr <- head(resumo_por_dr, top_n)
top_agente <- head(resumo_por_agente, top_n)
top_tablet <- head(resumo_por_tablet, top_n)
top_casos_prioritarios <- head(casos_prioritarios, parametros_relatorio_diario$limite_casos_prioritarios_html)


# ------------------------------------------------------------
# 8. Salvar saídas
# ------------------------------------------------------------

arquivo_sumario_executivo <- criar_nome_arquivo_local(pasta_relatorio_diario, "sumario_executivo_plausibilidade", "csv")
arquivo_pauta_diaria <- criar_nome_arquivo_local(pasta_relatorio_diario, "pauta_diaria_sala_veille", "csv")
arquivo_pauta_diaria_rds <- criar_nome_arquivo_local(pasta_relatorio_diario, "pauta_diaria_sala_veille", "rds")
arquivo_pacote_diario <- criar_nome_arquivo_local(pasta_relatorio_diario, "pacote_diario_plausibilidade", "rds")
arquivo_html_diario <- criar_nome_arquivo_local(pasta_relatorio_diario, "relatorio_diario_plausibilidade", "html")

salvar_csv_seguro_local(sumario_executivo, arquivo_sumario_executivo)
salvar_csv_seguro_local(pauta_diaria, arquivo_pauta_diaria)
salvar_rds_seguro_local(pauta_diaria, arquivo_pauta_diaria_rds)

pacote_diario <- list(
  id_execucao = id_execucao_plausibilidade,
  data_execucao = data_hora_execucao_plausibilidade,
  sumario_executivo = sumario_executivo,
  pauta_diaria = pauta_diaria,
  top_origem = top_origem,
  top_modulo = top_modulo,
  top_regra = top_regra,
  top_regiao = top_regiao,
  top_dr = top_dr,
  top_agente = top_agente,
  top_tablet = top_tablet,
  casos_prioritarios = top_casos_prioritarios,
  arquivos_entrada = list(
    alertas_consolidados = arquivo_alertas_consolidados,
    casos_prioritarios = arquivo_casos_prioritarios,
    resumo_origem = arquivo_resumo_origem,
    resumo_modulo = arquivo_resumo_modulo,
    resumo_regra = arquivo_resumo_regra,
    resumo_regiao = arquivo_resumo_regiao,
    resumo_dr = arquivo_resumo_dr,
    resumo_agente = arquivo_resumo_agente,
    resumo_tablet = arquivo_resumo_tablet
  )
)

salvar_rds_seguro_local(pacote_diario, arquivo_pacote_diario)


# ------------------------------------------------------------
# 9. Relatório HTML diário
# ------------------------------------------------------------

html_diario <- paste0(
  "<!DOCTYPE html>
<html lang='pt'>
<head>
<meta charset='UTF-8'>
<title>Relatório Diário de Plausibilidade - RGPH4</title>
", estilo_html_plausibilidade, "
</head>
<body>

<h1>Relatório Diário de Plausibilidade - RGPH4</h1>
<p class='subtitulo'>Execução: ", escapar_html_local(as.character(data_hora_execucao_plausibilidade)), " | ID: ", escapar_html_local(id_execucao_plausibilidade), "</p>

<div class='cards'>
  <div class='card problema'><div class='numero'>", total_alertas, "</div><div class='rotulo'>Alertas consolidados</div></div>
  <div class='card alerta'><div class='numero'>", total_prioritarios, "</div><div class='rotulo'>Alertas prioritários</div></div>
  <div class='card problema'><div class='numero'>", total_criticos, "</div><div class='rotulo'>Alertas críticos</div></div>
  <div class='card operacional'><div class='numero'>", total_drs, "</div><div class='rotulo'>DRs com alertas</div></div>
  <div class='card operacional'><div class='numero'>", total_agentes, "</div><div class='rotulo'>Agentes com alertas</div></div>
  <div class='card operacional'><div class='numero'>", total_tablets, "</div><div class='rotulo'>Tablets com alertas</div></div>
  <div class='card operacional'><div class='numero'>", total_regras, "</div><div class='rotulo'>Regras com alertas</div></div>
</div>

<div class='nota'>
Este relatório diário organiza os resultados de plausibilidade para apoiar a reunião da sala de veille. Ele consolida os alertas produzidos pelas rotinas anteriores e destaca onde há maior concentração territorial, operacional e temática.
</div>

<h2>Síntese executiva</h2>
<table>
  <tr><th>Indicador</th><th>Valor</th></tr>
  ", gerar_linhas_tabela_html_local(
    sumario_executivo,
    c("indicador", "valor"),
    "Nenhum indicador executivo disponível."
  ), "
</table>

<h2>Pauta diária sugerida para a sala de veille</h2>
<div class='acao'>
A pauta abaixo prioriza DRs, agentes, tablets e regras com maior concentração de alertas, presença de casos críticos ou alertas prioritários. A decisão final deve ser tomada pela coordenação da sala de veille.
</div>
<table>
  <tr><th>Nível</th><th>Item</th><th>Critério</th><th>Alertas</th><th>Prioritários</th><th>Críticos</th><th>Ação sugerida</th></tr>
  ", gerar_linhas_tabela_html_local(
    pauta_diaria,
    c("nivel_pauta", "item_pauta", "criterio", "alertas", "prioritarios", "criticos", "acao_sugerida"),
    "Nenhum item prioritário para pauta diária."
  ), "
</table>

<h2>Principais origens dos alertas</h2>
<table>
  <tr><th>Origem</th><th>Alertas</th><th>Prioritários</th><th>Críticos</th><th>% do total</th></tr>
  ", gerar_linhas_tabela_html_local(
    top_origem,
    c("origem_arquivo_alerta", "alertas", "prioritarios", "criticos", "percentual_total"),
    "Nenhum alerta por origem."
  ), "
</table>

<h2>Principais módulos com alertas</h2>
<table>
  <tr><th>Equipe</th><th>Módulo</th><th>Alertas</th><th>Prioritários</th><th>Críticos</th><th>% do total</th></tr>
  ", gerar_linhas_tabela_html_local(
    top_modulo,
    c("equipe_responsavel", "modulo", "alertas", "prioritarios", "criticos", "percentual_total"),
    "Nenhum alerta por módulo."
  ), "
</table>

<h2>Principais regras com alertas</h2>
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
<p class='subtitulo'>Mostrando no máximo ", parametros_relatorio_diario$limite_casos_prioritarios_html, " linhas. Para a lista completa, usar o CSV de casos prioritários gerado pelo script 26.</p>
<table>
  <tr>
    <th>Prioridade</th><th>Origem</th><th>Equipe</th><th>Módulo</th><th>Tipo</th><th>Controle</th><th>Região</th><th>Setor</th><th>DR</th><th>Agente</th><th>Tablet</th><th>Agregado</th><th>Indivíduo</th><th>Variáveis</th><th>Ação</th>
  </tr>
  ", gerar_linhas_tabela_html_local(
    top_casos_prioritarios,
    c("prioridade_num", "origem_arquivo_alerta", "equipe_responsavel", "modulo", "tipo_alerta", "nome_controle", "COD_REGIAO", "COD_SETOR", "COD_DR", "agente", "tablet", "AFA000", "INA000", "variavel_concernida", "acao_proposta"),
    "Nenhum caso prioritário encontrado."
  ), "
</table>

<h2>Arquivos gerados</h2>
<table>
  <tr><th>Produto</th><th>Arquivo</th></tr>
  <tr><td>Sumário executivo CSV</td><td>", escapar_html_local(arquivo_sumario_executivo), "</td></tr>
  <tr><td>Pauta diária CSV</td><td>", escapar_html_local(arquivo_pauta_diaria), "</td></tr>
  <tr><td>Pauta diária RDS</td><td>", escapar_html_local(arquivo_pauta_diaria_rds), "</td></tr>
  <tr><td>Pacote diário RDS</td><td>", escapar_html_local(arquivo_pacote_diario), "</td></tr>
  <tr><td>Relatório diário HTML</td><td>", escapar_html_local(arquivo_html_diario), "</td></tr>
</table>

<p class='rodape'>
Relatório gerado pela rotina 27_gerar_relatorio_diario_plausibilidade.R.
</p>

</body>
</html>"
)

writeLines(html_diario, arquivo_html_diario, useBytes = TRUE)


# ------------------------------------------------------------
# 10. Mensagem final
# ------------------------------------------------------------

if (isTRUE(opcoes_plausibilidade$mostrar_mensagens_console)) {
  cat("============================================================\n")
  cat("Relatório diário de plausibilidade gerado\n")
  cat("ID da execução:", id_execucao_plausibilidade, "\n")
  cat("Total de alertas:", total_alertas, "\n")
  cat("Alertas prioritários:", total_prioritarios, "\n")
  cat("Alertas críticos:", total_criticos, "\n")
  cat("Itens na pauta diária:", nrow(pauta_diaria), "\n")
  cat("Sumário executivo:", arquivo_sumario_executivo, "\n")
  cat("Pauta diária:", arquivo_pauta_diaria, "\n")
  cat("Relatório HTML:", arquivo_html_diario, "\n")
  cat("============================================================\n")
}
