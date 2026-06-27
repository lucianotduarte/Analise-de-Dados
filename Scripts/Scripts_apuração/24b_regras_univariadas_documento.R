# ============================================================
# 24b_regras_univariadas_documento.R
# RGPH4 - Regras univariadas adicionais previstas no documento da sala de veille
# ============================================================
# Objetivo:
# - Implementar, em rotina separada, as regras univariadas do documento
#   de especificação da sala de veille que não devem ficar no script 25;
# - Manter as regras multivariadas para o script 25;
# - Gerar alertas padronizados em CSV/RDS e relatório HTML.
#
# Regras univariadas tratadas neste script:
#   1. IDADE_POR_DATA_PLAUSIBILIDADE < 0
#      Nascimento após a data de referência.
#
#   2. IDADE_POR_DATA_PLAUSIBILIDADE >= 100
#      Idade calculada pela data de nascimento igual ou superior a 100 anos.
#
#   3. IND0081 >= 12
#      Idade declarada em meses inválida ou improvável, pois deveria estar entre 0 e 11.
#
#   4. IND0082 >= 100
#      Idade declarada em anos igual ou superior a 100 anos.
#
#   5. NASCIMENTOS_12M_TOTAL_PLAUS > 3
#      Número de nascimentos vivos nos últimos 12 meses superior a 3.
#
#   6. DATA_ULTIMO_FILHO_PLAUS >= 01/06/2026
#      Data de nascimento do último filho igual ou posterior à data de referência.
#
# Regras deixadas para o script 25:
# - idade x parentesco;
# - idade x documentos;
# - idade x frequência escolar;
# - idade x nível escolar;
# - alfabetização x escolaridade;
# - fecundidade por faixa etária da mulher;
# - consistência entre total de filhos e filhos por sexo;
# - consistência entre filhos nascidos vivos e sobreviventes;
# - data do último filho x nascimentos nos últimos 12 meses;
# - ocupação/CSP x escolaridade.
#
# Deve ser executado depois de:
#   20_configuracao_plausibilidade.R
#   21_preparar_base_validos_plausibilidade.R
#   22_criar_variaveis_derivadas_plausibilidade.R
#   22b_criar_indicador_idade_presumida.R
#   24_detectar_atipicos_univariados.R   # recomendado, mas não obrigatório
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

if (!exists("pasta_variaveis_derivadas")) {
  stop("Objeto 'pasta_variaveis_derivadas' não existe. Execute antes o script 20_configuracao_plausibilidade.R.")
}

if (!exists("pasta_atipicos_univariados")) {
  stop("Objeto 'pasta_atipicos_univariados' não existe. Execute antes o script 20_configuracao_plausibilidade.R.")
}

if (!exists("data_hora_execucao_plausibilidade")) {
  data_hora_execucao_plausibilidade <- Sys.time()
}

if (!exists("data_referencia_idade")) {
  data_referencia_idade <- as.Date("2026-06-01")
}

if (!dir.exists(pasta_atipicos_univariados)) {
  dir.create(pasta_atipicos_univariados, recursive = TRUE, showWarnings = FALSE)
}

if (!exists("estilo_html_plausibilidade")) {
  estilo_html_plausibilidade <- "<style>body{font-family:Arial;margin:28px;} table{border-collapse:collapse;width:100%;} th,td{border:1px solid #ddd;padding:6px;} th{background:#12355b;color:white;}</style>"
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


# ------------------------------------------------------------
# 3. Funções auxiliares
# ------------------------------------------------------------

if (!exists("campo_vazio")) {
  campo_vazio <- function(x) {
    is.na(x) | trimws(as.character(x)) == ""
  }
}

converter_numero_local <- function(x) {
  x <- trimws(as.character(x))
  x[campo_vazio(x)] <- NA
  x <- gsub(",", ".", x, fixed = TRUE)
  suppressWarnings(as.numeric(x))
}

get_chr <- function(df, coluna) {
  if (is.null(df) || nrow(df) == 0) return(character(0))
  if (coluna %in% names(df)) return(as.character(df[[coluna]]))
  rep(NA_character_, nrow(df))
}

get_num <- function(df, coluna) {
  converter_numero_local(get_chr(df, coluna))
}

get_field <- function(df, ids, candidatos) {
  candidatos <- candidatos[candidatos %in% names(df)]
  if (length(candidatos) == 0) return(rep("", length(ids)))
  
  resultado <- rep("", length(ids))
  for (campo in candidatos) {
    valor <- as.character(df[[campo]][ids])
    idx <- campo_vazio(resultado) & !campo_vazio(valor)
    resultado[idx] <- valor[idx]
  }
  resultado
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
  file.path(
    pasta,
    paste0(prefixo, ".", extensao)
  )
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

obter_arquivo_mais_recente_local <- function(pasta, padrao) {
  arquivos <- list.files(path = pasta, pattern = padrao, full.names = TRUE)
  if (length(arquivos) == 0) return(NA_character_)
  arquivos[which.max(file.info(arquivos)$mtime)]
}

prioridade_por_gravidade <- function(gravidade) {
  dplyr::case_when(
    gravidade == "Crítico de plausibilidade" ~ 1L,
    gravidade == "Prioritário" ~ 2L,
    gravidade == "Atenção" ~ 3L,
    TRUE ~ 4L
  )
}

montar_valores_observados <- function(df, ids, variaveis) {
  variaveis_existentes <- variaveis[variaveis %in% names(df)]
  if (length(variaveis_existentes) == 0) return(rep("", length(ids)))
  
  sapply(ids, function(i) {
    paste(
      sapply(variaveis_existentes, function(v) {
        paste0(v, "=", as.character(df[[v]][i]))
      }),
      collapse = " | "
    )
  })
}

criar_alertas_vazio_local <- function() {
  colunas <- c(
    "id_execucao", "data_execucao", "equipe_responsavel", "modulo",
    "tipo_alerta", "nome_controle", "variavel_concernida", "valores_observados",
    "unidade_analise", "COD_REGIAO", "COD_SETOR", "COD_ZONA_CONTROLE", "COD_DR",
    "COD_LOC", "EDA000", "ALA000", "AFA000", "INA000", "IND0010",
    "EMA000", "MOA000", "agente", "controlador", "tablet", "versao_app",
    "versao_xml", "data_sincronizacao", "gravidade_plausibilidade", "prioridade",
    "acao_proposta", "status_alerta", "observacao_tecnica",
    "valor_numerico", "limiar_usado", "metodo_limiar"
  )
  
  as.data.frame(
    setNames(replicate(length(colunas), character(0), simplify = FALSE), colunas),
    stringsAsFactors = FALSE
  )
}

alertas_univariados_documento <- criar_alertas_vazio_local()

regras_univariadas_documento <- data.frame(
  nome_controle = character(),
  modulo = character(),
  equipe_responsavel = character(),
  variavel_concernida = character(),
  limiar = character(),
  sentido = character(),
  registros_validos = integer(),
  alertas = integer(),
  status = character(),
  observacao = character(),
  stringsAsFactors = FALSE
)

registrar_regra <- function(nome_controle, modulo, equipe, variavel, limiar, sentido,
                            registros_validos, alertas, status = "Executada", observacao = "") {
  regras_univariadas_documento <<- bind_rows(
    regras_univariadas_documento,
    data.frame(
      nome_controle = nome_controle,
      modulo = modulo,
      equipe_responsavel = equipe,
      variavel_concernida = variavel,
      limiar = as.character(limiar),
      sentido = sentido,
      registros_validos = as.integer(registros_validos),
      alertas = as.integer(alertas),
      status = status,
      observacao = observacao,
      stringsAsFactors = FALSE
    )
  )
}

adicionar_alertas <- function(df, ids, x, limiar, metodo, modulo, equipe,
                              unidade_analise, nome_controle, variavel,
                              variaveis_contexto = character(),
                              gravidade = "Atenção",
                              acao = "Revisar centralmente",
                              observacao = "Regra univariada do documento da sala de veille.") {
  
  ids <- ids[!is.na(ids)]
  if (length(ids) == 0) return(NULL)
  
  variaveis_alerta <- unique(c(variavel, variaveis_contexto))
  
  novas <- data.frame(
    id_execucao = rep(id_execucao_plausibilidade, length(ids)),
    data_execucao = rep(as.character(data_hora_execucao_plausibilidade), length(ids)),
    equipe_responsavel = rep(equipe, length(ids)),
    modulo = rep(modulo, length(ids)),
    tipo_alerta = rep("Atípico univariado - documento", length(ids)),
    nome_controle = rep(nome_controle, length(ids)),
    variavel_concernida = rep(variavel, length(ids)),
    valores_observados = montar_valores_observados(df, ids, variaveis_alerta),
    unidade_analise = rep(unidade_analise, length(ids)),
    COD_REGIAO = get_field(df, ids, c("COD_REGIAO", "AG_COD_REGIAO", "AL_COD_REGIAO", "ED_COD_REGIAO")),
    COD_SETOR = get_field(df, ids, c("COD_SETOR", "AG_COD_SETOR", "AL_COD_SETOR", "ED_COD_SETOR")),
    COD_ZONA_CONTROLE = get_field(df, ids, c("COD_ZONA_CONTROLE", "COD_ZC", "ZONA_CONTROLE")),
    COD_DR = get_field(df, ids, c("COD_DR", "AG_COD_DR", "AL_COD_DR", "ED_COD_DR")),
    COD_LOC = get_field(df, ids, c("COD_LOC", "AG_COD_LOC", "AL_COD_LOC", "ED_COD_LOC")),
    EDA000 = get_field(df, ids, c("EDA000", "AG_EDA000", "AL_EDA000")),
    ALA000 = get_field(df, ids, c("ALA000", "AG_ALA000")),
    AFA000 = get_field(df, ids, c("AFA000")),
    INA000 = get_field(df, ids, c("INA000")),
    IND0010 = get_field(df, ids, c("IND0010")),
    EMA000 = get_field(df, ids, c("EMA000")),
    MOA000 = get_field(df, ids, c("MOA000")),
    agente = get_field(df, ids, c("agente", "RECENSEADOR", "ID_RECENSEADOR", "COD_RECENSEADOR", "AGENTE", "ID_AGENTE", "USER", "USERNAME")),
    controlador = get_field(df, ids, c("controlador", "CONTROLADOR", "ID_CONTROLADOR", "COD_CONTROLADOR")),
    tablet = get_field(df, ids, c("tablet", "TABLET", "ID_TABLET", "TABLET_ID", "DEVICE", "DEVICE_ID", "IMEI")),
    versao_app = get_field(df, ids, c("versao_app", "APP_VERSION", "VERSAO_APP", "VERSAO_APK", "APK_VERSION")),
    versao_xml = get_field(df, ids, c("versao_xml", "XML_VERSION", "VERSAO_XML", "QUESTIONARIO_VERSION", "VERSAO_QUESTIONARIO")),
    data_sincronizacao = get_field(df, ids, c("data_sincronizacao", "DATA_SYNC", "DATA_SINCRONIZACAO", "DT_SYNC", "SYNC_DATE", "TIMESTAMP", "UPDATED_AT")),
    gravidade_plausibilidade = rep(gravidade, length(ids)),
    prioridade = rep(as.character(prioridade_por_gravidade(gravidade)), length(ids)),
    acao_proposta = rep(acao, length(ids)),
    status_alerta = rep("Novo", length(ids)),
    observacao_tecnica = rep(observacao, length(ids)),
    valor_numerico = as.character(x[ids]),
    limiar_usado = as.character(limiar),
    metodo_limiar = rep(metodo, length(ids)),
    stringsAsFactors = FALSE
  )
  
  alertas_univariados_documento <<- bind_rows(alertas_univariados_documento, novas)
}

aplicar_regra_numeric <- function(df, variavel, operador, limiar, nome_controle,
                                  modulo, equipe, unidade_analise,
                                  variaveis_contexto = character(),
                                  gravidade = "Atenção",
                                  acao = "Revisar centralmente",
                                  observacao = "Regra univariada do documento.") {
  
  if (is.null(df) || nrow(df) == 0) {
    registrar_regra(nome_controle, modulo, equipe, variavel, limiar, operador, 0, 0, "Não executada", "Base vazia.")
    return(NULL)
  }
  
  if (!(variavel %in% names(df))) {
    registrar_regra(nome_controle, modulo, equipe, variavel, limiar, operador, 0, 0, "Não executada", paste0("Variável ", variavel, " ausente."))
    return(NULL)
  }
  
  x <- get_num(df, variavel)
  validos <- sum(!is.na(x))
  
  cond <- rep(FALSE, length(x))
  
  if (operador == "<")  cond <- !is.na(x) & x < limiar
  if (operador == "<=") cond <- !is.na(x) & x <= limiar
  if (operador == ">")  cond <- !is.na(x) & x > limiar
  if (operador == ">=") cond <- !is.na(x) & x >= limiar
  if (operador == "==") cond <- !is.na(x) & x == limiar
  if (operador == "!=") cond <- !is.na(x) & x != limiar
  
  ids <- which(cond)
  
  adicionar_alertas(
    df = df,
    ids = ids,
    x = x,
    limiar = paste0(operador, " ", limiar),
    metodo = "limiar_documento",
    modulo = modulo,
    equipe = equipe,
    unidade_analise = unidade_analise,
    nome_controle = nome_controle,
    variavel = variavel,
    variaveis_contexto = variaveis_contexto,
    gravidade = gravidade,
    acao = acao,
    observacao = observacao
  )
  
  registrar_regra(
    nome_controle = nome_controle,
    modulo = modulo,
    equipe = equipe,
    variavel = variavel,
    limiar = paste0(operador, " ", limiar),
    sentido = operador,
    registros_validos = validos,
    alertas = length(ids),
    status = "Executada",
    observacao = observacao
  )
}

parse_data_flexivel <- function(x) {
  x <- trimws(as.character(x))
  x[campo_vazio(x)] <- NA_character_
  
  # Primeiro tenta ISO yyyy-mm-dd.
  d <- suppressWarnings(as.Date(x))
  
  # Depois tenta dd/mm/yyyy.
  idx <- is.na(d) & !is.na(x)
  if (any(idx)) {
    d[idx] <- suppressWarnings(as.Date(x[idx], format = "%d/%m/%Y"))
  }
  
  # Depois tenta yyyyMMdd.
  idx <- is.na(d) & !is.na(x)
  if (any(idx)) {
    d[idx] <- suppressWarnings(as.Date(x[idx], format = "%Y%m%d"))
  }
  
  d
}

criar_data_ultimo_filho <- function(df) {
  
  if (is.null(df) || nrow(df) == 0) return(as.Date(character(0)))
  
  # A base pode ter a data completa em IND0521 ou componentes em IND052A/B/C.
  if ("IND0521" %in% names(df)) {
    data1 <- parse_data_flexivel(df$IND0521)
  } else {
    data1 <- rep(as.Date(NA), nrow(df))
  }
  
  dia <- get_num(df, "IND052A")
  mes <- get_num(df, "IND052B")
  ano <- get_num(df, "IND052C")
  
  data_txt <- ifelse(
    is.na(dia) | is.na(mes) | is.na(ano),
    NA_character_,
    sprintf("%04d-%02d-%02d", as.integer(ano), as.integer(mes), as.integer(dia))
  )
  
  data2 <- suppressWarnings(as.Date(data_txt))
  
  resultado <- data1
  idx <- is.na(resultado) & !is.na(data2)
  resultado[idx] <- data2[idx]
  
  resultado
}


# ------------------------------------------------------------
# 4. Carregar bases derivadas
# ------------------------------------------------------------

if (exists("bases_plausibilidade_derivadas")) {
  bases_derivadas <- bases_plausibilidade_derivadas
} else {
  
  arquivo_bases_derivadas <- file.path(
    pasta_variaveis_derivadas,
    "bases_plausibilidade_derivadas_com_indicador_idade_presumida_lista.rds"
  )
  
  if (!file.exists(arquivo_bases_derivadas)) {
    arquivo_bases_derivadas <- file.path(
      pasta_variaveis_derivadas,
      "bases_plausibilidade_derivadas_lista.rds"
    )
  }
  
  if (!file.exists(arquivo_bases_derivadas)) {
    arquivo_bases_derivadas <- obter_arquivo_mais_recente_local(
      pasta_variaveis_derivadas,
      "^bases_plausibilidade_derivadas.*_lista_.*\\.rds$"
    )
  }
  
  if (is.na(arquivo_bases_derivadas) || !file.exists(arquivo_bases_derivadas)) {
    stop("Lista de bases derivadas não encontrada. Execute antes os scripts 22 e 22b.")
  }
  
  bases_derivadas <- readRDS(arquivo_bases_derivadas)
}

individuo_df <- if ("individuo" %in% names(bases_derivadas)) as.data.frame(bases_derivadas$individuo, stringsAsFactors = FALSE) else data.frame()

if (nrow(individuo_df) == 0) {
  stop("Base de indivíduo derivada vazia. Não há registros para aplicar as regras univariadas do documento.")
}

# Garante a existência do total de nascimentos nos últimos 12 meses.
if (!("NASCIMENTOS_12M_TOTAL_PLAUS" %in% names(individuo_df))) {
  if (all(c("IND0514", "IND0515") %in% names(individuo_df))) {
    individuo_df$NASCIMENTOS_12M_TOTAL_PLAUS <- get_num(individuo_df, "IND0514") + get_num(individuo_df, "IND0515")
  } else {
    individuo_df$NASCIMENTOS_12M_TOTAL_PLAUS <- NA_real_
  }
}

# Garante a existência da data do último filho para avaliação univariada.
individuo_df$DATA_ULTIMO_FILHO_PLAUS <- criar_data_ultimo_filho(individuo_df)
individuo_df$DATA_ULTIMO_FILHO_NUM_PLAUS <- as.numeric(individuo_df$DATA_ULTIMO_FILHO_PLAUS)
limiar_data_referencia_num <- as.numeric(data_referencia_idade)


# ------------------------------------------------------------
# 5. Aplicar regras univariadas do documento
# ------------------------------------------------------------

aplicar_regra_numeric(
  df = individuo_df,
  variavel = "IDADE_POR_DATA_PLAUSIBILIDADE",
  operador = "<",
  limiar = 0,
  nome_controle = "Nascimento após a data de referência",
  modulo = "individuo_demografia",
  equipe = "C",
  unidade_analise = "individuo",
  variaveis_contexto = c("IND0071", "IND0072", "IND0073", "DATA_NASCIMENTO_PLAUSIBILIDADE", "AFA000", "IND0010"),
  gravidade = "Crítico de plausibilidade",
  acao = "Verificar com supervisor",
  observacao = "Regra do documento: se idade_exata < 0, o nascimento está após a data de referência."
)

aplicar_regra_numeric(
  df = individuo_df,
  variavel = "IDADE_POR_DATA_PLAUSIBILIDADE",
  operador = ">=",
  limiar = 100,
  nome_controle = "Idade por data de nascimento de 100 anos ou mais",
  modulo = "individuo_demografia",
  equipe = "C",
  unidade_analise = "individuo",
  variaveis_contexto = c("IND0071", "IND0072", "IND0073", "DATA_NASCIMENTO_PLAUSIBILIDADE", "IDADE_REVOLU_PLAUSIBILIDADE", "AFA000", "IND0010"),
  gravidade = "Prioritário",
  acao = "Verificar com supervisor",
  observacao = "Regra do documento: se idade_exata >= 100, criar alerta de idade muito alta."
)

aplicar_regra_numeric(
  df = individuo_df,
  variavel = "IND0081",
  operador = ">=",
  limiar = 12,
  nome_controle = "Idade declarada em meses igual ou superior a 12",
  modulo = "individuo_demografia",
  equipe = "C",
  unidade_analise = "individuo",
  variaveis_contexto = c("IND0080", "IND0082", "IDADE_REVOLU_PLAUSIBILIDADE", "INDICADOR_IDADE_OBTIDA_POR", "AFA000", "IND0010"),
  gravidade = "Crítico de plausibilidade",
  acao = "Verificar com supervisor",
  observacao = "Regra do documento: IND0081 é idade em meses e deve estar entre 0 e 11; se IND0081 >= 12, gerar alerta."
)

aplicar_regra_numeric(
  df = individuo_df,
  variavel = "IND0082",
  operador = ">=",
  limiar = 100,
  nome_controle = "Idade declarada em anos de 100 anos ou mais",
  modulo = "individuo_demografia",
  equipe = "C",
  unidade_analise = "individuo",
  variaveis_contexto = c("IND0080", "IND0081", "IDADE_REVOLU_PLAUSIBILIDADE", "INDICADOR_IDADE_OBTIDA_POR", "AFA000", "IND0010"),
  gravidade = "Prioritário",
  acao = "Verificar com supervisor",
  observacao = "Regra do documento: se IND0082 >= 100, gerar alerta de idade declarada muito alta."
)

aplicar_regra_numeric(
  df = individuo_df,
  variavel = "NASCIMENTOS_12M_TOTAL_PLAUS",
  operador = ">",
  limiar = 3,
  nome_controle = "Nascimentos vivos nos últimos 12 meses superior a 3",
  modulo = "individuo_fecundidade",
  equipe = "D",
  unidade_analise = "individuo",
  variaveis_contexto = c("IND0030", "IDADE_REVOLU_PLAUSIBILIDADE", "IND0513", "IND0514", "IND0515", "AFA000", "IND0010"),
  gravidade = "Prioritário",
  acao = "Revisar centralmente",
  observacao = "Regra do documento: se IN_113B_FEMALE + IN_113B_MALE > 3, gerar alerta."
)

aplicar_regra_numeric(
  df = individuo_df,
  variavel = "DATA_ULTIMO_FILHO_NUM_PLAUS",
  operador = ">=",
  limiar = limiar_data_referencia_num,
  nome_controle = "Data do último filho igual ou posterior à data de referência",
  modulo = "individuo_fecundidade",
  equipe = "D",
  unidade_analise = "individuo",
  variaveis_contexto = c("IND0480", "IND0520", "IND0521", "IND052A", "IND052B", "IND052C", "DATA_ULTIMO_FILHO_PLAUS", "AFA000", "IND0010"),
  gravidade = "Prioritário",
  acao = "Revisar centralmente",
  observacao = "Regra do documento: se a data do último filho nascido vivo for >= 01/06/2026, gerar alerta."
)


# ------------------------------------------------------------
# 6. Preparar resumos
# ------------------------------------------------------------

if (nrow(alertas_univariados_documento) > 0) {
  alertas_univariados_documento <- alertas_univariados_documento %>%
    mutate(
      prioridade = as.integer(prioridade),
      prioridade = ifelse(is.na(prioridade), prioridade_por_gravidade(gravidade_plausibilidade), prioridade),
      valor_numerico = suppressWarnings(as.numeric(valor_numerico)),
      limiar_usado = as.character(limiar_usado)
    ) %>%
    arrange(prioridade, equipe_responsavel, modulo, nome_controle, desc(valor_numerico))
}

resumo_univariadas_documento <- alertas_univariados_documento %>%
  group_by(equipe_responsavel, modulo, nome_controle, variavel_concernida, gravidade_plausibilidade, prioridade) %>%
  summarise(alertas = n(), .groups = "drop") %>%
  arrange(prioridade, desc(alertas), equipe_responsavel, modulo)

if (nrow(resumo_univariadas_documento) == 0) {
  resumo_univariadas_documento <- data.frame(
    equipe_responsavel = character(), modulo = character(), nome_controle = character(),
    variavel_concernida = character(), gravidade_plausibilidade = character(),
    prioridade = integer(), alertas = integer(), stringsAsFactors = FALSE
  )
}

resumo_univariadas_por_regiao <- alertas_univariados_documento %>%
  filter(!campo_vazio(COD_REGIAO)) %>%
  group_by(COD_REGIAO, equipe_responsavel, modulo) %>%
  summarise(alertas = n(), .groups = "drop") %>%
  arrange(desc(alertas), COD_REGIAO, equipe_responsavel)

if (nrow(resumo_univariadas_por_regiao) == 0) {
  resumo_univariadas_por_regiao <- data.frame(
    COD_REGIAO = character(), equipe_responsavel = character(), modulo = character(),
    alertas = integer(), stringsAsFactors = FALSE
  )
}

resumo_univariadas_por_dr <- alertas_univariados_documento %>%
  filter(!campo_vazio(COD_DR)) %>%
  group_by(COD_REGIAO, COD_SETOR, COD_DR, equipe_responsavel, modulo) %>%
  summarise(alertas = n(), .groups = "drop") %>%
  arrange(desc(alertas), COD_REGIAO, COD_SETOR, COD_DR)

if (nrow(resumo_univariadas_por_dr) == 0) {
  resumo_univariadas_por_dr <- data.frame(
    COD_REGIAO = character(), COD_SETOR = character(), COD_DR = character(),
    equipe_responsavel = character(), modulo = character(), alertas = integer(),
    stringsAsFactors = FALSE
  )
}

resumo_univariadas_por_agente <- alertas_univariados_documento %>%
  filter(!campo_vazio(agente)) %>%
  group_by(agente, equipe_responsavel, modulo) %>%
  summarise(alertas = n(), .groups = "drop") %>%
  arrange(desc(alertas), agente)

if (nrow(resumo_univariadas_por_agente) == 0) {
  resumo_univariadas_por_agente <- data.frame(
    agente = character(), equipe_responsavel = character(), modulo = character(),
    alertas = integer(), stringsAsFactors = FALSE
  )
}


# ------------------------------------------------------------
# Observação: os nomes dos arquivos de saída abaixo são fixos.
# O id_execucao_plausibilidade pode continuar nas tabelas, mas não
# deve ser acrescentado aos nomes dos outputs.
# ------------------------------------------------------------

# ------------------------------------------------------------
# 7. Salvar saídas
# ------------------------------------------------------------

arquivo_alertas_univariadas_doc <- criar_nome_arquivo_local(pasta_atipicos_univariados, "alertas_univariadas_documento", "csv")
arquivo_alertas_univariadas_doc_rds <- criar_nome_arquivo_local(pasta_atipicos_univariados, "alertas_univariadas_documento", "rds")
arquivo_resumo_univariadas_doc <- criar_nome_arquivo_local(pasta_atipicos_univariados, "resumo_univariadas_documento", "csv")
arquivo_regras_univariadas_doc <- criar_nome_arquivo_local(pasta_atipicos_univariados, "regras_univariadas_documento_executadas", "csv")
arquivo_resumo_regiao <- criar_nome_arquivo_local(pasta_atipicos_univariados, "resumo_univariadas_documento_por_regiao", "csv")
arquivo_resumo_dr <- criar_nome_arquivo_local(pasta_atipicos_univariados, "resumo_univariadas_documento_por_dr", "csv")
arquivo_resumo_agente <- criar_nome_arquivo_local(pasta_atipicos_univariados, "resumo_univariadas_documento_por_agente", "csv")
arquivo_individuo_univariadas_rds <- criar_nome_arquivo_local(pasta_atipicos_univariados, "base_individuo_com_variaveis_univariadas_documento", "rds")
arquivo_html_univariadas_doc <- criar_nome_arquivo_local(pasta_atipicos_univariados, "relatorio_univariadas_documento", "html")

salvar_csv_seguro_local(alertas_univariados_documento, arquivo_alertas_univariadas_doc)
salvar_rds_seguro_local(alertas_univariados_documento, arquivo_alertas_univariadas_doc_rds)
salvar_csv_seguro_local(resumo_univariadas_documento, arquivo_resumo_univariadas_doc)
salvar_csv_seguro_local(regras_univariadas_documento, arquivo_regras_univariadas_doc)
salvar_csv_seguro_local(resumo_univariadas_por_regiao, arquivo_resumo_regiao)
salvar_csv_seguro_local(resumo_univariadas_por_dr, arquivo_resumo_dr)
salvar_csv_seguro_local(resumo_univariadas_por_agente, arquivo_resumo_agente)
salvar_rds_seguro_local(individuo_df, arquivo_individuo_univariadas_rds)


# ------------------------------------------------------------
# 8. Relatório HTML
# ------------------------------------------------------------

total_alertas <- nrow(alertas_univariados_documento)
total_prioritarios <- sum(alertas_univariados_documento$gravidade_plausibilidade %in% c("Prioritário", "Crítico de plausibilidade"), na.rm = TRUE)
total_regras_executadas <- sum(regras_univariadas_documento$status == "Executada", na.rm = TRUE)
total_regras_nao_executadas <- sum(regras_univariadas_documento$status != "Executada", na.rm = TRUE)
total_modulos <- length(unique(alertas_univariados_documento$modulo[!campo_vazio(alertas_univariados_documento$modulo)]))
total_regioes <- length(unique(alertas_univariados_documento$COD_REGIAO[!campo_vazio(alertas_univariados_documento$COD_REGIAO)]))

top_alertas <- head(alertas_univariados_documento, opcoes_plausibilidade$limite_linhas_listagem_html)
top_dr <- head(resumo_univariadas_por_dr, 30)
top_agente <- head(resumo_univariadas_por_agente, 30)

html_univariadas_doc <- paste0(
  "<!DOCTYPE html>
<html lang='pt'>
<head>
<meta charset='UTF-8'>
<title>Regras Univariadas do Documento - RGPH4</title>
", estilo_html_plausibilidade, "
</head>
<body>

<h1>Regras Univariadas do Documento da Sala de Veille - RGPH4</h1>
<p class='subtitulo'>Execução: ", escapar_html_local(as.character(data_hora_execucao_plausibilidade)), " | ID: ", escapar_html_local(id_execucao_plausibilidade), "</p>

<div class='cards'>
  <div class='card problema'><div class='numero'>", total_alertas, "</div><div class='rotulo'>Alertas univariados</div></div>
  <div class='card alerta'><div class='numero'>", total_prioritarios, "</div><div class='rotulo'>Alertas prioritários/críticos</div></div>
  <div class='card'><div class='numero'>", total_regras_executadas, "</div><div class='rotulo'>Regras executadas</div></div>
  <div class='card alerta'><div class='numero'>", total_regras_nao_executadas, "</div><div class='rotulo'>Regras não executadas</div></div>
  <div class='card operacional'><div class='numero'>", total_modulos, "</div><div class='rotulo'>Módulos com alerta</div></div>
  <div class='card operacional'><div class='numero'>", total_regioes, "</div><div class='rotulo'>Regiões com alerta</div></div>
</div>

<div class='nota'>
Este relatório aplica apenas regras univariadas adicionais previstas no documento da sala de veille. As regras que dependem de combinação entre idade, sexo, parentesco, escolaridade, fecundidade e outras variáveis ficam reservadas para o script 25.
</div>

<h2>Resumo por regra</h2>
<table>
  <tr><th>Equipe</th><th>Módulo</th><th>Controle</th><th>Variável</th><th>Gravidade</th><th>Prioridade</th><th>Alertas</th></tr>
  ", gerar_linhas_tabela_html_local(
    resumo_univariadas_documento,
    c("equipe_responsavel", "modulo", "nome_controle", "variavel_concernida", "gravidade_plausibilidade", "prioridade", "alertas"),
    "Nenhum alerta univariado encontrado."
  ), "
</table>

<h2>Regras executadas</h2>
<table>
  <tr><th>Controle</th><th>Módulo</th><th>Equipe</th><th>Variável</th><th>Limiar</th><th>Registros válidos</th><th>Alertas</th><th>Status</th><th>Observação</th></tr>
  ", gerar_linhas_tabela_html_local(
    regras_univariadas_documento,
    c("nome_controle", "modulo", "equipe_responsavel", "variavel_concernida", "limiar", "registros_validos", "alertas", "status", "observacao"),
    "Nenhuma regra registrada."
  ), "
</table>

<h2>Resumo por região</h2>
<table>
  <tr><th>Região</th><th>Equipe</th><th>Módulo</th><th>Alertas</th></tr>
  ", gerar_linhas_tabela_html_local(
    resumo_univariadas_por_regiao,
    c("COD_REGIAO", "equipe_responsavel", "modulo", "alertas"),
    "Nenhum alerta por região."
  ), "
</table>

<h2>Ranking por DR</h2>
<table>
  <tr><th>Região</th><th>Setor</th><th>DR</th><th>Equipe</th><th>Módulo</th><th>Alertas</th></tr>
  ", gerar_linhas_tabela_html_local(
    top_dr,
    c("COD_REGIAO", "COD_SETOR", "COD_DR", "equipe_responsavel", "modulo", "alertas"),
    "Nenhum alerta por DR."
  ), "
</table>

<h2>Ranking por agente</h2>
<table>
  <tr><th>Agente</th><th>Equipe</th><th>Módulo</th><th>Alertas</th></tr>
  ", gerar_linhas_tabela_html_local(
    top_agente,
    c("agente", "equipe_responsavel", "modulo", "alertas"),
    "Nenhum alerta por agente."
  ), "
</table>

<h2>Alertas detalhados</h2>
<p class='subtitulo'>Mostrando no máximo ", opcoes_plausibilidade$limite_linhas_listagem_html, " linhas. Para a lista completa, usar o CSV detalhado.</p>
<table>
  <tr>
    <th>Prioridade</th><th>Equipe</th><th>Módulo</th><th>Controle</th><th>Região</th><th>Setor</th><th>DR</th><th>Agregado</th><th>Indivíduo</th><th>Variável</th><th>Valor</th><th>Limiar</th><th>Ação proposta</th>
  </tr>
  ", gerar_linhas_tabela_html_local(
    top_alertas,
    c("prioridade", "equipe_responsavel", "modulo", "nome_controle", "COD_REGIAO", "COD_SETOR", "COD_DR", "AFA000", "INA000", "variavel_concernida", "valor_numerico", "limiar_usado", "acao_proposta"),
    "Nenhum alerta detalhado."
  ), "
</table>

<h2>Arquivos gerados</h2>
<table>
  <tr><th>Produto</th><th>Arquivo</th></tr>
  <tr><td>Alertas detalhados CSV</td><td>", escapar_html_local(arquivo_alertas_univariadas_doc), "</td></tr>
  <tr><td>Alertas detalhados RDS</td><td>", escapar_html_local(arquivo_alertas_univariadas_doc_rds), "</td></tr>
  <tr><td>Resumo por regra CSV</td><td>", escapar_html_local(arquivo_resumo_univariadas_doc), "</td></tr>
  <tr><td>Regras executadas CSV</td><td>", escapar_html_local(arquivo_regras_univariadas_doc), "</td></tr>
  <tr><td>Resumo por região CSV</td><td>", escapar_html_local(arquivo_resumo_regiao), "</td></tr>
  <tr><td>Resumo por DR CSV</td><td>", escapar_html_local(arquivo_resumo_dr), "</td></tr>
  <tr><td>Resumo por agente CSV</td><td>", escapar_html_local(arquivo_resumo_agente), "</td></tr>
  <tr><td>Base indivíduo com variáveis auxiliares RDS</td><td>", escapar_html_local(arquivo_individuo_univariadas_rds), "</td></tr>
  <tr><td>Relatório HTML</td><td>", escapar_html_local(arquivo_html_univariadas_doc), "</td></tr>
</table>

<p class='rodape'>
Relatório gerado pela rotina 24b_regras_univariadas_documento.R.
</p>

</body>
</html>"
)

writeLines(html_univariadas_doc, arquivo_html_univariadas_doc, useBytes = TRUE)


# ------------------------------------------------------------
# 9. Mensagem final
# ------------------------------------------------------------

if (isTRUE(opcoes_plausibilidade$mostrar_mensagens_console)) {
  cat("============================================================\n")
  cat("Regras univariadas adicionais do documento concluídas\n")
  cat("ID da execução:", id_execucao_plausibilidade, "\n")
  cat("Total de alertas:", total_alertas, "\n")
  cat("Alertas prioritários/críticos:", total_prioritarios, "\n")
  cat("Regras executadas:", total_regras_executadas, "\n")
  cat("Regras não executadas:", total_regras_nao_executadas, "\n")
  cat("Alertas CSV:", arquivo_alertas_univariadas_doc, "\n")
  cat("Relatório HTML:", arquivo_html_univariadas_doc, "\n")
  cat("============================================================\n")
}
