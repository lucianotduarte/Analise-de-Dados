# ============================================================
# 25b_detectar_combinacoes_estranhas_parte2.R
# RGPH4 - Detecção de combinações estranhas / regras bivariadas - Parte 2
# ============================================================
# Objetivo:
# - Aplicar as regras bivariadas e multivariadas do documento
#   Specification_controles_salle_de_veille_RGPH mk que ficaram fora do script 25;
# - O script 25 fica limitado até idade x nível escolar frequentado/atingido;
# - Este script 25b trata os pontos seguintes:
#     7. Alfabetização x escolaridade;
#     8. Profissão/CSP x escolaridade;
#     9. Fecundidade x idade da mulher;
#    10. Coerência entre totais de filhos, filhos por sexo e sobreviventes;
#    11. Nascimentos nos últimos 12 meses x data do último filho.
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

if (!exists("pasta_variaveis_derivadas")) {
  stop("Objeto 'pasta_variaveis_derivadas' não existe. Execute antes o script 20_configuracao_plausibilidade.R.")
}

if (!exists("pasta_combinacoes_estranhas")) {
  stop("Objeto 'pasta_combinacoes_estranhas' não existe. Execute antes o script 20_configuracao_plausibilidade.R.")
}

if (!exists("data_hora_execucao_plausibilidade")) {
  data_hora_execucao_plausibilidade <- Sys.time()
}

if (!exists("data_referencia_idade")) {
  data_referencia_idade <- as.Date("2026-06-01")
}

if (!dir.exists(pasta_combinacoes_estranhas)) {
  dir.create(pasta_combinacoes_estranhas, recursive = TRUE, showWarnings = FALSE)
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

eq_codigo <- function(x, codigo) {
  !campo_vazio(x) & trimws(as.character(x)) == as.character(codigo)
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
    return(paste0("<tr><td colspan='", length(colunas), "' class='sem-registros'>", mensagem_vazia, "</td></tr>"))
  }
  
  colunas_existentes <- colunas[colunas %in% names(df)]
  
  if (length(colunas_existentes) == 0) {
    return(paste0("<tr><td colspan='", length(colunas), "' class='sem-registros'>", mensagem_vazia, "</td></tr>"))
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

parse_data_flexivel <- function(x) {
  x <- trimws(as.character(x))
  x[campo_vazio(x)] <- NA_character_
  
  d <- suppressWarnings(as.Date(x))
  
  idx <- is.na(d) & !is.na(x)
  if (any(idx)) d[idx] <- suppressWarnings(as.Date(x[idx], format = "%d/%m/%Y"))
  
  idx <- is.na(d) & !is.na(x)
  if (any(idx)) d[idx] <- suppressWarnings(as.Date(x[idx], format = "%Y%m%d"))
  
  d
}

criar_data_ultimo_filho <- function(df) {
  if (is.null(df) || nrow(df) == 0) return(as.Date(character(0)))
  
  if ("DATA_ULTIMO_FILHO_PLAUS" %in% names(df)) {
    data0 <- parse_data_flexivel(df$DATA_ULTIMO_FILHO_PLAUS)
  } else {
    data0 <- rep(as.Date(NA), nrow(df))
  }
  
  if ("IND0521" %in% names(df)) {
    data1 <- parse_data_flexivel(df$IND0521)
  } else if ("IND0520" %in% names(df)) {
    data1 <- parse_data_flexivel(df$IND0520)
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
  
  resultado <- data0
  idx <- is.na(resultado) & !is.na(data1)
  resultado[idx] <- data1[idx]
  idx <- is.na(resultado) & !is.na(data2)
  resultado[idx] <- data2[idx]
  
  resultado
}

criar_alertas_vazio_local <- function() {
  colunas <- c(
    "id_execucao", "data_execucao", "equipe_responsavel", "modulo",
    "tipo_alerta", "nome_controle", "variavel_concernida", "valores_observados",
    "unidade_analise", "COD_REGIAO", "COD_SETOR", "COD_ZONA_CONTROLE", "COD_DR",
    "COD_LOC", "EDA000", "ALA000", "AFA000", "INA000", "IND0010",
    "EMA000", "MOA000", "agente", "controlador", "tablet", "versao_app",
    "versao_xml", "data_sincronizacao", "gravidade_plausibilidade", "prioridade",
    "acao_proposta", "status_alerta", "observacao_tecnica"
  )
  
  as.data.frame(setNames(replicate(length(colunas), character(0), simplify = FALSE), colunas), stringsAsFactors = FALSE)
}

alertas_combinacoes_estranhas_25b <- criar_alertas_vazio_local()

regras_combinacoes_25b_executadas <- data.frame(
  nome_controle = character(),
  modulo = character(),
  equipe_responsavel = character(),
  variavel_concernida = character(),
  universo_avaliado = integer(),
  alertas = integer(),
  status = character(),
  observacao = character(),
  stringsAsFactors = FALSE
)

registrar_regra <- function(nome_controle, modulo, equipe, variavel, universo_avaliado, alertas, status = "Executada", observacao = "") {
  regras_combinacoes_25b_executadas <<- bind_rows(
    regras_combinacoes_25b_executadas,
    data.frame(
      nome_controle = nome_controle,
      modulo = modulo,
      equipe_responsavel = equipe,
      variavel_concernida = variavel,
      universo_avaliado = as.integer(universo_avaliado),
      alertas = as.integer(alertas),
      status = status,
      observacao = observacao,
      stringsAsFactors = FALSE
    )
  )
}

adicionar_alertas <- function(df, ids, modulo, equipe, unidade_analise, nome_controle,
                              variaveis, gravidade = "Atenção",
                              acao = "Revisar centralmente",
                              observacao = "Combinação estranha conforme especificação.") {
  
  ids <- ids[!is.na(ids)]
  if (length(ids) == 0) return(NULL)
  
  novas <- data.frame(
    id_execucao = rep(id_execucao_plausibilidade, length(ids)),
    data_execucao = rep(as.character(data_hora_execucao_plausibilidade), length(ids)),
    equipe_responsavel = rep(equipe, length(ids)),
    modulo = rep(modulo, length(ids)),
    tipo_alerta = rep("Combinação estranha - parte 2", length(ids)),
    nome_controle = rep(nome_controle, length(ids)),
    variavel_concernida = rep(paste(variaveis, collapse = "; "), length(ids)),
    valores_observados = montar_valores_observados(df, ids, variaveis),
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
    stringsAsFactors = FALSE
  )
  
  alertas_combinacoes_estranhas_25b <<- bind_rows(alertas_combinacoes_estranhas_25b, novas)
}

aplicar_regra_condicao <- function(df, cond, nome_controle, modulo, equipe, unidade_analise,
                                   variaveis, gravidade = "Atenção",
                                   acao = "Revisar centralmente",
                                   observacao = "Regra de combinação estranha.") {
  
  if (is.null(df) || nrow(df) == 0) {
    registrar_regra(nome_controle, modulo, equipe, paste(variaveis, collapse = "; "), 0, 0, "Não executada", "Base vazia.")
    return(NULL)
  }
  
  cond[is.na(cond)] <- FALSE
  ids <- which(cond)
  
  adicionar_alertas(
    df = df,
    ids = ids,
    modulo = modulo,
    equipe = equipe,
    unidade_analise = unidade_analise,
    nome_controle = nome_controle,
    variaveis = variaveis,
    gravidade = gravidade,
    acao = acao,
    observacao = observacao
  )
  
  registrar_regra(
    nome_controle = nome_controle,
    modulo = modulo,
    equipe = equipe,
    variavel = paste(variaveis, collapse = "; "),
    universo_avaliado = length(cond),
    alertas = length(ids),
    status = "Executada",
    observacao = observacao
  )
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
  stop("Base de indivíduo derivada vazia. Não há registros para aplicar as regras bivariadas da parte 2.")
}


# ------------------------------------------------------------
# 5. Preparar variáveis auxiliares
# ------------------------------------------------------------

idade <- get_num(individuo_df, "IDADE_REVOLU_PLAUSIBILIDADE")
sexo <- get_chr(individuo_df, "IND0030")
alfab <- get_chr(individuo_df, "IND0220")
anos_freq_1_2 <- get_num(individuo_df, "TOT_ANNEES_FREQUENTE_1_2_PLAUS")
csp_3 <- get_num(individuo_df, "CSP_3")

ind0480 <- get_chr(individuo_df, "IND0480")
ind0490 <- get_num(individuo_df, "IND0490")
ind0501 <- get_num(individuo_df, "IND0501")
ind0502 <- get_num(individuo_df, "IND0502")
ind0511 <- get_num(individuo_df, "IND0511")
ind0512 <- get_num(individuo_df, "IND0512")

filhos_nascidos_detalhe <- if ("FILHOS_NASCIDOS_VIVOS_DETALHE_PLAUS" %in% names(individuo_df)) {
  get_num(individuo_df, "FILHOS_NASCIDOS_VIVOS_DETALHE_PLAUS")
} else {
  ind0501 + ind0502
}

filhos_sobreviventes <- if ("FILHOS_SOBREVIVENTES_TOTAL_PLAUS" %in% names(individuo_df)) {
  get_num(individuo_df, "FILHOS_SOBREVIVENTES_TOTAL_PLAUS")
} else {
  ind0511 + ind0512
}

if (!("NASCIMENTOS_12M_TOTAL_PLAUS" %in% names(individuo_df))) {
  if (all(c("IND0514", "IND0515") %in% names(individuo_df))) {
    individuo_df$NASCIMENTOS_12M_TOTAL_PLAUS <- get_num(individuo_df, "IND0514") + get_num(individuo_df, "IND0515")
  } else {
    individuo_df$NASCIMENTOS_12M_TOTAL_PLAUS <- NA_real_
  }
}

nasc_12m_total <- get_num(individuo_df, "NASCIMENTOS_12M_TOTAL_PLAUS")
var_nasc_12m <- c("IN_113A", "IN113A", "IND0513", "IND0510")
var_nasc_12m <- var_nasc_12m[var_nasc_12m %in% names(individuo_df)][1]
if (length(var_nasc_12m) == 0 || is.na(var_nasc_12m)) var_nasc_12m <- NA_character_

individuo_df$DATA_ULTIMO_FILHO_PLAUS <- criar_data_ultimo_filho(individuo_df)

mulher <- eq_codigo(sexo, 2)


# ------------------------------------------------------------
# 6. Alfabetização x escolaridade
# ------------------------------------------------------------

aplicar_regra_condicao(
  individuo_df,
  eq_codigo(alfab, 2) & !is.na(anos_freq_1_2) & anos_freq_1_2 >= 6,
  "Não alfabetizado com seis anos ou mais de escolaridade",
  "individuo_educacao", "C", "individuo",
  c("IND0220", "TOT_ANNEES_FREQUENTE_1_2_PLAUS", "IND0240", "IDADE_REVOLU_PLAUSIBILIDADE", "AFA000", "IND0010"),
  "Atenção", "Revisar centralmente",
  "Regra do documento: se IND0220==2 e nível escolar sintético >= 6, gerar alerta."
)


# ------------------------------------------------------------
# 7. Profissão/CSP x escolaridade
# ------------------------------------------------------------

if ("CSP_3" %in% names(individuo_df)) {
  aplicar_regra_condicao(
    individuo_df,
    !is.na(csp_3) & csp_3 >= 112 & csp_3 <= 134 & !is.na(anos_freq_1_2) & anos_freq_1_2 < 12,
    "CSP 112-134 com escolaridade inferior a 12 anos",
    "individuo_trabalho", "D", "individuo",
    c("CSP_3", "TOT_ANNEES_FREQUENTE_1_2_PLAUS", "IND0400", "IND0410", "IDADE_REVOLU_PLAUSIBILIDADE", "AFA000", "IND0010"),
    "Atenção", "Revisar centralmente",
    "Regra do documento: se CSP_3 entre 112 e 134 e escolaridade < 12, gerar alerta."
  )
  
  aplicar_regra_condicao(
    individuo_df,
    !is.na(csp_3) & csp_3 >= 211 & csp_3 <= 221 & !is.na(anos_freq_1_2) & anos_freq_1_2 < 15,
    "CSP 211-221 com escolaridade inferior a 15 anos",
    "individuo_trabalho", "D", "individuo",
    c("CSP_3", "TOT_ANNEES_FREQUENTE_1_2_PLAUS", "IND0400", "IND0410", "IDADE_REVOLU_PLAUSIBILIDADE", "AFA000", "IND0010"),
    "Atenção", "Revisar centralmente",
    "Regra do documento: se CSP_3 entre 211 e 221 e escolaridade < 15, gerar alerta."
  )
} else {
  registrar_regra("CSP x escolaridade", "individuo_trabalho", "D", "CSP_3", 0, 0, "Não executada", "CSP_3 não existe. Esta regra depende da codificação de profissão.")
}


# ------------------------------------------------------------
# 8. Fecundidade x idade da mulher
# ------------------------------------------------------------

aplicar_regra_condicao(individuo_df, mulher & !is.na(idade) & idade >= 12 & idade <= 14 & !is.na(ind0490) & ind0490 > 2,  "Mulher de 12 a 14 anos com mais de 2 filhos nascidos vivos", "individuo_fecundidade", "D", "individuo", c("IND0030", "IDADE_REVOLU_PLAUSIBILIDADE", "IND0490", "AFA000", "IND0010"), "Prioritário", "Verificar com supervisor", "Regra do documento: mulher de 12 a 14 anos com IND0490 > 2.")
aplicar_regra_condicao(individuo_df, mulher & !is.na(idade) & idade >= 15 & !is.na(ind0490) & ind0490 > 18,              "Mulher de 15 anos ou mais com mais de 18 filhos nascidos vivos", "individuo_fecundidade", "D", "individuo", c("IND0030", "IDADE_REVOLU_PLAUSIBILIDADE", "IND0490", "AFA000", "IND0010"), "Prioritário", "Verificar com supervisor", "Regra do documento: mulher de 15 anos ou mais com IND0490 > 18.")
aplicar_regra_condicao(individuo_df, mulher & !is.na(idade) & idade >= 15 & idade <= 20 & !is.na(ind0490) & ind0490 > 5, "Mulher de 15 a 20 anos com mais de 5 filhos nascidos vivos", "individuo_fecundidade", "D", "individuo", c("IND0030", "IDADE_REVOLU_PLAUSIBILIDADE", "IND0490", "AFA000", "IND0010"), "Prioritário", "Verificar com supervisor", "Regra do documento: mulher de 15 a 20 anos com IND0490 > 5.")
aplicar_regra_condicao(individuo_df, mulher & !is.na(idade) & idade >= 21 & idade <= 25 & !is.na(ind0490) & ind0490 > 10,"Mulher de 21 a 25 anos com mais de 10 filhos nascidos vivos", "individuo_fecundidade", "D", "individuo", c("IND0030", "IDADE_REVOLU_PLAUSIBILIDADE", "IND0490", "AFA000", "IND0010"), "Prioritário", "Verificar com supervisor", "Regra do documento: mulher de 21 a 25 anos com IND0490 > 10.")
aplicar_regra_condicao(individuo_df, mulher & !is.na(idade) & idade > 25 & !is.na(ind0490) & ind0490 > 12,              "Mulher com mais de 25 anos e mais de 12 filhos nascidos vivos", "individuo_fecundidade", "D", "individuo", c("IND0030", "IDADE_REVOLU_PLAUSIBILIDADE", "IND0490", "AFA000", "IND0010"), "Prioritário", "Verificar com supervisor", "Regra do documento: mulher com mais de 25 anos e IND0490 > 12.")


# ------------------------------------------------------------
# 9. Coerência entre totais de filhos, filhos por sexo e sobreviventes
# ------------------------------------------------------------

aplicar_regra_condicao(
  individuo_df,
  eq_codigo(ind0480, 2) & (!is.na(ind0490) & ind0490 != 0),
  "Declarou não ter filhos nascidos vivos, mas total de filhos é diferente de zero",
  "individuo_fecundidade", "D", "individuo",
  c("IND0480", "IND0490", "IDADE_REVOLU_PLAUSIBILIDADE", "IND0030", "AFA000", "IND0010"),
  "Prioritário", "Revisar centralmente",
  "Regra do documento: se IND0480==2, IND0490 deve ser zero."
)

aplicar_regra_condicao(
  individuo_df,
  eq_codigo(ind0480, 2) & ((!is.na(ind0501) & ind0501 != 0) | (!is.na(ind0502) & ind0502 != 0)),
  "Declarou não ter filhos nascidos vivos, mas filhos por sexo são diferentes de zero",
  "individuo_fecundidade", "D", "individuo",
  c("IND0480", "IND0501", "IND0502", "IDADE_REVOLU_PLAUSIBILIDADE", "IND0030", "AFA000", "IND0010"),
  "Prioritário", "Revisar centralmente",
  "Regra do documento: se IND0480==2, IND0501 e IND0502 devem ser zero."
)

aplicar_regra_condicao(
  individuo_df,
  !is.na(filhos_nascidos_detalhe) & !is.na(ind0490) & filhos_nascidos_detalhe != ind0490,
  "Soma de filhos nascidos vivos por sexo diferente do total declarado",
  "individuo_fecundidade", "D", "individuo",
  c("IND0490", "IND0501", "IND0502", "FILHOS_NASCIDOS_VIVOS_DETALHE_PLAUS", "IDADE_REVOLU_PLAUSIBILIDADE", "IND0030", "AFA000", "IND0010"),
  "Prioritário", "Revisar centralmente",
  "Regra do documento: IND0501 + IND0502 deve ser igual a IND0490."
)

aplicar_regra_condicao(
  individuo_df,
  !is.na(ind0501) & !is.na(ind0511) & ind0501 < ind0511,
  "Filhos homens sobreviventes maior que filhos homens nascidos vivos",
  "individuo_fecundidade", "D", "individuo",
  c("IND0501", "IND0511", "IDADE_REVOLU_PLAUSIBILIDADE", "IND0030", "AFA000", "IND0010"),
  "Prioritário", "Revisar centralmente",
  "Regra do documento: IND0511 não pode ser maior que IND0501."
)

aplicar_regra_condicao(
  individuo_df,
  !is.na(ind0502) & !is.na(ind0512) & ind0502 < ind0512,
  "Filhas mulheres sobreviventes maior que filhas mulheres nascidas vivas",
  "individuo_fecundidade", "D", "individuo",
  c("IND0502", "IND0512", "IDADE_REVOLU_PLAUSIBILIDADE", "IND0030", "AFA000", "IND0010"),
  "Prioritário", "Revisar centralmente",
  "Regra do documento: IND0512 não pode ser maior que IND0502."
)

aplicar_regra_condicao(
  individuo_df,
  !is.na(filhos_nascidos_detalhe) & !is.na(filhos_sobreviventes) & filhos_nascidos_detalhe < filhos_sobreviventes,
  "Total de filhos sobreviventes maior que total de nascidos vivos",
  "individuo_fecundidade", "D", "individuo",
  c("IND0501", "IND0502", "IND0511", "IND0512", "FILHOS_NASCIDOS_VIVOS_DETALHE_PLAUS", "FILHOS_SOBREVIVENTES_TOTAL_PLAUS", "IDADE_REVOLU_PLAUSIBILIDADE", "IND0030", "AFA000", "IND0010"),
  "Prioritário", "Revisar centralmente",
  "Regra do documento: total de filhos sobreviventes não pode ser maior que total de filhos nascidos vivos."
)


# ------------------------------------------------------------
# 10. Nascimentos nos últimos 12 meses x data do último filho
# ------------------------------------------------------------

if (!is.na(var_nasc_12m)) {
  aplicar_regra_condicao(
    individuo_df,
    eq_codigo(get_chr(individuo_df, var_nasc_12m), 2) & !is.na(nasc_12m_total) & nasc_12m_total != 0,
    "Declarou não ter nascimento nos últimos 12 meses, mas total por sexo é diferente de zero",
    "individuo_fecundidade", "D", "individuo",
    c(var_nasc_12m, "IND0514", "IND0515", "NASCIMENTOS_12M_TOTAL_PLAUS", "IDADE_REVOLU_PLAUSIBILIDADE", "IND0030", "AFA000", "IND0010"),
    "Prioritário", "Revisar centralmente",
    "Regra do documento: se IN_113A==2, totais de nascimentos masculinos e femininos nos últimos 12 meses devem ser zero."
  )
} else {
  registrar_regra("IN_113A x nascimentos por sexo", "individuo_fecundidade", "D", "IN_113A", 0, 0, "Não executada", "Variável de declaração de nascimentos nos últimos 12 meses não encontrada.")
}

aplicar_regra_condicao(
  individuo_df,
  !is.na(individuo_df$DATA_ULTIMO_FILHO_PLAUS) &
    individuo_df$DATA_ULTIMO_FILHO_PLAUS >= as.Date("2025-06-01") &
    individuo_df$DATA_ULTIMO_FILHO_PLAUS <= as.Date("2026-05-31") &
    (is.na(nasc_12m_total) | nasc_12m_total == 0),
  "Último filho nasceu no período de referência, mas nascimentos nos últimos 12 meses são zero ou ausentes",
  "individuo_fecundidade", "D", "individuo",
  c("DATA_ULTIMO_FILHO_PLAUS", "IND0520", "IND0521", "IND052A", "IND052B", "IND052C", "NASCIMENTOS_12M_TOTAL_PLAUS", "IND0514", "IND0515", "IDADE_REVOLU_PLAUSIBILIDADE", "IND0030", "AFA000", "IND0010"),
  "Prioritário", "Revisar centralmente",
  "Regra do documento: se data do último filho está entre 01/06/2025 e 31/05/2026, deve haver nascimento declarado nos últimos 12 meses."
)


# ------------------------------------------------------------
# 11. Resumos
# ------------------------------------------------------------

if (nrow(alertas_combinacoes_estranhas_25b) > 0) {
  alertas_combinacoes_estranhas_25b <- alertas_combinacoes_estranhas_25b %>%
    mutate(
      prioridade = as.integer(prioridade),
      prioridade = ifelse(is.na(prioridade), prioridade_por_gravidade(gravidade_plausibilidade), prioridade)
    ) %>%
    arrange(prioridade, equipe_responsavel, modulo, nome_controle, COD_REGIAO, COD_SETOR, COD_DR)
}

resumo_combinacoes_25b <- alertas_combinacoes_estranhas_25b %>%
  group_by(equipe_responsavel, modulo, nome_controle, variavel_concernida, gravidade_plausibilidade, prioridade) %>%
  summarise(alertas = n(), .groups = "drop") %>%
  arrange(prioridade, desc(alertas), equipe_responsavel, modulo)

if (nrow(resumo_combinacoes_25b) == 0) {
  resumo_combinacoes_25b <- data.frame(
    equipe_responsavel = character(), modulo = character(), nome_controle = character(),
    variavel_concernida = character(), gravidade_plausibilidade = character(),
    prioridade = integer(), alertas = integer(), stringsAsFactors = FALSE
  )
}

resumo_combinacoes_25b_por_modulo <- alertas_combinacoes_estranhas_25b %>%
  group_by(equipe_responsavel, modulo, gravidade_plausibilidade, prioridade) %>%
  summarise(alertas = n(), .groups = "drop") %>%
  arrange(prioridade, desc(alertas), equipe_responsavel, modulo)

if (nrow(resumo_combinacoes_25b_por_modulo) == 0) {
  resumo_combinacoes_25b_por_modulo <- data.frame(
    equipe_responsavel = character(), modulo = character(), gravidade_plausibilidade = character(),
    prioridade = integer(), alertas = integer(), stringsAsFactors = FALSE
  )
}

resumo_combinacoes_25b_por_regiao <- alertas_combinacoes_estranhas_25b %>%
  filter(!campo_vazio(COD_REGIAO)) %>%
  group_by(COD_REGIAO, equipe_responsavel, modulo) %>%
  summarise(alertas = n(), .groups = "drop") %>%
  arrange(desc(alertas), COD_REGIAO, equipe_responsavel)

if (nrow(resumo_combinacoes_25b_por_regiao) == 0) {
  resumo_combinacoes_25b_por_regiao <- data.frame(
    COD_REGIAO = character(), equipe_responsavel = character(), modulo = character(),
    alertas = integer(), stringsAsFactors = FALSE
  )
}

resumo_combinacoes_25b_por_dr <- alertas_combinacoes_estranhas_25b %>%
  filter(!campo_vazio(COD_DR)) %>%
  group_by(COD_REGIAO, COD_SETOR, COD_DR, equipe_responsavel, modulo) %>%
  summarise(alertas = n(), .groups = "drop") %>%
  arrange(desc(alertas), COD_REGIAO, COD_SETOR, COD_DR)

if (nrow(resumo_combinacoes_25b_por_dr) == 0) {
  resumo_combinacoes_25b_por_dr <- data.frame(
    COD_REGIAO = character(), COD_SETOR = character(), COD_DR = character(),
    equipe_responsavel = character(), modulo = character(), alertas = integer(),
    stringsAsFactors = FALSE
  )
}

resumo_combinacoes_25b_por_agente <- alertas_combinacoes_estranhas_25b %>%
  filter(!campo_vazio(agente)) %>%
  group_by(agente, equipe_responsavel, modulo) %>%
  summarise(alertas = n(), .groups = "drop") %>%
  arrange(desc(alertas), agente)

if (nrow(resumo_combinacoes_25b_por_agente) == 0) {
  resumo_combinacoes_25b_por_agente <- data.frame(
    agente = character(), equipe_responsavel = character(), modulo = character(),
    alertas = integer(), stringsAsFactors = FALSE
  )
}


# ------------------------------------------------------------
# 12. Salvar saídas
# ------------------------------------------------------------

arquivo_alertas_25b <- criar_nome_arquivo_local(pasta_combinacoes_estranhas, "alertas_combinacoes_estranhas_25b", "csv")
arquivo_alertas_25b_rds <- criar_nome_arquivo_local(pasta_combinacoes_estranhas, "alertas_combinacoes_estranhas_25b", "rds")
arquivo_resumo_25b <- criar_nome_arquivo_local(pasta_combinacoes_estranhas, "resumo_combinacoes_estranhas_25b", "csv")
arquivo_regras_25b <- criar_nome_arquivo_local(pasta_combinacoes_estranhas, "regras_combinacoes_estranhas_25b_executadas", "csv")
arquivo_resumo_modulo_25b <- criar_nome_arquivo_local(pasta_combinacoes_estranhas, "resumo_combinacoes_estranhas_25b_por_modulo", "csv")
arquivo_resumo_regiao_25b <- criar_nome_arquivo_local(pasta_combinacoes_estranhas, "resumo_combinacoes_estranhas_25b_por_regiao", "csv")
arquivo_resumo_dr_25b <- criar_nome_arquivo_local(pasta_combinacoes_estranhas, "resumo_combinacoes_estranhas_25b_por_dr", "csv")
arquivo_resumo_agente_25b <- criar_nome_arquivo_local(pasta_combinacoes_estranhas, "resumo_combinacoes_estranhas_25b_por_agente", "csv")
arquivo_html_25b <- criar_nome_arquivo_local(pasta_combinacoes_estranhas, "relatorio_combinacoes_estranhas_25b", "html")

salvar_csv_seguro_local(alertas_combinacoes_estranhas_25b, arquivo_alertas_25b)
salvar_rds_seguro_local(alertas_combinacoes_estranhas_25b, arquivo_alertas_25b_rds)
salvar_csv_seguro_local(resumo_combinacoes_25b, arquivo_resumo_25b)
salvar_csv_seguro_local(regras_combinacoes_25b_executadas, arquivo_regras_25b)
salvar_csv_seguro_local(resumo_combinacoes_25b_por_modulo, arquivo_resumo_modulo_25b)
salvar_csv_seguro_local(resumo_combinacoes_25b_por_regiao, arquivo_resumo_regiao_25b)
salvar_csv_seguro_local(resumo_combinacoes_25b_por_dr, arquivo_resumo_dr_25b)
salvar_csv_seguro_local(resumo_combinacoes_25b_por_agente, arquivo_resumo_agente_25b)


# ------------------------------------------------------------
# 13. Relatório HTML
# ------------------------------------------------------------

total_alertas <- nrow(alertas_combinacoes_estranhas_25b)
total_prioritarios <- sum(alertas_combinacoes_estranhas_25b$gravidade_plausibilidade %in% c("Prioritário", "Crítico de plausibilidade"), na.rm = TRUE)
total_regras_executadas <- sum(regras_combinacoes_25b_executadas$status == "Executada", na.rm = TRUE)
total_regras_nao_executadas <- sum(regras_combinacoes_25b_executadas$status != "Executada", na.rm = TRUE)
total_modulos <- length(unique(alertas_combinacoes_estranhas_25b$modulo[!campo_vazio(alertas_combinacoes_estranhas_25b$modulo)]))
total_regioes <- length(unique(alertas_combinacoes_estranhas_25b$COD_REGIAO[!campo_vazio(alertas_combinacoes_estranhas_25b$COD_REGIAO)]))

top_alertas <- head(alertas_combinacoes_estranhas_25b, opcoes_plausibilidade$limite_linhas_listagem_html)
top_dr <- head(resumo_combinacoes_25b_por_dr, 30)
top_agente <- head(resumo_combinacoes_25b_por_agente, 30)

html_25b <- paste0(
  "<!DOCTYPE html>
<html lang='pt'>
<head>
<meta charset='UTF-8'>
<title>Relatório de Combinações Estranhas - Parte 2 - RGPH4</title>
", estilo_html_plausibilidade, "
</head>
<body>

<h1>Relatório de Combinações Estranhas - Parte 2 - RGPH4</h1>
<p class='subtitulo'>Execução: ", escapar_html_local(as.character(data_hora_execucao_plausibilidade)), " | ID: ", escapar_html_local(id_execucao_plausibilidade), "</p>

<div class='cards'>
  <div class='card problema'><div class='numero'>", total_alertas, "</div><div class='rotulo'>Alertas de combinação</div></div>
  <div class='card alerta'><div class='numero'>", total_prioritarios, "</div><div class='rotulo'>Alertas prioritários/críticos</div></div>
  <div class='card'><div class='numero'>", total_regras_executadas, "</div><div class='rotulo'>Regras executadas</div></div>
  <div class='card alerta'><div class='numero'>", total_regras_nao_executadas, "</div><div class='rotulo'>Regras não executadas</div></div>
  <div class='card operacional'><div class='numero'>", total_modulos, "</div><div class='rotulo'>Módulos com alerta</div></div>
  <div class='card operacional'><div class='numero'>", total_regioes, "</div><div class='rotulo'>Regiões com alerta</div></div>
</div>

<div class='nota'>
Este relatório trata a segunda parte das regras bivariadas do documento: alfabetização x escolaridade, CSP x escolaridade, fecundidade por idade, coerência de filhos e nascimentos nos últimos 12 meses x data do último filho.
</div>

<h2>Resumo por regra</h2>
<table>
  <tr><th>Equipe</th><th>Módulo</th><th>Controle</th><th>Variáveis</th><th>Gravidade</th><th>Prioridade</th><th>Alertas</th></tr>
  ", gerar_linhas_tabela_html_local(resumo_combinacoes_25b, c("equipe_responsavel", "modulo", "nome_controle", "variavel_concernida", "gravidade_plausibilidade", "prioridade", "alertas"), "Nenhum alerta de combinação encontrado."), "
</table>

<h2>Regras executadas</h2>
<table>
  <tr><th>Controle</th><th>Módulo</th><th>Equipe</th><th>Variáveis</th><th>Universo avaliado</th><th>Alertas</th><th>Status</th><th>Observação</th></tr>
  ", gerar_linhas_tabela_html_local(regras_combinacoes_25b_executadas, c("nome_controle", "modulo", "equipe_responsavel", "variavel_concernida", "universo_avaliado", "alertas", "status", "observacao"), "Nenhuma regra registrada."), "
</table>

<h2>Resumo por módulo</h2>
<table>
  <tr><th>Equipe</th><th>Módulo</th><th>Gravidade</th><th>Prioridade</th><th>Alertas</th></tr>
  ", gerar_linhas_tabela_html_local(resumo_combinacoes_25b_por_modulo, c("equipe_responsavel", "modulo", "gravidade_plausibilidade", "prioridade", "alertas"), "Nenhum alerta por módulo."), "
</table>

<h2>Resumo por região</h2>
<table>
  <tr><th>Região</th><th>Equipe</th><th>Módulo</th><th>Alertas</th></tr>
  ", gerar_linhas_tabela_html_local(resumo_combinacoes_25b_por_regiao, c("COD_REGIAO", "equipe_responsavel", "modulo", "alertas"), "Nenhum alerta por região."), "
</table>

<h2>Ranking por DR</h2>
<table>
  <tr><th>Região</th><th>Setor</th><th>DR</th><th>Equipe</th><th>Módulo</th><th>Alertas</th></tr>
  ", gerar_linhas_tabela_html_local(top_dr, c("COD_REGIAO", "COD_SETOR", "COD_DR", "equipe_responsavel", "modulo", "alertas"), "Nenhum alerta por DR."), "
</table>

<h2>Ranking por agente</h2>
<table>
  <tr><th>Agente</th><th>Equipe</th><th>Módulo</th><th>Alertas</th></tr>
  ", gerar_linhas_tabela_html_local(top_agente, c("agente", "equipe_responsavel", "modulo", "alertas"), "Nenhum alerta por agente."), "
</table>

<h2>Alertas detalhados</h2>
<p class='subtitulo'>Mostrando no máximo ", opcoes_plausibilidade$limite_linhas_listagem_html, " linhas. Para a lista completa, usar o CSV detalhado.</p>
<table>
  <tr>
    <th>Prioridade</th><th>Equipe</th><th>Módulo</th><th>Controle</th><th>Região</th><th>Setor</th><th>DR</th><th>Agregado</th><th>Indivíduo</th><th>Variáveis</th><th>Valores observados</th><th>Ação proposta</th>
  </tr>
  ", gerar_linhas_tabela_html_local(top_alertas, c("prioridade", "equipe_responsavel", "modulo", "nome_controle", "COD_REGIAO", "COD_SETOR", "COD_DR", "AFA000", "INA000", "variavel_concernida", "valores_observados", "acao_proposta"), "Nenhum alerta detalhado."), "
</table>

<h2>Arquivos gerados</h2>
<table>
  <tr><th>Produto</th><th>Arquivo</th></tr>
  <tr><td>Alertas detalhados CSV</td><td>", escapar_html_local(arquivo_alertas_25b), "</td></tr>
  <tr><td>Alertas detalhados RDS</td><td>", escapar_html_local(arquivo_alertas_25b_rds), "</td></tr>
  <tr><td>Resumo por regra CSV</td><td>", escapar_html_local(arquivo_resumo_25b), "</td></tr>
  <tr><td>Regras executadas CSV</td><td>", escapar_html_local(arquivo_regras_25b), "</td></tr>
  <tr><td>Resumo por módulo CSV</td><td>", escapar_html_local(arquivo_resumo_modulo_25b), "</td></tr>
  <tr><td>Resumo por região CSV</td><td>", escapar_html_local(arquivo_resumo_regiao_25b), "</td></tr>
  <tr><td>Resumo por DR CSV</td><td>", escapar_html_local(arquivo_resumo_dr_25b), "</td></tr>
  <tr><td>Resumo por agente CSV</td><td>", escapar_html_local(arquivo_resumo_agente_25b), "</td></tr>
  <tr><td>Relatório HTML</td><td>", escapar_html_local(arquivo_html_25b), "</td></tr>
</table>

<p class='rodape'>
Relatório gerado pela rotina 25b_detectar_combinacoes_estranhas_parte2.R.
</p>

</body>
</html>"
)

writeLines(html_25b, arquivo_html_25b, useBytes = TRUE)


# ------------------------------------------------------------
# 14. Mensagem final
# ------------------------------------------------------------

if (isTRUE(opcoes_plausibilidade$mostrar_mensagens_console)) {
  cat("============================================================\n")
  cat("Detecção de combinações estranhas - parte 2 concluída\n")
  cat("ID da execução:", id_execucao_plausibilidade, "\n")
  cat("Total de alertas:", total_alertas, "\n")
  cat("Alertas prioritários/críticos:", total_prioritarios, "\n")
  cat("Regras executadas:", total_regras_executadas, "\n")
  cat("Regras não executadas:", total_regras_nao_executadas, "\n")
  cat("Alertas CSV:", arquivo_alertas_25b, "\n")
  cat("Relatório HTML:", arquivo_html_25b, "\n")
  cat("============================================================\n")
}
