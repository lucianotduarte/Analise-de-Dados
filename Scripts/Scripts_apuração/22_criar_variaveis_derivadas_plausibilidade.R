# ============================================================
# 22_criar_variaveis_derivadas_plausibilidade.R
# RGPH4 - Criação de variáveis derivadas para análise de plausibilidade
# ============================================================
# Objetivo:
# - Carregar as bases válidas preparadas pelo script 21;
# - Criar variáveis auxiliares e derivadas para a análise de plausibilidade;
# - Padronizar variáveis operacionais úteis aos relatórios;
# - Gerar bases analíticas derivadas em formato RDS;
# - Gerar resumos em CSV e relatório HTML com o mesmo padrão visual da etapa de validação.
#
# Esta etapa NÃO gera alertas de plausibilidade. Ela apenas prepara variáveis
# que serão usadas pelos scripts seguintes:
#   23_analisar_nao_declarados_elegiveis.R
#   24_detectar_atipicos_univariados.R
#   25_detectar_combinacoes_estranhas.R
#   26_detectar_concentracao_espacial.R
#   27_detectar_concentracao_operacional.R
#
# Deve ser executado depois de:
#   20_configuracao_plausibilidade.R
#   21_preparar_base_validos_plausibilidade.R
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

if (!exists("pasta_bases_analiticas")) {
  stop("Objeto 'pasta_bases_analiticas' não existe. Execute antes o script 20_configuracao_plausibilidade.R.")
}

if (!exists("pasta_variaveis_derivadas")) {
  stop("Objeto 'pasta_variaveis_derivadas' não existe. Execute antes o script 20_configuracao_plausibilidade.R.")
}

if (!exists("data_hora_execucao_plausibilidade")) {
  data_hora_execucao_plausibilidade <- Sys.time()
}

if (!exists("data_referencia_idade")) {
  data_referencia_idade <- as.Date("2026-06-01")
}

if (!exists("idade_maxima_erro")) {
  idade_maxima_erro <- 140
}

if (!dir.exists(pasta_variaveis_derivadas)) {
  dir.create(pasta_variaveis_derivadas, recursive = TRUE, showWarnings = FALSE)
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


# ------------------------------------------------------------
# 3. Funções auxiliares locais
# ------------------------------------------------------------

if (!exists("campo_vazio")) {
  campo_vazio <- function(x) {
    is.na(x) | trimws(as.character(x)) == ""
  }
}

if (!exists("converter_numero")) {
  converter_numero <- function(x) {
    x <- trimws(as.character(x))
    x[campo_vazio(x)] <- NA
    x <- gsub(",", ".", x, fixed = TRUE)
    suppressWarnings(as.numeric(x))
  }
}

if (!exists("escapar_html")) {
  escapar_html <- function(x) {
    x <- as.character(x)
    x[is.na(x)] <- ""
    x <- gsub("&", "&amp;", x, fixed = TRUE)
    x <- gsub("<", "&lt;", x, fixed = TRUE)
    x <- gsub(">", "&gt;", x, fixed = TRUE)
    x <- gsub('"', "&quot;", x, fixed = TRUE)
    return(x)
  }
}

if (!exists("gerar_linhas_tabela_html")) {
  gerar_linhas_tabela_html <- function(df, colunas, mensagem_vazia = "Nenhum registro encontrado.") {
    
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
      celulas <- paste0("<td>", escapar_html(linha), "</td>", collapse = "")
      paste0("<tr>", celulas, "</tr>")
    })
    
    paste(linhas, collapse = "\n")
  }
}

if (!exists("criar_nome_arquivo_plausibilidade")) {
  criar_nome_arquivo_plausibilidade <- function(pasta, prefixo, extensao = "csv") {
    file.path(
      pasta,
      paste0(prefixo, "_", id_execucao_plausibilidade, ".", extensao)
    )
  }
}

if (!exists("salvar_csv_seguro")) {
  salvar_csv_seguro <- function(df, arquivo) {
    if (!dir.exists(dirname(arquivo))) {
      dir.create(dirname(arquivo), recursive = TRUE, showWarnings = FALSE)
    }
    readr::write_csv2(df, arquivo)
    return(arquivo)
  }
}

salvar_rds_seguro <- function(objeto, arquivo) {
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

get_chr <- function(df, coluna) {
  if (is.null(df) || nrow(df) == 0) return(character(0))
  if (coluna %in% names(df)) return(as.character(df[[coluna]]))
  rep(NA_character_, nrow(df))
}

get_num <- function(df, coluna) {
  converter_numero(get_chr(df, coluna))
}

eq_codigo <- function(x, codigo) {
  !campo_vazio(x) & trimws(as.character(x)) == as.character(codigo)
}

em_codigos_local <- function(x, codigos) {
  !campo_vazio(x) & trimws(as.character(x)) %in% as.character(codigos)
}

soma_campos <- function(df, vars) {
  
  if (is.null(df) || nrow(df) == 0) return(numeric(0))
  
  vars_existentes <- vars[vars %in% names(df)]
  
  if (length(vars_existentes) == 0) {
    return(rep(NA_real_, nrow(df)))
  }
  
  mat <- do.call(cbind, lapply(vars_existentes, function(v) get_num(df, v)))
  
  if (is.null(dim(mat))) {
    mat <- matrix(mat, ncol = 1)
  }
  
  total <- rowSums(mat, na.rm = TRUE)
  total[rowSums(!is.na(mat)) == 0] <- NA_real_
  
  return(total)
}

primeiro_numero_preenchido <- function(df, vars) {
  
  if (is.null(df) || nrow(df) == 0) return(numeric(0))
  
  vars_existentes <- vars[vars %in% names(df)]
  
  resultado <- rep(NA_real_, nrow(df))
  
  if (length(vars_existentes) == 0) {
    return(resultado)
  }
  
  for (v in vars_existentes) {
    valor <- get_num(df, v)
    idx <- is.na(resultado) & !is.na(valor)
    resultado[idx] <- valor[idx]
  }
  
  return(resultado)
}

idade_em_anos <- function(data_nascimento, data_referencia) {
  
  resultado <- rep(NA_real_, length(data_nascimento))
  
  idx <- !is.na(data_nascimento) & !is.na(data_referencia)
  
  if (!any(idx)) return(resultado)
  
  ano_ref <- as.integer(format(data_referencia, "%Y"))
  mesdia_ref <- as.integer(format(data_referencia, "%m%d"))
  
  ano_nasc <- as.integer(format(data_nascimento[idx], "%Y"))
  mesdia_nasc <- as.integer(format(data_nascimento[idx], "%m%d"))
  
  idade <- ano_ref - ano_nasc
  idade <- idade - ifelse(mesdia_ref < mesdia_nasc, 1, 0)
  
  resultado[idx] <- idade
  
  return(resultado)
}

criar_data_nascimento_plausibilidade <- function(df) {
  
  if (is.null(df) || nrow(df) == 0) return(as.Date(character(0)))
  
  dia <- get_num(df, "IND0071")
  mes <- get_num(df, "IND0072")
  ano <- get_num(df, "IND0073")
  
  dia_calc <- dia
  mes_calc <- mes
  
  # Se existe mês e ano, mas falta dia, usar dia 15 para estimativa.
  idx_sem_dia <- is.na(dia_calc) & !is.na(mes_calc) & !is.na(ano)
  dia_calc[idx_sem_dia] <- 15
  
  # Se existe apenas ano, usar 01/07 do ano informado.
  idx_so_ano <- is.na(dia_calc) & is.na(mes_calc) & !is.na(ano)
  dia_calc[idx_so_ano] <- 1
  mes_calc[idx_so_ano] <- 7
  
  data_txt <- ifelse(
    is.na(dia_calc) | is.na(mes_calc) | is.na(ano),
    NA_character_,
    sprintf("%04d-%02d-%02d", as.integer(ano), as.integer(mes_calc), as.integer(dia_calc))
  )
  
  suppressWarnings(as.Date(data_txt))
}

extrair_campo_operacional <- function(df, candidatos) {
  
  if (is.null(df) || nrow(df) == 0) return(character(0))
  
  candidatos_existentes <- candidatos[candidatos %in% names(df)]
  
  if (length(candidatos_existentes) == 0) {
    return(rep("", nrow(df)))
  }
  
  resultado <- rep("", nrow(df))
  
  for (campo in candidatos_existentes) {
    valor <- as.character(df[[campo]])
    idx <- campo_vazio(resultado) & !campo_vazio(valor)
    resultado[idx] <- valor[idx]
  }
  
  return(resultado)
}

adicionar_campos_operacionais_padrao <- function(df) {
  
  if (is.null(df) || nrow(df) == 0) return(df)
  
  if (!("agente" %in% names(df))) {
    df$agente <- extrair_campo_operacional(df, c("RECENSEADOR", "ID_RECENSEADOR", "COD_RECENSEADOR", "AGENTE", "ID_AGENTE", "USER", "USERNAME", "UTILIZADOR", "USUARIO"))
  }
  
  if (!("controlador" %in% names(df))) {
    df$controlador <- extrair_campo_operacional(df, c("CONTROLADOR", "ID_CONTROLADOR", "COD_CONTROLADOR"))
  }
  
  if (!("tablet" %in% names(df))) {
    df$tablet <- extrair_campo_operacional(df, c("TABLET", "ID_TABLET", "TABLET_ID", "DEVICE", "DEVICE_ID", "ID_DEVICE", "IMEI", "SERIAL", "SERIAL_NUMBER"))
  }
  
  if (!("versao_app" %in% names(df))) {
    df$versao_app <- extrair_campo_operacional(df, c("APP_VERSION", "VERSAO_APP", "VERSAO_APK", "APK_VERSION"))
  }
  
  if (!("versao_xml" %in% names(df))) {
    df$versao_xml <- extrair_campo_operacional(df, c("XML_VERSION", "VERSAO_XML", "QUESTIONARIO_VERSION", "VERSAO_QUESTIONARIO"))
  }
  
  if (!("data_sincronizacao" %in% names(df))) {
    df$data_sincronizacao <- extrair_campo_operacional(df, c("DATA_SYNC", "DATA_SINCRONIZACAO", "DT_SYNC", "SYNC_DATE", "HORA_SYNC", "TIMESTAMP", "DATA_HORA", "CREATED_AT", "UPDATED_AT"))
  }
  
  return(df)
}


# ------------------------------------------------------------
# 4. Carregar bases recodificadas da plausibilidade
# ------------------------------------------------------------
# Fonte esperada: saída do script 21, na pasta
# output_plausibilidade_rgph4/02_bases_plausibilidade/bases_recodificadas.
# Esta etapa lê somente as seis bases oficiais recodificadas.
# ------------------------------------------------------------

pasta_bases_recodificadas_plausibilidade <- file.path(
  pasta_bases_plausibilidade,
  "bases_recodificadas"
)

arquivos_bases_recodificadas <- list(
  agregado = file.path(pasta_bases_recodificadas_plausibilidade, "agregado_validacao_recodificada_plausibilidade.rds"),
  alojamento = file.path(pasta_bases_recodificadas_plausibilidade, "alojamento_validacao_recodificada_plausibilidade.rds"),
  edificio = file.path(pasta_bases_recodificadas_plausibilidade, "edificio_validacao_recodificada_plausibilidade.rds"),
  individuo = file.path(pasta_bases_recodificadas_plausibilidade, "individuo_validacao_recodificada_plausibilidade.rds"),
  agregado_emigracao = file.path(pasta_bases_recodificadas_plausibilidade, "agregado_emigracao_validacao_recodificada_plausibilidade.rds"),
  agregado_mortalidade = file.path(pasta_bases_recodificadas_plausibilidade, "agregado_mortalidade_validacao_recodificada_plausibilidade.rds")
)

arquivos_ausentes <- arquivos_bases_recodificadas[!file.exists(unlist(arquivos_bases_recodificadas))]

if (length(arquivos_ausentes) > 0) {
  stop(
    "As seguintes bases recodificadas de plausibilidade não foram encontradas:\n",
    paste(unlist(arquivos_ausentes), collapse = "\n"),
    call. = FALSE
  )
}

ler_base_recodificada <- function(arquivo) {
  obj <- readRDS(arquivo)
  if (!inherits(obj, "data.frame")) {
    stop("A base recodificada não é data.frame/tibble: ", arquivo, call. = FALSE)
  }
  as.data.frame(obj, stringsAsFactors = FALSE)
}

bases_plausibilidade_entrada <- purrr::map(arquivos_bases_recodificadas, ler_base_recodificada)

base_edificio <- bases_plausibilidade_entrada$edificio
base_alojamento <- bases_plausibilidade_entrada$alojamento
base_agregado <- bases_plausibilidade_entrada$agregado
base_individuo <- bases_plausibilidade_entrada$individuo
base_emigracao <- bases_plausibilidade_entrada$agregado_emigracao
base_mortalidade <- bases_plausibilidade_entrada$agregado_mortalidade
base_individuo_contexto <- base_individuo


# ------------------------------------------------------------
# 5. Derivar variáveis de indivíduo
# ------------------------------------------------------------

individuo_derivado <- as.data.frame(base_individuo_contexto, stringsAsFactors = FALSE)

if (nrow(individuo_derivado) > 0) {
  
  individuo_derivado <- adicionar_campos_operacionais_padrao(individuo_derivado)
  
  data_nasc_plaus <- criar_data_nascimento_plausibilidade(individuo_derivado)
  idade_por_data <- idade_em_anos(data_nasc_plaus, data_referencia_idade)
  idade_servidor <- get_num(individuo_derivado, "IDADE_INDIVIDUO_EM_ANOS_SERVIDOR")
  idade_xml <- get_num(individuo_derivado, "IDADE_INDIVIDUO_EM_ANOS")
  idade_presumida <- get_num(individuo_derivado, "IND0082")
  idade_meses <- get_num(individuo_derivado, "IND0081")
  
  idade_revolu <- idade_servidor
  fonte_idade <- rep("IDADE_INDIVIDUO_EM_ANOS_SERVIDOR", nrow(individuo_derivado))
  
  idx <- is.na(idade_revolu) & !is.na(idade_xml)
  idade_revolu[idx] <- idade_xml[idx]
  fonte_idade[idx] <- "IDADE_INDIVIDUO_EM_ANOS"
  
  idx <- is.na(idade_revolu) & !is.na(idade_por_data)
  idade_revolu[idx] <- idade_por_data[idx]
  fonte_idade[idx] <- "DATA_NASCIMENTO_RECALCULADA"
  
  idx <- is.na(idade_revolu) & !is.na(idade_presumida)
  idade_revolu[idx] <- idade_presumida[idx]
  fonte_idade[idx] <- "IND0082_IDADE_PRESUMIDA"
  
  idx <- is.na(idade_revolu) & !is.na(idade_meses) & idade_meses >= 0 & idade_meses <= 11
  idade_revolu[idx] <- 0
  fonte_idade[idx] <- "IND0081_IDADE_MESES"
  
  fonte_idade[is.na(idade_revolu)] <- "IDADE_NAO_DETERMINADA"
  
  individuo_derivado$DATA_NASCIMENTO_PLAUSIBILIDADE <- as.character(data_nasc_plaus)
  individuo_derivado$IDADE_POR_DATA_PLAUSIBILIDADE <- idade_por_data
  individuo_derivado$IDADE_REVOLU_PLAUSIBILIDADE <- idade_revolu
  individuo_derivado$FONTE_IDADE_PLAUSIBILIDADE <- fonte_idade
  
  individuo_derivado$FLAG_IDADE_NAO_DETERMINADA <- ifelse(is.na(idade_revolu), 1L, 0L)
  individuo_derivado$FLAG_IDADE_NEGATIVA <- ifelse(!is.na(idade_revolu) & idade_revolu < 0, 1L, 0L)
  individuo_derivado$FLAG_IDADE_100_MAIS <- ifelse(!is.na(idade_revolu) & idade_revolu >= 100, 1L, 0L)
  individuo_derivado$FLAG_IDADE_ACIMA_LIMITE <- ifelse(!is.na(idade_revolu) & idade_revolu > idade_maxima_erro, 1L, 0L)
  
  individuo_derivado$UNIVERSO_MENOR_3 <- ifelse(!is.na(idade_revolu) & idade_revolu < 3, 1L, 0L)
  individuo_derivado$UNIVERSO_3_MAIS <- ifelse(!is.na(idade_revolu) & idade_revolu >= 3, 1L, 0L)
  individuo_derivado$UNIVERSO_MENOR_5 <- ifelse(!is.na(idade_revolu) & idade_revolu < 5, 1L, 0L)
  individuo_derivado$UNIVERSO_5_14 <- ifelse(!is.na(idade_revolu) & idade_revolu >= 5 & idade_revolu <= 14, 1L, 0L)
  individuo_derivado$UNIVERSO_5_MAIS <- ifelse(!is.na(idade_revolu) & idade_revolu >= 5, 1L, 0L)
  individuo_derivado$UNIVERSO_12_MAIS <- ifelse(!is.na(idade_revolu) & idade_revolu >= 12, 1L, 0L)
  individuo_derivado$UNIVERSO_15_MAIS <- ifelse(!is.na(idade_revolu) & idade_revolu >= 15, 1L, 0L)
  individuo_derivado$UNIVERSO_MULHER_12_MAIS <- ifelse(eq_codigo(get_chr(individuo_derivado, "IND0030"), 2) & !is.na(idade_revolu) & idade_revolu >= 12, 1L, 0L)
  individuo_derivado$UNIVERSO_MULHER_12_49 <- ifelse(eq_codigo(get_chr(individuo_derivado, "IND0030"), 2) & !is.na(idade_revolu) & idade_revolu >= 12 & idade_revolu <= 49, 1L, 0L)
  
  # Variáveis escolares sintéticas.
  if ("IND0255" %in% names(individuo_derivado)) {
    individuo_derivado$IND0255_MODIF_PLAUS <- get_num(individuo_derivado, "IND0255") - 3
  }
  
  if ("IND0256" %in% names(individuo_derivado)) {
    individuo_derivado$IND0256_MODIF_PLAUS <- get_num(individuo_derivado, "IND0256") - 3
  }
  
  if ("IND0265" %in% names(individuo_derivado)) {
    individuo_derivado$IND0265_MODIF_PLAUS <- get_num(individuo_derivado, "IND0265") - 3
  }
  
  if ("IND0266" %in% names(individuo_derivado)) {
    individuo_derivado$IND0266_MODIF_PLAUS <- get_num(individuo_derivado, "IND0266") - 3
  }
  
  individuo_derivado$TOT_ANNEES_FREQUENTE_1_PLAUS <- primeiro_numero_preenchido(
    individuo_derivado,
    c("IND0251", "IND0252", "IND0253", "IND0254", "IND0255_MODIF_PLAUS", "IND0256_MODIF_PLAUS")
  )
  
  individuo_derivado$TOT_ANNEES_FREQUENTE_2_PLAUS <- primeiro_numero_preenchido(
    individuo_derivado,
    c("IND0261", "IND0262", "IND0263", "IND0264", "IND0265_MODIF_PLAUS", "IND0266_MODIF_PLAUS")
  )
  
  ind0240 <- get_chr(individuo_derivado, "IND0240")
  
  individuo_derivado$TOT_ANNEES_FREQUENTE_1_2_PLAUS <- NA_real_
  idx <- eq_codigo(ind0240, 1)
  individuo_derivado$TOT_ANNEES_FREQUENTE_1_2_PLAUS[idx] <- individuo_derivado$TOT_ANNEES_FREQUENTE_1_PLAUS[idx]
  idx <- eq_codigo(ind0240, 2)
  individuo_derivado$TOT_ANNEES_FREQUENTE_1_2_PLAUS[idx] <- individuo_derivado$TOT_ANNEES_FREQUENTE_2_PLAUS[idx]
  
  # Atividade econômica.
  ind0350 <- get_chr(individuo_derivado, "IND0350")
  ind0361 <- get_chr(individuo_derivado, "IND0361")
  ind0362 <- get_chr(individuo_derivado, "IND0362")
  ind0363 <- get_chr(individuo_derivado, "IND0363")
  ind0364 <- get_chr(individuo_derivado, "IND0364")
  ind0365 <- get_chr(individuo_derivado, "IND0365")
  ind0366 <- get_chr(individuo_derivado, "IND0366")
  ind0367 <- get_chr(individuo_derivado, "IND0367")
  ind0368 <- get_chr(individuo_derivado, "IND0368")
  ind0370 <- get_chr(individuo_derivado, "IND0370")
  ind0380 <- get_chr(individuo_derivado, "IND0380")
  ind0381 <- get_chr(individuo_derivado, "IND0381")
  ind0390 <- get_chr(individuo_derivado, "IND0390")
  
  # Conforme a especificação da sala de veille, IND0368 não é usada para definir ativo ocupado.
  ativo_ocupado <- !is.na(idade_revolu) & idade_revolu >= 5 & (
    eq_codigo(ind0350, 1) |
      eq_codigo(ind0361, 1) |
      eq_codigo(ind0362, 1) |
      eq_codigo(ind0363, 1) |
      eq_codigo(ind0364, 1) |
      eq_codigo(ind0365, 1) |
      eq_codigo(ind0366, 1) |
      eq_codigo(ind0367, 1) |
      em_codigos_local(ind0370, 1:8)
  )
  
  individuo_derivado$ACTIF_OCCUPE_PLAUS <- ifelse(ativo_ocupado, 1L, 0L)
  
  chomage <- !is.na(idade_revolu) & idade_revolu >= 15 &
    !ativo_ocupado &
    eq_codigo(ind0380, 1) &
    (eq_codigo(ind0381, 1) | eq_codigo(ind0390, 1))
  
  individuo_derivado$CHOMAGE_PLAUS <- ifelse(chomage, 1L, 0L)
  
  # Estatuto de atividade 15+.
  statut_activite_15 <- rep(NA_integer_, nrow(individuo_derivado))
  idx_15 <- !is.na(idade_revolu) & idade_revolu >= 15
  
  statut_activite_15[idx_15 & ativo_ocupado] <- 1L
  statut_activite_15[idx_15 & is.na(statut_activite_15) & chomage] <- 2L
  
  vars_necessarias_ativos <- c("IND0350", "IND0361", "IND0362", "IND0363", "IND0364", "IND0365", "IND0366", "IND0367", "IND0368", "IND0369", "IND0370")
  mat_missing_ativos <- do.call(
    cbind,
    lapply(vars_necessarias_ativos, function(v) campo_vazio(get_chr(individuo_derivado, v)))
  )
  
  if (is.null(dim(mat_missing_ativos))) {
    mat_missing_ativos <- matrix(mat_missing_ativos, ncol = 1)
  }
  
  todas_necessarias_missing <- rowSums(mat_missing_ativos, na.rm = TRUE) == length(vars_necessarias_ativos)
  
  idx <- idx_15 & is.na(statut_activite_15) & todas_necessarias_missing
  statut_activite_15[idx] <- 9L
  
  idx <- idx_15 & is.na(statut_activite_15) &
    (em_codigos_local(ind0381, 8) | campo_vazio(ind0381)) &
    (em_codigos_local(ind0390, 3) | campo_vazio(ind0390))
  statut_activite_15[idx] <- 9L
  
  idx <- idx_15 & is.na(statut_activite_15)
  statut_activite_15[idx] <- 3L
  
  individuo_derivado$STATUT_ACTIVITE_15_PLAUS <- statut_activite_15
  individuo_derivado$MISSING_STAT_ACTIVITE_15_PLAUS <- ifelse(idx_15 & statut_activite_15 == 9L, 1L, 0L)
  
  # Estatuto de atividade 5 a 14.
  statut_activite_5_14 <- rep(NA_integer_, nrow(individuo_derivado))
  idx_5_14 <- !is.na(idade_revolu) & idade_revolu >= 5 & idade_revolu <= 14
  
  statut_activite_5_14[idx_5_14 & ativo_ocupado] <- 1L
  
  todas_cobertura_nao <- eq_codigo(ind0350, 2) &
    eq_codigo(ind0361, 2) &
    eq_codigo(ind0362, 2) &
    eq_codigo(ind0363, 2) &
    eq_codigo(ind0364, 2) &
    eq_codigo(ind0365, 2) &
    eq_codigo(ind0366, 2) &
    eq_codigo(ind0367, 2) &
    eq_codigo(ind0368, 2)
  
  statut_activite_5_14[idx_5_14 & is.na(statut_activite_5_14) & todas_cobertura_nao] <- 2L
  statut_activite_5_14[idx_5_14 & is.na(statut_activite_5_14)] <- 9L
  
  individuo_derivado$STATUT_ACTIVITE_5_14_PLAUS <- statut_activite_5_14
  
  # Fecundidade.
  individuo_derivado$FILHOS_NASCIDOS_VIVOS_DETALHE_PLAUS <- soma_campos(individuo_derivado, c("IND0501", "IND0502"))
  individuo_derivado$FILHOS_NASCIDOS_VIVOS_TOTAL_DECLARADO_PLAUS <- get_num(individuo_derivado, "IND0490")
  individuo_derivado$FILHOS_SOBREVIVENTES_TOTAL_PLAUS <- soma_campos(individuo_derivado, c("IND0511", "IND0512"))
  individuo_derivado$NASCIMENTOS_12M_TOTAL_PLAUS <- soma_campos(individuo_derivado, c("IND0514", "IND0515"))
  
  individuo_derivado$DIF_TOTAL_FILHOS_NASCIDOS_VIVOS_PLAUS <-
    individuo_derivado$FILHOS_NASCIDOS_VIVOS_DETALHE_PLAUS -
    individuo_derivado$FILHOS_NASCIDOS_VIVOS_TOTAL_DECLARADO_PLAUS
}


# ------------------------------------------------------------
# 6. Derivar variáveis de agregado
# ------------------------------------------------------------

agregado_derivado <- as.data.frame(base_agregado, stringsAsFactors = FALSE)

if (nrow(agregado_derivado) > 0) {
  
  agregado_derivado <- adicionar_campos_operacionais_padrao(agregado_derivado)
  
  if ("AFA000" %in% names(agregado_derivado)) {
    
    cont_ind <- if (nrow(base_individuo) > 0 && "AFA000" %in% names(base_individuo)) {
      base_individuo %>%
        filter(!campo_vazio(AFA000)) %>%
        count(AFA000, name = "QTD_INDIVIDUOS_CALC_PLAUS")
    } else {
      data.frame(AFA000 = character(), QTD_INDIVIDUOS_CALC_PLAUS = integer())
    }
    
    cont_emig <- if (nrow(base_emigracao) > 0 && "AFA000" %in% names(base_emigracao)) {
      base_emigracao %>%
        filter(!campo_vazio(AFA000)) %>%
        count(AFA000, name = "QTD_EMIGRANTES_CALC_PLAUS")
    } else {
      data.frame(AFA000 = character(), QTD_EMIGRANTES_CALC_PLAUS = integer())
    }
    
    cont_mort <- if (nrow(base_mortalidade) > 0 && "AFA000" %in% names(base_mortalidade)) {
      base_mortalidade %>%
        filter(!campo_vazio(AFA000)) %>%
        count(AFA000, name = "QTD_OBITOS_CALC_PLAUS")
    } else {
      data.frame(AFA000 = character(), QTD_OBITOS_CALC_PLAUS = integer())
    }
    
    agregado_derivado <- agregado_derivado %>%
      left_join(cont_ind, by = "AFA000") %>%
      left_join(cont_emig, by = "AFA000") %>%
      left_join(cont_mort, by = "AFA000")
    
    agregado_derivado$QTD_INDIVIDUOS_CALC_PLAUS[is.na(agregado_derivado$QTD_INDIVIDUOS_CALC_PLAUS)] <- 0L
    agregado_derivado$QTD_EMIGRANTES_CALC_PLAUS[is.na(agregado_derivado$QTD_EMIGRANTES_CALC_PLAUS)] <- 0L
    agregado_derivado$QTD_OBITOS_CALC_PLAUS[is.na(agregado_derivado$QTD_OBITOS_CALC_PLAUS)] <- 0L
  }
  
  # Variáveis numéricas auxiliares de totais declarados, se existirem.
  for (v in c("AFH001", "AFF002", "AFG002")) {
    if (v %in% names(agregado_derivado)) {
      agregado_derivado[[paste0(v, "_NUM_PLAUS")]] <- get_num(agregado_derivado, v)
    }
  }
}


# ------------------------------------------------------------
# 7. Derivar variáveis de alojamento e edifício
# ------------------------------------------------------------

alojamento_derivado <- as.data.frame(base_alojamento, stringsAsFactors = FALSE)
edificio_derivado <- as.data.frame(base_edificio, stringsAsFactors = FALSE)

if (nrow(alojamento_derivado) > 0) {
  alojamento_derivado <- adicionar_campos_operacionais_padrao(alojamento_derivado)
  
  for (v in c("ALA0130", "ALA0140", "ALA0150", "ALA0160")) {
    if (v %in% names(alojamento_derivado)) {
      alojamento_derivado[[paste0(v, "_NUM_PLAUS")]] <- get_num(alojamento_derivado, v)
    }
  }
}

if (nrow(edificio_derivado) > 0) {
  edificio_derivado <- adicionar_campos_operacionais_padrao(edificio_derivado)
}


# ------------------------------------------------------------
# 8. Derivar variáveis de emigração internacional
# ------------------------------------------------------------

emigracao_derivada <- as.data.frame(base_emigracao, stringsAsFactors = FALSE)

if (nrow(emigracao_derivada) > 0) {
  emigracao_derivada <- adicionar_campos_operacionais_padrao(emigracao_derivada)
  
  emigracao_derivada$IDADE_PARTIDA_PLAUS <- get_num(emigracao_derivada, "EMA003")
  emigracao_derivada$MES_PARTIDA_PLAUS <- get_num(emigracao_derivada, "EMA004")
  emigracao_derivada$ANO_PARTIDA_PLAUS <- get_num(emigracao_derivada, "EMA004A")
  
  emigracao_derivada$DATA_PARTIDA_APROX_PLAUS <- ifelse(
    is.na(emigracao_derivada$MES_PARTIDA_PLAUS) | is.na(emigracao_derivada$ANO_PARTIDA_PLAUS),
    NA_character_,
    sprintf("%04d-%02d-15", as.integer(emigracao_derivada$ANO_PARTIDA_PLAUS), as.integer(emigracao_derivada$MES_PARTIDA_PLAUS))
  )
}


# ------------------------------------------------------------
# 9. Derivar variáveis de mortalidade
# ------------------------------------------------------------

mortalidade_derivada <- as.data.frame(base_mortalidade, stringsAsFactors = FALSE)

if (nrow(mortalidade_derivada) > 0) {
  mortalidade_derivada <- adicionar_campos_operacionais_padrao(mortalidade_derivada)
  
  moa002a <- get_chr(mortalidade_derivada, "MOA002A")
  idade_morte_anos <- rep(NA_real_, nrow(mortalidade_derivada))
  idade_morte_anos[eq_codigo(moa002a, 1)] <- 0
  idade_morte_anos[eq_codigo(moa002a, 2)] <- 0
  idade_morte_anos[eq_codigo(moa002a, 3)] <- get_num(mortalidade_derivada, "MOA004")[eq_codigo(moa002a, 3)]
  
  if ("IDADE_FALECIDO_EM_ANOS_SERVIDOR" %in% names(mortalidade_derivada)) {
    idade_servidor_morte <- get_num(mortalidade_derivada, "IDADE_FALECIDO_EM_ANOS_SERVIDOR")
    idx <- is.na(idade_morte_anos) & !is.na(idade_servidor_morte)
    idade_morte_anos[idx] <- idade_servidor_morte[idx]
  }
  
  mortalidade_derivada$IDADE_FALECIDO_ANOS_PLAUS <- idade_morte_anos
  mortalidade_derivada$UNIVERSO_MORTALIDADE_MATERNA_PLAUS <- ifelse(
    eq_codigo(get_chr(mortalidade_derivada, "MOA001"), 2) &
      !is.na(idade_morte_anos) &
      idade_morte_anos >= 12 &
      idade_morte_anos <= 49,
    1L,
    0L
  )
  
  dia_obito <- get_num(mortalidade_derivada, "MOA006A")
  mes_obito <- get_num(mortalidade_derivada, "MOA006B")
  ano_obito <- get_num(mortalidade_derivada, "MOA006C")
  dia_obito_calc <- dia_obito
  dia_obito_calc[is.na(dia_obito_calc) | dia_obito_calc == 0] <- 15
  
  mortalidade_derivada$DATA_OBITO_APROX_PLAUS <- ifelse(
    is.na(mes_obito) | is.na(ano_obito),
    NA_character_,
    sprintf("%04d-%02d-%02d", as.integer(ano_obito), as.integer(mes_obito), as.integer(dia_obito_calc))
  )
}


# ------------------------------------------------------------
# 10. Atualizar base de indivíduos com contexto de agregado derivado
# ------------------------------------------------------------

if (nrow(individuo_derivado) > 0 && nrow(agregado_derivado) > 0 && "AFA000" %in% names(individuo_derivado) && "AFA000" %in% names(agregado_derivado)) {
  
  campos_agregado_para_individuo <- c(
    "AFA000",
    "QTD_INDIVIDUOS_CALC_PLAUS",
    "QTD_EMIGRANTES_CALC_PLAUS",
    "QTD_OBITOS_CALC_PLAUS"
  )
  
  campos_agregado_para_individuo <- campos_agregado_para_individuo[campos_agregado_para_individuo %in% names(agregado_derivado)]
  
  if (length(campos_agregado_para_individuo) > 1) {
    individuo_derivado <- individuo_derivado %>%
      select(-any_of(setdiff(campos_agregado_para_individuo, "AFA000"))) %>%
      left_join(
        agregado_derivado[, campos_agregado_para_individuo, drop = FALSE],
        by = "AFA000"
      )
  }
}


# ------------------------------------------------------------
# 11. Organizar lista de bases derivadas
# ------------------------------------------------------------

bases_plausibilidade_derivadas <- list(
  edificio = edificio_derivado,
  alojamento = alojamento_derivado,
  agregado = agregado_derivado,
  individuo = individuo_derivado,
  agregado_emigracao = emigracao_derivada,
  agregado_mortalidade = mortalidade_derivada,
  individuo_contexto = individuo_derivado
)


# ------------------------------------------------------------
# 12. Dicionário das principais variáveis derivadas
# ------------------------------------------------------------

dicionario_variaveis_derivadas <- data.frame(
  base = c(
    "individuo", "individuo", "individuo", "individuo", "individuo",
    "individuo", "individuo", "individuo", "individuo", "individuo",
    "individuo", "individuo", "individuo", "individuo", "individuo",
    "agregado", "agregado", "agregado",
    "emigracao", "emigracao", "emigracao",
    "mortalidade", "mortalidade", "mortalidade"
  ),
  variavel = c(
    "DATA_NASCIMENTO_PLAUSIBILIDADE",
    "IDADE_POR_DATA_PLAUSIBILIDADE",
    "IDADE_REVOLU_PLAUSIBILIDADE",
    "FONTE_IDADE_PLAUSIBILIDADE",
    "FLAG_IDADE_100_MAIS",
    "UNIVERSO_5_14",
    "UNIVERSO_15_MAIS",
    "UNIVERSO_MULHER_12_MAIS",
    "UNIVERSO_MULHER_12_49",
    "TOT_ANNEES_FREQUENTE_1_PLAUS",
    "TOT_ANNEES_FREQUENTE_2_PLAUS",
    "TOT_ANNEES_FREQUENTE_1_2_PLAUS",
    "ACTIF_OCCUPE_PLAUS",
    "CHOMAGE_PLAUS",
    "STATUT_ACTIVITE_15_PLAUS",
    "QTD_INDIVIDUOS_CALC_PLAUS",
    "QTD_EMIGRANTES_CALC_PLAUS",
    "QTD_OBITOS_CALC_PLAUS",
    "IDADE_PARTIDA_PLAUS",
    "MES_PARTIDA_PLAUS",
    "ANO_PARTIDA_PLAUS",
    "IDADE_FALECIDO_ANOS_PLAUS",
    "UNIVERSO_MORTALIDADE_MATERNA_PLAUS",
    "DATA_OBITO_APROX_PLAUS"
  ),
  descricao = c(
    "Data de nascimento aproximada para análise de plausibilidade, usando dia 15 quando falta dia e 01/07 quando só há ano.",
    "Idade em anos calculada a partir da data de nascimento aproximada e da data de referência.",
    "Idade em anos usada pela plausibilidade, priorizando idade servidor, idade XML, data recalculada, idade presumida e idade em meses.",
    "Fonte usada para definir IDADE_REVOLU_PLAUSIBILIDADE.",
    "Indicador de idade igual ou superior a 100 anos.",
    "Indicador de pessoas de 5 a 14 anos.",
    "Indicador de pessoas de 15 anos ou mais.",
    "Indicador de mulheres de 12 anos ou mais.",
    "Indicador de mulheres de 12 a 49 anos.",
    "Anos/nível frequentado atualmente, sintetizado a partir das variáveis escolares disponíveis.",
    "Anos/nível concluído ou último frequentado, sintetizado a partir das variáveis escolares disponíveis.",
    "Variável sintética de anos de educação combinando frequência atual e última frequência.",
    "Indicador derivado de ativo ocupado para análise de plausibilidade.",
    "Indicador derivado de desemprego em definição ampliada para análise de plausibilidade.",
    "Status de atividade para pessoas de 15 anos ou mais: 1 ocupado, 2 chômeur, 3 inativo, 9 não determinado.",
    "Número de indivíduos associados ao agregado na base de indivíduos válida.",
    "Número de emigrantes associados ao agregado na base de emigração válida.",
    "Número de óbitos associados ao agregado na base de mortalidade válida.",
    "Idade do emigrante no momento da partida.",
    "Mês de partida do emigrante.",
    "Ano de partida do emigrante.",
    "Idade do falecido em anos para análise de plausibilidade.",
    "Indicador de óbito de mulher de 12 a 49 anos, universo da mortalidade materna.",
    "Data aproximada de óbito para análise de plausibilidade."
  ),
  stringsAsFactors = FALSE
)


# ------------------------------------------------------------
# 13. Resumo das variáveis derivadas
# ------------------------------------------------------------

resumo_variaveis_derivadas <- data.frame(
  base = c("edificio", "alojamento", "agregado", "individuo", "agregado_emigracao", "agregado_mortalidade"),
  registros = c(
    nrow(edificio_derivado),
    nrow(alojamento_derivado),
    nrow(agregado_derivado),
    nrow(individuo_derivado),
    nrow(emigracao_derivada),
    nrow(mortalidade_derivada)
  ),
  colunas = c(
    ncol(edificio_derivado),
    ncol(alojamento_derivado),
    ncol(agregado_derivado),
    ncol(individuo_derivado),
    ncol(emigracao_derivada),
    ncol(mortalidade_derivada)
  ),
  stringsAsFactors = FALSE
)

resumo_indicadores_chave <- data.frame(
  indicador = c(
    "individuos_com_idade_determinada",
    "individuos_idade_100_mais",
    "pessoas_15_mais",
    "ativos_ocupados_plaus",
    "chomeurs_plaus",
    "status_atividade_15_nao_determinado",
    "mulheres_12_49",
    "agregados_com_individuos",
    "emigrantes_com_idade_partida",
    "obitos_com_idade_derivada"
  ),
  valor = c(
    ifelse(nrow(individuo_derivado) > 0, sum(!is.na(individuo_derivado$IDADE_REVOLU_PLAUSIBILIDADE), na.rm = TRUE), 0),
    ifelse(nrow(individuo_derivado) > 0, sum(individuo_derivado$FLAG_IDADE_100_MAIS == 1, na.rm = TRUE), 0),
    ifelse(nrow(individuo_derivado) > 0, sum(individuo_derivado$UNIVERSO_15_MAIS == 1, na.rm = TRUE), 0),
    ifelse(nrow(individuo_derivado) > 0, sum(individuo_derivado$ACTIF_OCCUPE_PLAUS == 1, na.rm = TRUE), 0),
    ifelse(nrow(individuo_derivado) > 0, sum(individuo_derivado$CHOMAGE_PLAUS == 1, na.rm = TRUE), 0),
    ifelse(nrow(individuo_derivado) > 0, sum(individuo_derivado$MISSING_STAT_ACTIVITE_15_PLAUS == 1, na.rm = TRUE), 0),
    ifelse(nrow(individuo_derivado) > 0, sum(individuo_derivado$UNIVERSO_MULHER_12_49 == 1, na.rm = TRUE), 0),
    ifelse(nrow(agregado_derivado) > 0 && "QTD_INDIVIDUOS_CALC_PLAUS" %in% names(agregado_derivado), sum(agregado_derivado$QTD_INDIVIDUOS_CALC_PLAUS > 0, na.rm = TRUE), 0),
    ifelse(nrow(emigracao_derivada) > 0, sum(!is.na(emigracao_derivada$IDADE_PARTIDA_PLAUS), na.rm = TRUE), 0),
    ifelse(nrow(mortalidade_derivada) > 0, sum(!is.na(mortalidade_derivada$IDADE_FALECIDO_ANOS_PLAUS), na.rm = TRUE), 0)
  ),
  stringsAsFactors = FALSE
)


# ------------------------------------------------------------
# 14. Salvar objetos e resumos
# ------------------------------------------------------------

arquivo_individuo_derivado <- criar_nome_arquivo_plausibilidade(pasta_variaveis_derivadas, "base_individuo_derivada_plausibilidade", "rds")
arquivo_agregado_derivado <- criar_nome_arquivo_plausibilidade(pasta_variaveis_derivadas, "base_agregado_derivada_plausibilidade", "rds")
arquivo_alojamento_derivado <- criar_nome_arquivo_plausibilidade(pasta_variaveis_derivadas, "base_alojamento_derivada_plausibilidade", "rds")
arquivo_edificio_derivado <- criar_nome_arquivo_plausibilidade(pasta_variaveis_derivadas, "base_edificio_derivada_plausibilidade", "rds")
arquivo_emigracao_derivada <- criar_nome_arquivo_plausibilidade(pasta_variaveis_derivadas, "base_agregado_emigracao_derivada_plausibilidade", "rds")
arquivo_mortalidade_derivada <- criar_nome_arquivo_plausibilidade(pasta_variaveis_derivadas, "base_agregado_mortalidade_derivada_plausibilidade", "rds")
arquivo_bases_derivadas_lista <- criar_nome_arquivo_plausibilidade(pasta_variaveis_derivadas, "bases_plausibilidade_derivadas_lista", "rds")

arquivo_resumo_variaveis_derivadas <- criar_nome_arquivo_plausibilidade(pasta_variaveis_derivadas, "resumo_variaveis_derivadas_plausibilidade", "csv")
arquivo_resumo_indicadores_chave <- criar_nome_arquivo_plausibilidade(pasta_variaveis_derivadas, "resumo_indicadores_chave_derivados_plausibilidade", "csv")
arquivo_dicionario_variaveis_derivadas <- criar_nome_arquivo_plausibilidade(pasta_variaveis_derivadas, "dicionario_variaveis_derivadas_plausibilidade", "csv")
arquivo_html_variaveis_derivadas <- criar_nome_arquivo_plausibilidade(pasta_variaveis_derivadas, "relatorio_variaveis_derivadas_plausibilidade", "html")

salvar_rds_seguro(individuo_derivado, arquivo_individuo_derivado)
salvar_rds_seguro(agregado_derivado, arquivo_agregado_derivado)
salvar_rds_seguro(alojamento_derivado, arquivo_alojamento_derivado)
salvar_rds_seguro(edificio_derivado, arquivo_edificio_derivado)
salvar_rds_seguro(emigracao_derivada, arquivo_emigracao_derivada)
salvar_rds_seguro(mortalidade_derivada, arquivo_mortalidade_derivada)
salvar_rds_seguro(bases_plausibilidade_derivadas, arquivo_bases_derivadas_lista)

salvar_csv_seguro(resumo_variaveis_derivadas, arquivo_resumo_variaveis_derivadas)
salvar_csv_seguro(resumo_indicadores_chave, arquivo_resumo_indicadores_chave)
salvar_csv_seguro(dicionario_variaveis_derivadas, arquivo_dicionario_variaveis_derivadas)


# ------------------------------------------------------------
# 15. Gerar relatório HTML
# ------------------------------------------------------------

total_registros_derivados <- sum(resumo_variaveis_derivadas$registros, na.rm = TRUE)
total_variaveis_documentadas <- nrow(dicionario_variaveis_derivadas)
total_individuos <- nrow(individuo_derivado)
total_agregados <- nrow(agregado_derivado)
total_ind_idade_100 <- ifelse(nrow(individuo_derivado) > 0, sum(individuo_derivado$FLAG_IDADE_100_MAIS == 1, na.rm = TRUE), 0)

html_variaveis_derivadas <- paste0(
  "<!DOCTYPE html>
<html lang='pt'>
<head>
<meta charset='UTF-8'>
<title>Variáveis Derivadas de Plausibilidade - RGPH4</title>
", estilo_html_plausibilidade, "
</head>
<body>

<h1>Variáveis Derivadas para Análise de Plausibilidade - RGPH4</h1>
<p class='subtitulo'>Execução: ", escapar_html(as.character(data_hora_execucao_plausibilidade)), " | ID: ", escapar_html(id_execucao_plausibilidade), "</p>

<div class='cards'>
  <div class='card'><div class='numero'>", total_registros_derivados, "</div><div class='rotulo'>Registros nas bases derivadas</div></div>
  <div class='card'><div class='numero'>", total_individuos, "</div><div class='rotulo'>Indivíduos derivados</div></div>
  <div class='card'><div class='numero'>", total_agregados, "</div><div class='rotulo'>Agregados derivados</div></div>
  <div class='card alerta'><div class='numero'>", total_variaveis_documentadas, "</div><div class='rotulo'>Variáveis documentadas</div></div>
  <div class='card problema'><div class='numero'>", total_ind_idade_100, "</div><div class='rotulo'>Indivíduos 100 anos ou mais</div></div>
</div>

<div class='nota'>
Este relatório confirma a criação das variáveis derivadas usadas na análise de plausibilidade. Esta etapa não classifica erro nem gera alerta de campo; apenas prepara idade, universos, status de atividade, variáveis escolares sintéticas, totais de fecundidade e contagens por agregado.
</div>

<h2>Resumo das bases derivadas</h2>
<table>
  <tr><th>Base</th><th>Registros</th><th>Colunas</th></tr>
  ", gerar_linhas_tabela_html(resumo_variaveis_derivadas, c("base", "registros", "colunas"), "Nenhuma base derivada."), "
</table>

<h2>Indicadores-chave derivados</h2>
<table>
  <tr><th>Indicador</th><th>Valor</th></tr>
  ", gerar_linhas_tabela_html(resumo_indicadores_chave, c("indicador", "valor"), "Nenhum indicador-chave calculado."), "
</table>

<h2>Dicionário das principais variáveis derivadas</h2>
<table>
  <tr><th>Base</th><th>Variável</th><th>Descrição</th></tr>
  ", gerar_linhas_tabela_html(dicionario_variaveis_derivadas, c("base", "variavel", "descricao"), "Nenhuma variável derivada documentada."), "
</table>

<h2>Arquivos gerados</h2>
<table>
  <tr><th>Produto</th><th>Arquivo</th></tr>
  <tr><td>Base indivíduo derivada RDS</td><td>", escapar_html(arquivo_individuo_derivado), "</td></tr>
  <tr><td>Base agregado derivada RDS</td><td>", escapar_html(arquivo_agregado_derivado), "</td></tr>
  <tr><td>Base alojamento derivada RDS</td><td>", escapar_html(arquivo_alojamento_derivado), "</td></tr>
  <tr><td>Base edifício derivada RDS</td><td>", escapar_html(arquivo_edificio_derivado), "</td></tr>
  <tr><td>Base emigração derivada RDS</td><td>", escapar_html(arquivo_emigracao_derivada), "</td></tr>
  <tr><td>Base mortalidade derivada RDS</td><td>", escapar_html(arquivo_mortalidade_derivada), "</td></tr>
  <tr><td>Lista de bases derivadas RDS</td><td>", escapar_html(arquivo_bases_derivadas_lista), "</td></tr>
  <tr><td>Resumo bases derivadas CSV</td><td>", escapar_html(arquivo_resumo_variaveis_derivadas), "</td></tr>
  <tr><td>Indicadores-chave CSV</td><td>", escapar_html(arquivo_resumo_indicadores_chave), "</td></tr>
  <tr><td>Dicionário variáveis derivadas CSV</td><td>", escapar_html(arquivo_dicionario_variaveis_derivadas), "</td></tr>
  <tr><td>Relatório HTML</td><td>", escapar_html(arquivo_html_variaveis_derivadas), "</td></tr>
</table>

<p class='rodape'>
Relatório gerado pela rotina 22_criar_variaveis_derivadas_plausibilidade.R.
</p>

</body>
</html>"
)

writeLines(html_variaveis_derivadas, arquivo_html_variaveis_derivadas, useBytes = TRUE)


# ------------------------------------------------------------
# 16. Mensagem final
# ------------------------------------------------------------

if (isTRUE(opcoes_plausibilidade$mostrar_mensagens_console)) {
  cat("============================================================\n")
  cat("Criação de variáveis derivadas de plausibilidade concluída\n")
  cat("ID da execução:", id_execucao_plausibilidade, "\n")
  cat("Registros derivados:", total_registros_derivados, "\n")
  cat("Indivíduos derivados:", total_individuos, "\n")
  cat("Agregados derivados:", total_agregados, "\n")
  cat("Lista RDS das bases derivadas:", arquivo_bases_derivadas_lista, "\n")
  cat("Resumo CSV:", arquivo_resumo_variaveis_derivadas, "\n")
  cat("Relatório HTML:", arquivo_html_variaveis_derivadas, "\n")
  cat("============================================================\n")
}
