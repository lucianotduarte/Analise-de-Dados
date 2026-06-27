# ============================================================
# 05_preparar_bases_derivadas.R
# RGPH4 - Preparação das bases de validação e variáveis derivadas
# ============================================================
# Objetivo:
# - Receber as bases carregadas pelo script 03_ler_dados_brutos.R;
# - Padronizar nomes de módulos e colunas;
# - Criar variáveis auxiliares/derivadas necessárias à validação;
# - Garantir, no mínimo, a criação da idade calculada no servidor na base
#   de indivíduo: IDADE_INDIVIDUO_EM_ANOS_SERVIDOR;
# - Inicializar STATUS_VALIDACAO e MARCA_VALIDACAO em todas as bases;
# - Gravar as bases de validação em RDS na pasta bases_validacao.
#
# Este script NÃO apaga registros e NÃO altera os campos originais recebidos.
# As variáveis derivadas são acrescentadas às bases de validação.
# ============================================================


# ------------------------------------------------------------
# 1. Pacotes necessários
# ------------------------------------------------------------

library(dplyr)
library(readr)
library(stringr)


# ------------------------------------------------------------
# 2. Verificações iniciais e pastas
# ------------------------------------------------------------

if (!exists("id_execucao")) {
  stop("Objeto 'id_execucao' não existe. Execute antes o script 01_configuracao.R.")
}

if (!exists("data_hora_execucao")) {
  data_hora_execucao <- Sys.time()
}

if (!exists("pasta_resumos")) {
  if (exists("pasta_output")) {
    pasta_resumos <- file.path(pasta_output, "resumos")
  } else {
    stop("Objeto 'pasta_resumos' não existe. Execute antes o script 01_configuracao.R.")
  }
}

if (!exists("pasta_relatorios")) {
  if (exists("pasta_output")) {
    pasta_relatorios <- file.path(pasta_output, "relatorios")
  } else {
    stop("Objeto 'pasta_relatorios' não existe. Execute antes o script 01_configuracao.R.")
  }
}

if (!exists("pasta_bases_validacao")) {
  if (exists("pasta_output")) {
    pasta_bases_validacao <- file.path(pasta_output, "bases_validacao")
  } else {
    pasta_bases_validacao <- file.path(dirname(pasta_resumos), "bases_validacao")
  }
}

if (!exists("data_referencia_idade")) {
  warning("Objeto 'data_referencia_idade' não existe. Usando 2026-06-01 como referência provisória.")
  data_referencia_idade <- as.Date("2026-06-01")
}

data_referencia_idade <- as.Date(data_referencia_idade)

for (p in c(pasta_resumos, pasta_relatorios, pasta_bases_validacao)) {
  if (!dir.exists(p)) {
    dir.create(p, recursive = TRUE, showWarnings = FALSE)
  }
}

# Se a lista 'bases' não existir, tenta montar a partir de objetos já carregados.
if (!exists("bases")) {
  bases <- list()
}

objetos_base_esperados <- c(
  "edificio",
  "alojamento",
  "agregado",
  "individuo",
  "agregado_emigracao",
  "agregado_mortalidade"
)

for (obj in objetos_base_esperados) {
  if (!(obj %in% names(bases)) && exists(obj, envir = .GlobalEnv)) {
    valor <- get(obj, envir = .GlobalEnv)
    if (is.data.frame(valor)) {
      bases[[obj]] <- valor
    }
  }
}

if (length(bases) == 0) {
  stop("Nenhuma base foi encontrada. Execute antes o script 03_ler_dados_brutos.R.")
}


# ------------------------------------------------------------
# 3. Funções auxiliares gerais
# ------------------------------------------------------------

campo_vazio <- function(x) {
  is.na(x) | trimws(as.character(x)) == ""
}

converter_numero <- function(x) {
  x <- trimws(as.character(x))
  x[campo_vazio(x)] <- NA_character_
  x <- gsub(",", ".", x, fixed = TRUE)
  suppressWarnings(as.numeric(x))
}

converter_inteiro <- function(x) {
  suppressWarnings(as.integer(converter_numero(x)))
}

igual_codigo <- function(x, codigo) {
  trimws(as.character(x)) == as.character(codigo)
}

em_codigos <- function(x, codigos) {
  trimws(as.character(x)) %in% as.character(codigos)
}

normalizar_texto <- function(x) {
  x <- as.character(x)
  x <- iconv(x, from = "UTF-8", to = "ASCII//TRANSLIT")
  x <- tolower(x)
  x <- gsub("[^a-z0-9]+", "_", x)
  x <- gsub("^_+|_+$", "", x)
  x
}

normalizar_nome_modulo <- function(nome) {
  n <- normalizar_texto(nome)

  mapa <- c(
    edificio = "edificio",
    edificio_estrutura = "edificio",
    estrutura = "edificio",
    alojamento = "alojamento",
    agregado = "agregado",
    agregado_familiar = "agregado",
    individuo = "individuo",
    individuo_familiar = "individuo",
    individuo_agregado = "individuo",
    listagem = "individuo",
    agregado_listagem = "individuo",
    emigracao = "agregado_emigracao",
    emigracao_internacional = "agregado_emigracao",
    agregado_emigracao = "agregado_emigracao",
    mortalidade = "agregado_mortalidade",
    agregado_mortalidade = "agregado_mortalidade"
  )

  ifelse(n %in% names(mapa), unname(mapa[n]), n)
}

padronizar_nomes_colunas <- function(df) {
  if (is.null(df) || !is.data.frame(df)) return(df)
  nomes <- trimws(names(df))
  nomes <- iconv(nomes, from = "UTF-8", to = "ASCII//TRANSLIT")
  nomes <- toupper(nomes)
  nomes <- gsub("[^A-Z0-9_]+", "_", nomes)
  nomes <- gsub("^_+|_+$", "", nomes)
  names(df) <- make.unique(nomes, sep = "_")
  df
}

pegar_coluna <- function(df, var) {
  var <- toupper(var)
  if (var %in% names(df)) {
    as.character(df[[var]])
  } else {
    rep(NA_character_, nrow(df))
  }
}

pegar_numero <- function(df, var) {
  var <- toupper(var)
  if (var %in% names(df)) {
    converter_numero(df[[var]])
  } else {
    rep(NA_real_, nrow(df))
  }
}

criar_chave <- function(df, vars) {
  vars <- toupper(vars)
  vars_existentes <- vars[vars %in% names(df)]

  if (length(vars_existentes) == 0) {
    return(rep(NA_character_, nrow(df)))
  }

  partes <- lapply(vars_existentes, function(v) {
    x <- as.character(df[[v]])
    x[campo_vazio(x)] <- ""
    x
  })

  do.call(paste, c(partes, sep = "|"))
}

criar_data_segura <- function(dia, mes, ano) {
  dia <- converter_inteiro(dia)
  mes <- converter_inteiro(mes)
  ano <- converter_inteiro(ano)

  dia[!is.na(dia) & dia <= 0] <- NA_integer_
  mes[!is.na(mes) & mes <= 0] <- NA_integer_
  ano[!is.na(ano) & ano <= 0] <- NA_integer_

  data_txt <- ifelse(
    is.na(dia) | is.na(mes) | is.na(ano),
    NA_character_,
    sprintf("%04d-%02d-%02d", ano, mes, dia)
  )

  data <- suppressWarnings(as.Date(data_txt))

  # Garante que datas inexistentes no calendário permaneçam NA.
  data
}

calcular_idade_anos <- function(data_nascimento, data_ref) {
  data_nascimento <- as.Date(data_nascimento)
  data_ref <- as.Date(data_ref)
  idade <- rep(NA_real_, length(data_nascimento))

  ok <- !is.na(data_nascimento) & !is.na(data_ref)

  if (sum(ok) > 0) {
    ano_ref <- as.integer(format(data_ref, "%Y"))
    mesdia_ref <- as.integer(format(data_ref, "%m%d"))
    ano_nasc <- as.integer(format(data_nascimento[ok], "%Y"))
    mesdia_nasc <- as.integer(format(data_nascimento[ok], "%m%d"))

    idade_calc <- ano_ref - ano_nasc
    idade_calc <- idade_calc - ifelse(mesdia_ref < mesdia_nasc, 1, 0)
    idade[ok] <- idade_calc
  }

  idade
}

soma_segura <- function(x, y) {
  x_num <- converter_numero(x)
  y_num <- converter_numero(y)
  resultado <- x_num + y_num
  resultado[is.na(x_num) & is.na(y_num)] <- NA_real_
  resultado
}

alguma_variavel_codigo <- function(df, vars, codigo) {
  vars <- toupper(vars)
  vars_existentes <- vars[vars %in% names(df)]

  if (length(vars_existentes) == 0) {
    return(rep(FALSE, nrow(df)))
  }

  matriz <- do.call(
    cbind,
    lapply(vars_existentes, function(v) igual_codigo(df[[v]], codigo))
  )

  if (is.null(dim(matriz))) matriz <- matrix(matriz, ncol = 1)
  rowSums(matriz, na.rm = TRUE) > 0
}

inicializar_base_validacao_05 <- function(base) {
  if (is.null(base) || !is.data.frame(base)) return(base)

  if (!("STATUS_VALIDACAO" %in% names(base))) base$STATUS_VALIDACAO <- "VALIDO"
  if (!("MARCA_VALIDACAO" %in% names(base))) base$MARCA_VALIDACAO <- ""
  if (!("QTD_FALHAS_VALIDACAO" %in% names(base))) base$QTD_FALHAS_VALIDACAO <- 0L
  if (!("QTD_FALHAS_CRITICAS_VALIDACAO" %in% names(base))) base$QTD_FALHAS_CRITICAS_VALIDACAO <- 0L
  if (!("QTD_FALHAS_ALTAS_VALIDACAO" %in% names(base))) base$QTD_FALHAS_ALTAS_VALIDACAO <- 0L
  if (!("QTD_FALHAS_MEDIAS_VALIDACAO" %in% names(base))) base$QTD_FALHAS_MEDIAS_VALIDACAO <- 0L
  if (!("QTD_FALHAS_ATENCAO_VALIDACAO" %in% names(base))) base$QTD_FALHAS_ATENCAO_VALIDACAO <- 0L
  if (!("GRAVIDADE_MAXIMA_VALIDACAO" %in% names(base))) base$GRAVIDADE_MAXIMA_VALIDACAO <- ""

  base
}

gravar_base_validacao_05 <- function(base, nome_modulo) {
  if (is.null(base) || !is.data.frame(base)) return(invisible(NULL))

  if (!dir.exists(pasta_bases_validacao)) {
    dir.create(pasta_bases_validacao, recursive = TRUE, showWarnings = FALSE)
  }

  # Padrão solicitado:
  # - Não gravar <modulo>_validacao_atual.rds
  # - Não gravar <modulo>_validacao_<id_execucao>.rds
  # - Gravar somente <modulo>_validacao.rds
  arquivo_unico <- file.path(
    pasta_bases_validacao,
    paste0(nome_modulo, "_validacao.rds")
  )

  # Remove versões antigas do próprio módulo, se existirem, para evitar confusão.
  arquivos_antigos <- list.files(
    pasta_bases_validacao,
    pattern = paste0("^", nome_modulo, "_validacao(_atual|_[0-9].*)\\.rds$"),
    full.names = TRUE
  )

  if (length(arquivos_antigos) > 0) {
    file.remove(arquivos_antigos)
  }

  saveRDS(base, arquivo_unico)

  invisible(list(arquivo = arquivo_unico))
}


# ------------------------------------------------------------
# 4. Padronizar lista de bases e nomes de colunas
# ------------------------------------------------------------

bases_padronizadas <- list()

for (nome_original in names(bases)) {
  base_temp <- bases[[nome_original]]

  if (is.null(base_temp) || !is.data.frame(base_temp)) {
    next
  }

  nome_padrao <- normalizar_nome_modulo(nome_original)
  base_temp <- padronizar_nomes_colunas(base_temp)

  if (nome_padrao %in% names(bases_padronizadas)) {
    warning(paste0(
      "Mais de uma base foi associada ao módulo '", nome_padrao,
      "'. Mantida a primeira ocorrência e ignorada: ", nome_original
    ))
  } else {
    bases_padronizadas[[nome_padrao]] <- base_temp
  }
}

bases <- bases_padronizadas

# Garante que todos os módulos esperados existam na lista, mesmo vazios.
modulos_padrao <- c(
  "edificio",
  "alojamento",
  "agregado",
  "individuo",
  "agregado_emigracao",
  "agregado_mortalidade"
)

for (m in modulos_padrao) {
  if (!(m %in% names(bases))) {
    bases[[m]] <- data.frame(stringsAsFactors = FALSE)
  }
}


# ------------------------------------------------------------
# 5. Chaves padronizadas e marcas iniciais por módulo
# ------------------------------------------------------------

if (nrow(bases$edificio) > 0) {
  bases$edificio$CHAVE_EDIFICIO_VALIDACAO <- criar_chave(
    bases$edificio,
    c("COD_REGIAO", "COD_SETOR", "COD_DR", "COD_LOC", "EDA000")
  )
}

if (nrow(bases$alojamento) > 0) {
  bases$alojamento$CHAVE_EDIFICIO_VALIDACAO <- criar_chave(
    bases$alojamento,
    c("COD_REGIAO", "COD_SETOR", "COD_DR", "COD_LOC", "EDA000")
  )
  bases$alojamento$CHAVE_ALOJAMENTO_VALIDACAO <- criar_chave(
    bases$alojamento,
    c("COD_REGIAO", "COD_SETOR", "COD_DR", "COD_LOC", "ALA000")
  )
}

if (nrow(bases$agregado) > 0) {
  bases$agregado$CHAVE_ALOJAMENTO_VALIDACAO <- criar_chave(
    bases$agregado,
    c("COD_REGIAO", "COD_SETOR", "COD_DR", "COD_LOC", "ALA000")
  )
  bases$agregado$CHAVE_AGREGADO_VALIDACAO <- criar_chave(
    bases$agregado,
    c("COD_REGIAO", "COD_SETOR", "COD_DR", "COD_LOC", "AFA000")
  )
}

if (nrow(bases$individuo) > 0) {
  bases$individuo$CHAVE_AGREGADO_VALIDACAO <- criar_chave(
    bases$individuo,
    c("COD_REGIAO", "COD_SETOR", "COD_DR", "COD_LOC", "AFA000")
  )
  bases$individuo$CHAVE_INDIVIDUO_VALIDACAO <- criar_chave(
    bases$individuo,
    c("COD_REGIAO", "COD_SETOR", "COD_DR", "COD_LOC", "AFA000", "INA000")
  )
}

if (nrow(bases$agregado_emigracao) > 0) {
  bases$agregado_emigracao$CHAVE_AGREGADO_VALIDACAO <- criar_chave(
    bases$agregado_emigracao,
    c("COD_REGIAO", "COD_SETOR", "COD_DR", "COD_LOC", "AFA000")
  )
  bases$agregado_emigracao$CHAVE_EMIGRACAO_VALIDACAO <- criar_chave(
    bases$agregado_emigracao,
    c("COD_REGIAO", "COD_SETOR", "COD_DR", "COD_LOC", "AFA000", "EMA000")
  )
}

if (nrow(bases$agregado_mortalidade) > 0) {
  bases$agregado_mortalidade$CHAVE_AGREGADO_VALIDACAO <- criar_chave(
    bases$agregado_mortalidade,
    c("COD_REGIAO", "COD_SETOR", "COD_DR", "COD_LOC", "AFA000")
  )
  bases$agregado_mortalidade$CHAVE_MORTALIDADE_VALIDACAO <- criar_chave(
    bases$agregado_mortalidade,
    c("COD_REGIAO", "COD_SETOR", "COD_DR", "COD_LOC", "AFA000", "MOA000")
  )
}


# ------------------------------------------------------------
# 6. Derivadas da tabela indivíduo
# ------------------------------------------------------------

individuo <- bases$individuo

# Esta seção deve criar a idade calculada mesmo quando algumas variáveis de
# origem não existem. Nesse caso, a idade será criada com NA.
if (is.data.frame(individuo)) {

  # 6.1 Variáveis numéricas auxiliares mais usadas
  vars_num_individuo <- c(
    "IND0030", "IND0040", "IND0050", "IND0060",
    "IND0071", "IND0072", "IND0073", "IND0080", "IND0081", "IND0082",
    "IDADE_INDIVIDUO_EM_ANOS",
    "IND0350", "IND0361", "IND0362", "IND0363", "IND0364",
    "IND0365", "IND0366", "IND0367", "IND0368", "IND0369",
    "IND0370", "IND0380", "IND0381", "IND0390", "IND0400",
    "IND0410", "IND0420", "IND0430", "IND0440", "IND0450",
    "IND0460", "IND0480", "IND0490", "IND0501", "IND0502",
    "IND0511", "IND0512", "IND0513", "IND0514", "IND0515",
    "IND052A", "IND052B", "IND052C", "IND0530", "IND0540"
  )

  for (v in vars_num_individuo) {
    if (v %in% names(individuo)) {
      individuo[[paste0(v, "_NUM")]] <- converter_numero(individuo[[v]])
    }
  }

  ind0040 <- pegar_coluna(individuo, "IND0040")
  ind0050 <- pegar_coluna(individuo, "IND0050")

  individuo$VISITA_SERVIDOR <- ifelse(
    igual_codigo(ind0040, 2) & igual_codigo(ind0050, 1),
    1L,
    0L
  )

  individuo$FORA_UNIVERSO_INDIVIDUO_COMPLETO_SERVIDOR <- ifelse(
    igual_codigo(ind0040, 2) & igual_codigo(ind0050, 2),
    1L,
    0L
  )

  individuo$RESIDENTE_SERVIDOR <- ifelse(igual_codigo(ind0040, 1), 1L, 0L)

  # 6.2 Idade calculada no servidor
  dia_nasc <- pegar_numero(individuo, "IND0071")
  mes_nasc <- pegar_numero(individuo, "IND0072")
  ano_nasc <- pegar_numero(individuo, "IND0073")

  dia_nasc[!is.na(dia_nasc) & dia_nasc <= 0] <- NA_real_
  mes_nasc[!is.na(mes_nasc) & mes_nasc <= 0] <- NA_real_
  ano_nasc[!is.na(ano_nasc) & ano_nasc <= 0] <- NA_real_

  data_nasc_completa <- criar_data_segura(dia_nasc, mes_nasc, ano_nasc)

  dia_estimado_1 <- ifelse(is.na(dia_nasc) & !is.na(mes_nasc) & !is.na(ano_nasc), 15, dia_nasc)
  data_nasc_dia_estimado <- criar_data_segura(dia_estimado_1, mes_nasc, ano_nasc)

  dia_estimado_2 <- ifelse(is.na(dia_nasc) & is.na(mes_nasc) & !is.na(ano_nasc), 1, dia_nasc)
  mes_estimado_2 <- ifelse(is.na(dia_nasc) & is.na(mes_nasc) & !is.na(ano_nasc), 7, mes_nasc)
  data_nasc_ano_estimado <- criar_data_segura(dia_estimado_2, mes_estimado_2, ano_nasc)

  data_nasc_servidor <- data_nasc_completa
  origem_idade <- rep(NA_character_, nrow(individuo))
  origem_idade[!is.na(data_nasc_completa)] <- "DATA_NASCIMENTO_COMPLETA"

  idx <- is.na(data_nasc_servidor) & !is.na(data_nasc_dia_estimado)
  data_nasc_servidor[idx] <- data_nasc_dia_estimado[idx]
  origem_idade[idx] <- "DATA_NASCIMENTO_DIA_ESTIMADO"

  idx <- is.na(data_nasc_servidor) & !is.na(data_nasc_ano_estimado)
  data_nasc_servidor[idx] <- data_nasc_ano_estimado[idx]
  origem_idade[idx] <- "DATA_NASCIMENTO_ANO_ESTIMADO"

  idade_por_data <- calcular_idade_anos(data_nasc_servidor, data_referencia_idade)
  idade_anos_presumida <- pegar_numero(individuo, "IND0082")
  idade_meses <- pegar_numero(individuo, "IND0081")

  idade_servidor <- idade_por_data

  idx <- is.na(idade_servidor) & !is.na(idade_anos_presumida)
  idade_servidor[idx] <- idade_anos_presumida[idx]
  origem_idade[idx] <- "IDADE_DECLARADA_ANOS_IND0082"

  idx <- is.na(idade_servidor) & !is.na(idade_meses) & idade_meses >= 0 & idade_meses <= 11
  idade_servidor[idx] <- 0
  origem_idade[idx] <- "IDADE_DECLARADA_MESES_IND0081"

  origem_idade[is.na(origem_idade)] <- "NAO_CALCULADA"

  # GARANTIA PRINCIPAL SOLICITADA:
  # Estas variáveis sempre existirão na base de validação de indivíduo após o script 05.
  individuo$DATA_NASCIMENTO_SERVIDOR <- as.character(data_nasc_servidor)
  individuo$IDADE_INDIVIDUO_EM_ANOS_SERVIDOR <- idade_servidor
  individuo$ORIGEM_IDADE_SERVIDOR <- origem_idade

  idade_tablet <- pegar_numero(individuo, "IDADE_INDIVIDUO_EM_ANOS")

  individuo$IDADE_TABLET_SERVIDOR_DIFERENCA <- ifelse(
    !is.na(idade_tablet) & !is.na(idade_servidor),
    idade_tablet - idade_servidor,
    NA_real_
  )

  individuo$IDADE_TABLET_IGUAL_SERVIDOR <- ifelse(
    !is.na(idade_tablet) & !is.na(idade_servidor),
    ifelse(idade_tablet == idade_servidor, 1L, 0L),
    NA_integer_
  )

  # 6.3 Indicadores de idade usados nos filtros de validação
  individuo$IDADE_MENOR_3_SERVIDOR <- ifelse(!is.na(idade_servidor) & idade_servidor < 3, 1L, 0L)
  individuo$IDADE_MENOR_5_SERVIDOR <- ifelse(!is.na(idade_servidor) & idade_servidor < 5, 1L, 0L)
  individuo$IDADE_5_14_SERVIDOR <- ifelse(!is.na(idade_servidor) & idade_servidor >= 5 & idade_servidor <= 14, 1L, 0L)
  individuo$IDADE_12_MAIS_SERVIDOR <- ifelse(!is.na(idade_servidor) & idade_servidor >= 12, 1L, 0L)
  individuo$IDADE_15_MAIS_SERVIDOR <- ifelse(!is.na(idade_servidor) & idade_servidor >= 15, 1L, 0L)
  individuo$IDADE_MULHER_12_49_SERVIDOR <- ifelse(
    !is.na(idade_servidor) & idade_servidor >= 12 & idade_servidor <= 49 & igual_codigo(pegar_coluna(individuo, "IND0030"), 2),
    1L,
    0L
  )

  # 6.4 Sexo e universo de pessoas
  sexo <- pegar_coluna(individuo, "IND0030")
  individuo$SEXO_SERVIDOR <- sexo

  individuo$EH_HOMEM_MAIOR_12_SERVIDOR <- ifelse(
    igual_codigo(sexo, 1) & !is.na(idade_servidor) & idade_servidor >= 12,
    1L,
    0L
  )

  individuo$EH_MULHER_MAIOR_12_SERVIDOR <- ifelse(
    igual_codigo(sexo, 2) & !is.na(idade_servidor) & idade_servidor >= 12,
    1L,
    0L
  )

  individuo$EH_HOMEM_RESIDENTE_MAIOR_12_OU_SI_SERVIDOR <- ifelse(
    igual_codigo(sexo, 1) & igual_codigo(ind0040, 1) & (is.na(idade_servidor) | idade_servidor >= 12),
    1L,
    0L
  )

  individuo$EH_MULHER_RESIDENTE_MAIOR_12_OU_SI_SERVIDOR <- ifelse(
    igual_codigo(sexo, 2) & igual_codigo(ind0040, 1) & (is.na(idade_servidor) | idade_servidor >= 12),
    1L,
    0L
  )

  # 6.5 Atividade econômica auxiliar
  vars_cobertura_0361_0368 <- c(
    "IND0361", "IND0362", "IND0363", "IND0364",
    "IND0365", "IND0366", "IND0367", "IND0368"
  )

  cobertura_0361_0368 <- alguma_variavel_codigo(individuo, vars_cobertura_0361_0368, 1)

  ind0350 <- pegar_coluna(individuo, "IND0350")
  ind0369 <- pegar_coluna(individuo, "IND0369")
  ind0370 <- pegar_coluna(individuo, "IND0370")
  ind0380 <- pegar_coluna(individuo, "IND0380")
  ind0381 <- pegar_coluna(individuo, "IND0381")
  ind0390 <- pegar_coluna(individuo, "IND0390")

  individuo$COBERTURA_TRABALHO_0361_0368_SERVIDOR <- ifelse(cobertura_0361_0368, 1L, 0L)

  individuo$TRABALHO_INFANTIL_5_14_SERVIDOR <- ifelse(
    !is.na(idade_servidor) & idade_servidor >= 5 & idade_servidor <= 14 &
      (
        igual_codigo(ind0350, 1) |
          cobertura_0361_0368 |
          igual_codigo(ind0369, 1) |
          em_codigos(ind0370, 1:8)
      ),
    1L,
    0L
  )

  individuo$OCUPADO_15MAIS_SERVIDOR <- ifelse(
    !is.na(idade_servidor) & idade_servidor >= 15 &
      (
        igual_codigo(ind0350, 1) |
          cobertura_0361_0368 |
          igual_codigo(ind0369, 1) |
          em_codigos(ind0370, 1:8)
      ),
    1L,
    0L
  )

  individuo$DESEMPREGADO_15MAIS_SERVIDOR <- ifelse(
    !is.na(idade_servidor) & idade_servidor >= 15 &
      individuo$OCUPADO_15MAIS_SERVIDOR != 1 &
      igual_codigo(ind0380, 1) &
      (igual_codigo(ind0381, 1) | igual_codigo(ind0390, 1)),
    1L,
    0L
  )

  individuo$STATUS_ATIVIDADE_15MAIS_SERVIDOR <- NA_integer_
  idx_15 <- !is.na(idade_servidor) & idade_servidor >= 15
  individuo$STATUS_ATIVIDADE_15MAIS_SERVIDOR[idx_15 & individuo$OCUPADO_15MAIS_SERVIDOR == 1] <- 1L
  individuo$STATUS_ATIVIDADE_15MAIS_SERVIDOR[idx_15 & is.na(individuo$STATUS_ATIVIDADE_15MAIS_SERVIDOR) & individuo$DESEMPREGADO_15MAIS_SERVIDOR == 1] <- 2L
  individuo$STATUS_ATIVIDADE_15MAIS_SERVIDOR[idx_15 & is.na(individuo$STATUS_ATIVIDADE_15MAIS_SERVIDOR)] <- 3L

  individuo$STATUS_ATIVIDADE_5_14_SERVIDOR <- NA_integer_
  idx_5_14 <- !is.na(idade_servidor) & idade_servidor >= 5 & idade_servidor <= 14
  individuo$STATUS_ATIVIDADE_5_14_SERVIDOR[idx_5_14 & individuo$TRABALHO_INFANTIL_5_14_SERVIDOR == 1] <- 1L
  individuo$STATUS_ATIVIDADE_5_14_SERVIDOR[idx_5_14 & is.na(individuo$STATUS_ATIVIDADE_5_14_SERVIDOR)] <- 2L

  # 6.6 Fecundidade: somas auxiliares
  individuo$TOTAL_FILHOS_NASCIDOS_VIVOS_SEXO_SERVIDOR <- soma_segura(
    pegar_coluna(individuo, "IND0501"),
    pegar_coluna(individuo, "IND0502")
  )

  individuo$TOTAL_FILHOS_VIVOS_SEXO_SERVIDOR <- soma_segura(
    pegar_coluna(individuo, "IND0511"),
    pegar_coluna(individuo, "IND0512")
  )

  individuo$TOTAL_NASCIMENTOS_12M_SEXO_SERVIDOR <- soma_segura(
    pegar_coluna(individuo, "IND0514"),
    pegar_coluna(individuo, "IND0515")
  )

  individuo$DATA_ULTIMO_FILHO_SERVIDOR <- as.character(
    criar_data_segura(
      pegar_coluna(individuo, "IND052A"),
      pegar_coluna(individuo, "IND052B"),
      pegar_coluna(individuo, "IND052C")
    )
  )

  bases$individuo <- individuo
}


# ------------------------------------------------------------
# 7. Derivadas da tabela mortalidade
# ------------------------------------------------------------

agregado_mortalidade <- bases$agregado_mortalidade

if (is.data.frame(agregado_mortalidade)) {

  vars_num_mor <- c(
    "MOA001", "MOA002A", "MOA002", "MOA003", "MOA004",
    "MOA005", "MOA006A", "MOA006B", "MOA006C", "MOA009", "MOC002"
  )

  for (v in vars_num_mor) {
    if (v %in% names(agregado_mortalidade)) {
      agregado_mortalidade[[paste0(v, "_NUM")]] <- converter_numero(agregado_mortalidade[[v]])
    }
  }

  moa002a <- pegar_coluna(agregado_mortalidade, "MOA002A")
  idade_dias_mor <- pegar_numero(agregado_mortalidade, "MOA002")
  idade_meses_mor <- pegar_numero(agregado_mortalidade, "MOA003")
  idade_anos_mor <- pegar_numero(agregado_mortalidade, "MOA004")

  idade_mor_servidor <- rep(NA_real_, nrow(agregado_mortalidade))
  idade_mor_servidor[igual_codigo(moa002a, 1) & !is.na(idade_dias_mor)] <- 0
  idade_mor_servidor[igual_codigo(moa002a, 2) & !is.na(idade_meses_mor)] <- 0
  idx <- igual_codigo(moa002a, 3) & !is.na(idade_anos_mor)
  idade_mor_servidor[idx] <- idade_anos_mor[idx]

  agregado_mortalidade$IDADE_FALECIDO_EM_ANOS_SERVIDOR <- idade_mor_servidor

  agregado_mortalidade$DATA_FALECIMENTO_SERVIDOR <- as.character(
    criar_data_segura(
      pegar_coluna(agregado_mortalidade, "MOA006A"),
      pegar_coluna(agregado_mortalidade, "MOA006B"),
      pegar_coluna(agregado_mortalidade, "MOA006C")
    )
  )

  sexo_mor <- pegar_coluna(agregado_mortalidade, "MOA001")

  agregado_mortalidade$UNIVERSO_MORTALIDADE_MATERNA_SERVIDOR <- ifelse(
    igual_codigo(sexo_mor, 2) &
      !is.na(idade_mor_servidor) &
      idade_mor_servidor >= 12 &
      idade_mor_servidor <= 49,
    1L,
    0L
  )

  bases$agregado_mortalidade <- agregado_mortalidade
}


# ------------------------------------------------------------
# 8. Derivadas da tabela emigração
# ------------------------------------------------------------

agregado_emigracao <- bases$agregado_emigracao

if (is.data.frame(agregado_emigracao)) {

  vars_num_emi <- c(
    "EMA002", "EMA003", "EMA004", "EMA004A",
    "EMA007", "EMA008", "EMA009", "EMA010"
  )

  for (v in vars_num_emi) {
    if (v %in% names(agregado_emigracao)) {
      agregado_emigracao[[paste0(v, "_NUM")]] <- converter_numero(agregado_emigracao[[v]])
    }
  }

  agregado_emigracao$DATA_PARTIDA_APROX_SERVIDOR <- as.character(
    criar_data_segura(
      rep(15, nrow(agregado_emigracao)),
      pegar_coluna(agregado_emigracao, "EMA004"),
      pegar_coluna(agregado_emigracao, "EMA004A")
    )
  )

  bases$agregado_emigracao <- agregado_emigracao
}


# ------------------------------------------------------------
# 9. Derivadas de relacionamento entre bases
# ------------------------------------------------------------

# Quantidade de indivíduos por agregado.
if (nrow(bases$agregado) > 0) {
  bases$agregado$QTD_INDIVIDUOS_SERVIDOR <- 0L
  bases$agregado$EH_PAI_INDIVIDUO_VALIDACAO <- 0L
}

if (nrow(bases$individuo) > 0) {
  bases$individuo$EH_ORFAO_AGREGADO_VALIDACAO <- NA_integer_
}

if (nrow(bases$agregado) > 0 && nrow(bases$individuo) > 0 &&
    "CHAVE_AGREGADO_VALIDACAO" %in% names(bases$agregado) &&
    "CHAVE_AGREGADO_VALIDACAO" %in% names(bases$individuo)) {

  cont_ind <- bases$individuo %>%
    count(CHAVE_AGREGADO_VALIDACAO, name = "QTD_INDIVIDUOS_SERVIDOR")

  bases$agregado <- bases$agregado %>%
    left_join(cont_ind, by = "CHAVE_AGREGADO_VALIDACAO", suffix = c("", "_NOVO"))

  if ("QTD_INDIVIDUOS_SERVIDOR_NOVO" %in% names(bases$agregado)) {
    bases$agregado$QTD_INDIVIDUOS_SERVIDOR <- bases$agregado$QTD_INDIVIDUOS_SERVIDOR_NOVO
    bases$agregado$QTD_INDIVIDUOS_SERVIDOR_NOVO <- NULL
  }

  bases$agregado$QTD_INDIVIDUOS_SERVIDOR[is.na(bases$agregado$QTD_INDIVIDUOS_SERVIDOR)] <- 0L
  bases$agregado$EH_PAI_INDIVIDUO_VALIDACAO <- ifelse(bases$agregado$QTD_INDIVIDUOS_SERVIDOR > 0, 1L, 0L)

  chaves_agregado <- unique(bases$agregado$CHAVE_AGREGADO_VALIDACAO)
  bases$individuo$EH_ORFAO_AGREGADO_VALIDACAO <- ifelse(
    !(bases$individuo$CHAVE_AGREGADO_VALIDACAO %in% chaves_agregado),
    1L,
    0L
  )
}

# Quantidade de emigrantes e óbitos por agregado.
if (nrow(bases$agregado) > 0) {

  # Remove contagens antigas antes de recalcular, para permitir reexecução
  # do script 05 na mesma sessão sem gerar colunas .x/.y.
  bases$agregado <- bases$agregado %>%
    select(-any_of(c(
      "QTD_EMIGRANTES_SERVIDOR",
      "EH_PAI_EMIGRACAO_VALIDACAO",
      "QTD_MORTALIDADE_SERVIDOR",
      "EH_PAI_MORTALIDADE_VALIDACAO"
    )))

  if (nrow(bases$agregado_emigracao) > 0 && "CHAVE_AGREGADO_VALIDACAO" %in% names(bases$agregado_emigracao)) {
    cont_emi <- bases$agregado_emigracao %>%
      count(CHAVE_AGREGADO_VALIDACAO, name = "QTD_EMIGRANTES_SERVIDOR")
    bases$agregado <- bases$agregado %>% left_join(cont_emi, by = "CHAVE_AGREGADO_VALIDACAO")
  }

  if (!("QTD_EMIGRANTES_SERVIDOR" %in% names(bases$agregado))) {
    bases$agregado$QTD_EMIGRANTES_SERVIDOR <- 0L
  }
  bases$agregado$QTD_EMIGRANTES_SERVIDOR[is.na(bases$agregado$QTD_EMIGRANTES_SERVIDOR)] <- 0L
  bases$agregado$EH_PAI_EMIGRACAO_VALIDACAO <- ifelse(bases$agregado$QTD_EMIGRANTES_SERVIDOR > 0, 1L, 0L)

  if (nrow(bases$agregado_mortalidade) > 0 && "CHAVE_AGREGADO_VALIDACAO" %in% names(bases$agregado_mortalidade)) {
    cont_mor <- bases$agregado_mortalidade %>%
      count(CHAVE_AGREGADO_VALIDACAO, name = "QTD_MORTALIDADE_SERVIDOR")
    bases$agregado <- bases$agregado %>% left_join(cont_mor, by = "CHAVE_AGREGADO_VALIDACAO")
  }

  if (!("QTD_MORTALIDADE_SERVIDOR" %in% names(bases$agregado))) {
    bases$agregado$QTD_MORTALIDADE_SERVIDOR <- 0L
  }
  bases$agregado$QTD_MORTALIDADE_SERVIDOR[is.na(bases$agregado$QTD_MORTALIDADE_SERVIDOR)] <- 0L
  bases$agregado$EH_PAI_MORTALIDADE_VALIDACAO <- ifelse(bases$agregado$QTD_MORTALIDADE_SERVIDOR > 0, 1L, 0L)
}


# ------------------------------------------------------------
# 10. Variáveis numéricas auxiliares nos demais módulos pelo dicionário
# ------------------------------------------------------------

criar_numericas_por_dicionario <- function(nome_modulo) {

  if (!(nome_modulo %in% names(bases))) return(NULL)

  base_temp <- bases[[nome_modulo]]
  if (!is.data.frame(base_temp)) return(base_temp)
  if (nrow(base_temp) == 0) return(base_temp)
  if (!exists("dic_variaveis")) return(base_temp)

  dic_temp <- dic_variaveis %>%
    mutate(
      modulo_norm = normalizar_texto(modulo),
      variavel = toupper(trimws(variavel)),
      tipo = toupper(trimws(tipo))
    )

  sinonimos <- list(
    edificio = c("edificio", "edificio_estrutura", "estrutura"),
    alojamento = c("alojamento"),
    agregado = c("agregado", "agregado_familiar")
  )

  candidatos <- sinonimos[[nome_modulo]]
  if (is.null(candidatos)) candidatos <- nome_modulo
  candidatos <- normalizar_texto(candidatos)

  vars_num <- dic_temp %>%
    filter(modulo_norm %in% candidatos, tipo == "N") %>%
    pull(variavel) %>%
    unique()

  vars_num <- vars_num[vars_num %in% names(base_temp)]

  for (v in vars_num) {
    nova_var <- paste0(v, "_NUM")
    if (!(nova_var %in% names(base_temp))) {
      base_temp[[nova_var]] <- converter_numero(base_temp[[v]])
    }
  }

  base_temp
}

for (m in c("edificio", "alojamento", "agregado")) {
  bases[[m]] <- criar_numericas_por_dicionario(m)
}


# ------------------------------------------------------------
# 11. Inicializar marcas de validação e gravar bases RDS
# ------------------------------------------------------------

arquivos_bases_validacao <- data.frame(
  modulo = character(),
  arquivo = character(),
  registros = integer(),
  variaveis = integer(),
  stringsAsFactors = FALSE
)

for (m in names(bases)) {
  if (is.data.frame(bases[[m]])) {
    bases[[m]] <- inicializar_base_validacao_05(bases[[m]])
    arquivos <- gravar_base_validacao_05(bases[[m]], m)

    arquivos_bases_validacao <- bind_rows(
      arquivos_bases_validacao,
      data.frame(
        modulo = m,
        arquivo = arquivos$arquivo,
        registros = nrow(bases[[m]]),
        variaveis = ncol(bases[[m]]),
        stringsAsFactors = FALSE
      )
    )
  }
}

# Padrão solicitado:
# não gravar bases_validacao_atual.rds nem bases_validacao_<id_execucao>.rds.
# Se existirem de execuções anteriores, remover para evitar uso acidental.
arquivos_bases_antigos <- list.files(
  pasta_bases_validacao,
  pattern = "^bases_validacao(_atual|_[0-9].*)\\.rds$",
  full.names = TRUE
)

if (length(arquivos_bases_antigos) > 0) {
  file.remove(arquivos_bases_antigos)
}


# ------------------------------------------------------------
# 12. Atualizar objetos individuais no ambiente global
# ------------------------------------------------------------

edificio <- bases$edificio
alojamento <- bases$alojamento
agregado <- bases$agregado
individuo <- bases$individuo
agregado_emigracao <- bases$agregado_emigracao
agregado_mortalidade <- bases$agregado_mortalidade

assign("bases", bases, envir = .GlobalEnv)
assign("edificio", edificio, envir = .GlobalEnv)
assign("alojamento", alojamento, envir = .GlobalEnv)
assign("agregado", agregado, envir = .GlobalEnv)
assign("individuo", individuo, envir = .GlobalEnv)
assign("agregado_emigracao", agregado_emigracao, envir = .GlobalEnv)
assign("agregado_mortalidade", agregado_mortalidade, envir = .GlobalEnv)


# ------------------------------------------------------------
# 13. Relatórios de derivadas e conferência da idade
# ------------------------------------------------------------

relatorio_derivadas <- data.frame()

for (m in names(bases)) {

  base_temp <- bases[[m]]
  if (!is.data.frame(base_temp)) next

  vars_derivadas <- names(base_temp)[
    grepl("_SERVIDOR$", names(base_temp)) |
      grepl("_NUM$", names(base_temp)) |
      grepl("_VALIDACAO$", names(base_temp)) |
      names(base_temp) %in% c(
        "DATA_NASCIMENTO_SERVIDOR",
        "ORIGEM_IDADE_SERVIDOR",
        "IDADE_INDIVIDUO_EM_ANOS_SERVIDOR",
        "IDADE_TABLET_SERVIDOR_DIFERENCA",
        "IDADE_TABLET_IGUAL_SERVIDOR",
        "DATA_ULTIMO_FILHO_SERVIDOR",
        "DATA_FALECIMENTO_SERVIDOR",
        "DATA_PARTIDA_APROX_SERVIDOR",
        "STATUS_VALIDACAO",
        "MARCA_VALIDACAO",
        "QTD_FALHAS_VALIDACAO",
        "QTD_FALHAS_CRITICAS_VALIDACAO",
        "QTD_FALHAS_ALTAS_VALIDACAO",
        "QTD_FALHAS_MEDIAS_VALIDACAO",
        "QTD_FALHAS_ATENCAO_VALIDACAO",
        "GRAVIDADE_MAXIMA_VALIDACAO"
      )
  ]

  if (length(vars_derivadas) > 0) {
    relatorio_derivadas <- bind_rows(
      relatorio_derivadas,
      data.frame(
        modulo = m,
        variavel_derivada = vars_derivadas,
        registros_base = nrow(base_temp),
        stringsAsFactors = FALSE
      )
    )
  }
}

if (nrow(relatorio_derivadas) == 0) {
  relatorio_derivadas <- data.frame(
    modulo = character(),
    variavel_derivada = character(),
    registros_base = integer(),
    stringsAsFactors = FALSE
  )
}

arquivo_relatorio_derivadas <- file.path(pasta_resumos, "relatorio_variaveis_derivadas_servidor.csv")
arquivo_relatorio_derivadas_execucao <- file.path(
  pasta_resumos,
  paste0("relatorio_variaveis_derivadas_servidor_", id_execucao, ".csv")
)

write_csv2(relatorio_derivadas, arquivo_relatorio_derivadas)
write_csv2(relatorio_derivadas, arquivo_relatorio_derivadas_execucao)

arquivo_bases_validacao <- file.path(pasta_resumos, "relatorio_bases_validacao.csv")
arquivo_bases_validacao_execucao <- file.path(
  pasta_resumos,
  paste0("relatorio_bases_validacao_", id_execucao, ".csv")
)
write_csv2(arquivos_bases_validacao, arquivo_bases_validacao)
write_csv2(arquivos_bases_validacao, arquivo_bases_validacao_execucao)

# Conferência específica da idade calculada no servidor.
if ("IDADE_INDIVIDUO_EM_ANOS_SERVIDOR" %in% names(individuo)) {
  conferencia_idade_servidor <- data.frame(
    indicador = c(
      "registros_individuo",
      "variavel_idade_servidor_existe",
      "idade_servidor_nao_na",
      "idade_servidor_na",
      "idade_minima_servidor",
      "idade_maxima_servidor",
      "arquivo_individuo_validacao"
    ),
    valor = c(
      nrow(individuo),
      TRUE,
      sum(!is.na(individuo$IDADE_INDIVIDUO_EM_ANOS_SERVIDOR)),
      sum(is.na(individuo$IDADE_INDIVIDUO_EM_ANOS_SERVIDOR)),
      suppressWarnings(min(individuo$IDADE_INDIVIDUO_EM_ANOS_SERVIDOR, na.rm = TRUE)),
      suppressWarnings(max(individuo$IDADE_INDIVIDUO_EM_ANOS_SERVIDOR, na.rm = TRUE)),
      file.path(pasta_bases_validacao, "individuo_validacao.rds")
    ),
    stringsAsFactors = FALSE
  )

  # Corrige Inf/-Inf quando todas as idades forem NA.
  conferencia_idade_servidor$valor[conferencia_idade_servidor$indicador == "idade_minima_servidor" & conferencia_idade_servidor$valor %in% c("Inf", "-Inf")] <- NA
  conferencia_idade_servidor$valor[conferencia_idade_servidor$indicador == "idade_maxima_servidor" & conferencia_idade_servidor$valor %in% c("Inf", "-Inf")] <- NA
} else {
  conferencia_idade_servidor <- data.frame(
    indicador = c("registros_individuo", "variavel_idade_servidor_existe"),
    valor = c(nrow(individuo), FALSE),
    stringsAsFactors = FALSE
  )
}

arquivo_conferencia_idade <- file.path(pasta_resumos, "conferencia_idade_servidor.csv")
arquivo_conferencia_idade_execucao <- file.path(
  pasta_resumos,
  paste0("conferencia_idade_servidor_", id_execucao, ".csv")
)
write_csv2(conferencia_idade_servidor, arquivo_conferencia_idade)
write_csv2(conferencia_idade_servidor, arquivo_conferencia_idade_execucao)


# ------------------------------------------------------------
# 14. Mensagem final
# ------------------------------------------------------------

mostrar_msg <- if (exists("opcoes_execucao")) {
  isTRUE(opcoes_execucao$mostrar_mensagens_console)
} else {
  TRUE
}

if (mostrar_msg) {
  cat("============================================================\n")
  cat("Preparação das bases derivadas concluída\n")
  cat("ID da execução:", id_execucao, "\n")
  cat("Pasta das bases de validação:", pasta_bases_validacao, "\n")
  cat("Total de bases gravadas:", nrow(arquivos_bases_validacao), "\n")
  cat("Total de variáveis derivadas/auxiliares registradas:", nrow(relatorio_derivadas), "\n")
  cat("Base de indivíduo:", file.path(pasta_bases_validacao, "individuo_validacao.rds"), "\n")
  cat("Variável de idade garantida: IDADE_INDIVIDUO_EM_ANOS_SERVIDOR\n")

  if ("IDADE_INDIVIDUO_EM_ANOS_SERVIDOR" %in% names(individuo)) {
    cat("Registros de indivíduo:", nrow(individuo), "\n")
    cat("Idade servidor preenchida:", sum(!is.na(individuo$IDADE_INDIVIDUO_EM_ANOS_SERVIDOR)), "\n")
    cat("Idade servidor NA:", sum(is.na(individuo$IDADE_INDIVIDUO_EM_ANOS_SERVIDOR)), "\n")
  }

  cat("Relatório de derivadas:", arquivo_relatorio_derivadas, "\n")
  cat("Conferência da idade:", arquivo_conferencia_idade, "\n")
  cat("============================================================\n")
}
