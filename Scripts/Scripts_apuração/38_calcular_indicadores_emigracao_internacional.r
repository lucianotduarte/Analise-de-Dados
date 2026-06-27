# -*- coding: UTF-8 -*-
# ============================================================
# RGPH4 - Etapa 3: Indicadores derivados preliminares
# Script 38: Calcular indicadores preliminares de emigração internacional
# Arquivo: 38_calcular_indicadores_emigracao_internacional.R
# ============================================================
# Objetivo:
# - Carregar a configuração da Etapa 3.
# - Reaproveitar as bases analíticas preparadas pelo script 32 e, quando
#   possível, a base individual demográfica preparada pelo script 33.
# - Padronizar as variáveis do módulo de emigração internacional.
# - Calcular indicadores preliminares de emigrantes declarados, perfil dos
#   emigrantes, países de destino/residência, motivos da partida e remessas.
# - Gerar saídas em RDS, CSV, HTML e gráficos básicos.
#
# Variáveis principais tratadas no dicionário SAR RGPH.xlsx:
# - AFF001: algum membro do agregado emigrou entre maio/2020 e abril/2025
#           e reside no estrangeiro atualmente.
# - AFF002: número de emigrantes declarados no agregado.
# - EMB001: todas as pessoas emigradas foram listadas.
# - EMA000: id do emigrante.
# - EMA001: nome e apelido.
# - EMA002: sexo do emigrante.
# - EMA003: idade na altura da partida.
# - EMA004: mês de partida.
# - EMA004A: ano de partida.
# - EMA005: país de destino na altura da partida.
# - EMA006: país de residência atual.
# - EMA007: nível de instrução na altura da partida.
# - EMA008: motivo principal da partida.
# - EMA008A: outro motivo especificado.
# - EMA009: recebeu remessa em dinheiro do estrangeiro nos últimos 12 meses.
# - EMA010: enviou remessa em dinheiro ao estrangeiro nos últimos 12 meses.
#
# Observação metodológica:
# Os indicadores produzidos neste script são preliminares, internos e não oficiais.
# Eles servem para controle de qualidade, avaliação da coleta, sala de veille e
# coordenação técnica. Não substituem os resultados finais editados e imputados.
# ============================================================

options(stringsAsFactors = FALSE, scipen = 999, encoding = "UTF-8", warn = 1)

inicio_script_38 <- Sys.time()

cat("============================================================\n")
cat("RGPH4 - Etapa 3: Script 38 - Emigração internacional\n")
cat("Início:", format(inicio_script_38, "%Y-%m-%d %H:%M:%S"), "\n")
cat("============================================================\n\n")

# ============================================================
# 1. Carregar configuração do script 31, se necessário
# ============================================================

normalizar_caminho_local <- function(path) {
  normalizePath(path, winslash = "/", mustWork = FALSE)
}

localizar_script_31 <- function() {
  candidato_padrao <- "C:/Users/AI-TIC--03/Documents/Guine Buissau/Análise de dados/Scripts/scripts_indicadores_preliminares_rgph4/31_configuracao_indicadores_preliminares.R"

  candidatos <- unique(normalizar_caminho_local(c(
    file.path(getwd(), "31_configuracao_indicadores_preliminares.R"),
    file.path(dirname(getwd()), "31_configuracao_indicadores_preliminares.R"),
    candidato_padrao,
    file.path("C:/Users/AI-TIC--03/Documents/Guine Buissau/Análise de dados/Scripts/scripts_validacao_rgph4", "31_configuracao_indicadores_preliminares.R")
  )))

  candidatos[file.exists(candidatos)][1]
}

if (!exists("config_indicadores", inherits = TRUE)) {
  script_31 <- localizar_script_31()

  if (is.na(script_31) || length(script_31) == 0) {
    stop(
      "O objeto 'config_indicadores' não existe e o script 31 não foi encontrado. ",
      "Execute primeiro o script 31_configuracao_indicadores_preliminares.R.",
      call. = FALSE
    )
  }

  cat("Carregando configuração pelo script 31:\n", script_31, "\n\n")
  source(script_31, encoding = "UTF-8")
}

pasta_scripts_indicadores_recomendada <- criar_pasta(
  file.path(pasta_raiz, "Scripts", "scripts_indicadores_preliminares_rgph4")
)

if (!exists("pasta_scripts", inherits = TRUE) || basename(pasta_scripts) != "scripts_indicadores_preliminares_rgph4") {
  pasta_scripts <- pasta_scripts_indicadores_recomendada
}

# ============================================================
# 2. Pacotes necessários
# ============================================================

pacotes_obrigatorios_38 <- c("dplyr", "readr", "stringr", "tidyr")
pacotes_ausentes_38 <- pacotes_obrigatorios_38[
  !vapply(pacotes_obrigatorios_38, requireNamespace, logical(1), quietly = TRUE)
]

if (length(pacotes_ausentes_38) > 0) {
  stop(
    "Pacotes obrigatórios ausentes para o script 38: ",
    paste(pacotes_ausentes_38, collapse = ", "),
    ". Instale com install.packages(c(",
    paste(sprintf('"%s"', pacotes_ausentes_38), collapse = ", "),
    ")).",
    call. = FALSE
  )
}

suppressPackageStartupMessages({
  library(dplyr)
  library(readr)
  library(stringr)
  library(tidyr)
})

usar_ggplot2 <- requireNamespace("ggplot2", quietly = TRUE)
if (usar_ggplot2) suppressPackageStartupMessages(library(ggplot2))

# ============================================================
# 3. Funções auxiliares
# ============================================================

remover_acentos_38 <- function(x) {
  x <- as.character(x)
  y <- suppressWarnings(iconv(x, from = "", to = "ASCII//TRANSLIT"))
  y[is.na(y)] <- x[is.na(y)]
  y
}

normalizar_categoria_38 <- function(x) {
  x <- as.character(x)
  x <- remover_acentos_38(x)
  x <- toupper(trimws(x))
  x <- gsub("[[:space:]]+", "_", x)
  x <- gsub("[^A-Z0-9_]+", "_", x)
  x <- gsub("_+", "_", x)
  x <- gsub("^_|_$", "", x)
  x[x == "" | is.na(x)] <- NA_character_
  x
}

padronizar_texto_38 <- function(x) {
  x <- as.character(x)
  x <- trimws(x)
  x <- gsub("[[:space:]]+", " ", x)
  x[x == "" | is.na(x)] <- NA_character_
  x
}

valor_vazio_38 <- function(x) {
  is.na(x) | trimws(as.character(x)) == ""
}

como_numero_38 <- function(x) {
  if (is.numeric(x)) return(x)
  x <- as.character(x)
  x <- trimws(x)
  x <- gsub("[[:space:]]+", "", x)
  x <- gsub(",", ".", x, fixed = TRUE)
  suppressWarnings(as.numeric(x))
}

safe_div <- function(num, den, mult = 1) {
  num <- as.numeric(num)
  den <- as.numeric(den)
  ifelse(!is.na(den) & den > 0, (num / den) * mult, NA_real_)
}

coalesce_colunas_38 <- function(df, candidatas, padrao = NA_character_) {
  candidatas <- candidatas[candidatas %in% names(df)]
  if (length(candidatas) == 0) return(rep(padrao, nrow(df)))

  x <- as.character(df[[candidatas[1]]])

  if (length(candidatas) > 1) {
    for (col in candidatas[-1]) {
      vazio <- valor_vazio_38(x)
      x[vazio] <- as.character(df[[col]][vazio])
    }
  }

  x[valor_vazio_38(x)] <- NA_character_
  x
}

mais_recente <- function(arquivos) {
  arquivos <- arquivos[!is.na(arquivos) & file.exists(arquivos)]
  if (length(arquivos) == 0) return(NA_character_)
  arquivos[order(file.info(arquivos)$mtime, decreasing = TRUE)][1]
}

localizar_arquivo_mais_recente <- function(pasta, padrao) {
  if (!dir.exists(pasta)) return(NA_character_)
  mais_recente(list.files(pasta, pattern = padrao, full.names = TRUE, recursive = FALSE))
}

corrigir_inf_nan_38 <- function(df) {
  df[] <- lapply(df, function(x) {
    if (is.numeric(x)) x[is.nan(x) | is.infinite(x)] <- NA_real_
    x
  })
  df
}

# ============================================================
# 4. Carregar bases para emigração internacional
# ============================================================

extrair_base_lista <- function(obj, candidatos) {
  if (!is.list(obj)) return(NULL)
  nomes <- names(obj)
  nome <- candidatos[candidatos %in% nomes][1]
  if (!is.na(nome) && length(nome) > 0) return(as.data.frame(obj[[nome]], stringsAsFactors = FALSE))
  NULL
}

carregar_bases_analiticas_32 <- function() {
  if (exists("bases_indicadores", inherits = TRUE)) return(get("bases_indicadores", inherits = TRUE))
  if (exists("bases_analiticas_indicadores", inherits = TRUE)) return(get("bases_analiticas_indicadores", inherits = TRUE))

  arquivo_bases_32 <- mais_recente(c(
    file.path(pastas_indicadores$bases_analiticas, "bases_indicadores_atual.rds"),
    file.path(pastas_indicadores$bases_analiticas, "bases_analiticas_indicadores_atual.rds"),
    localizar_arquivo_mais_recente(
      pastas_indicadores$bases_analiticas,
      "^(bases_indicadores|bases_analiticas_indicadores).*[.]rds$"
    )
  ))

  if (!is.na(arquivo_bases_32) && file.exists(arquivo_bases_32)) {
    cat("Carregando bases analíticas do script 32:\n", arquivo_bases_32, "\n\n")
    return(readRDS(arquivo_bases_32))
  }

  NULL
}

carregar_base_populacao_demografica <- function() {
  if (exists("produtos_demograficos", inherits = TRUE)) {
    obj <- get("produtos_demograficos", inherits = TRUE)
    if (is.list(obj) && "base_individuos_demografia" %in% names(obj)) {
      return(as.data.frame(obj$base_individuos_demografia, stringsAsFactors = FALSE))
    }
  }

  if (exists("base_individuos_demografia", inherits = TRUE)) {
    return(as.data.frame(get("base_individuos_demografia", inherits = TRUE), stringsAsFactors = FALSE))
  }

  arquivo_produtos_33 <- mais_recente(c(
    file.path(pastas_indicadores$indicadores_demograficos, "produtos_indicadores_demograficos_atual.rds"),
    localizar_arquivo_mais_recente(
      pastas_indicadores$indicadores_demograficos,
      "^produtos_indicadores_demograficos_.*[.]rds$"
    )
  ))

  if (!is.na(arquivo_produtos_33) && file.exists(arquivo_produtos_33)) {
    cat("Carregando população denominadora a partir dos produtos do script 33:\n", arquivo_produtos_33, "\n\n")
    obj <- readRDS(arquivo_produtos_33)
    if (is.list(obj) && "base_individuos_demografia" %in% names(obj)) {
      return(as.data.frame(obj$base_individuos_demografia, stringsAsFactors = FALSE))
    }
  }

  arquivo_base_33 <- mais_recente(c(
    file.path(pastas_indicadores$indicadores_demograficos, "base_individuos_demografia_atual.rds"),
    localizar_arquivo_mais_recente(
      pastas_indicadores$indicadores_demograficos,
      "^base_individuos_demografia_.*[.]rds$"
    )
  ))

  if (!is.na(arquivo_base_33) && file.exists(arquivo_base_33)) {
    cat("Carregando população denominadora da base demográfica do script 33:\n", arquivo_base_33, "\n\n")
    return(as.data.frame(readRDS(arquivo_base_33), stringsAsFactors = FALSE))
  }

  NULL
}

bases_32 <- carregar_bases_analiticas_32()

base_emigracao <- extrair_base_lista(
  bases_32,
  c("agregado_emigracao", "emigracao", "emigrantes", "base_emigracao", "base_agregado_emigracao")
)

base_agregado_emigracao <- extrair_base_lista(
  bases_32,
  c("agregado", "agregados", "base_agregado_indicadores", "base_agregados_indicadores")
)

if (is.null(base_emigracao)) {
  stop(
    "Não foi possível localizar a base do módulo agregado_emigracao. ",
    "Execute antes o script 32 e confirme se a lista contém a base 'agregado_emigracao'.",
    call. = FALSE
  )
}

base_populacao_emigracao <- carregar_base_populacao_demografica()

if (is.null(base_populacao_emigracao)) {
  warning(
    "A base individual demográfica do script 33 não foi localizada. ",
    "O script calculará contagens de emigrantes, mas as taxas com denominador populacional ficarão como NA.",
    call. = FALSE
  )
}

# ============================================================
# 5. Variáveis candidatas e recodificações
# ============================================================

candidatas_emigracao <- list(
  cod_regiao = c("COD_REGIAO_INDICADOR", "COD_REGIAO_PAD", "COD_REGIAO", "REGIAO"),
  cod_setor = c("COD_SETOR_INDICADOR", "COD_SETOR_PAD", "COD_SETOR", "SETOR"),
  cod_dr = c("COD_DR_INDICADOR", "COD_DR_PAD", "COD_DR", "DR"),
  meio = c("MEIO_INDICADOR", "MEIO_PAD", "MILIEU", "URBANO_RURAL", "MEIO"),
  id_emigrante = c("ID_EMIGRANTE_INDICADOR", "EMA000"),
  nome_emigrante = c("NOME_EMIGRANTE_INDICADOR", "EMA001"),
  sexo = c("SEXO_EMIGRANTE_INDICADOR", "EMA002"),
  idade_partida = c("IDADE_PARTIDA_INDICADOR", "IDADE_EMIGRANTE_PARTIDA_INDICADOR", "EMA003"),
  mes_partida = c("MES_PARTIDA_INDICADOR", "EMA004"),
  ano_partida = c("ANO_PARTIDA_INDICADOR", "EMA004A"),
  pais_destino_partida = c("PAIS_DESTINO_PARTIDA_INDICADOR", "PAIS_DESTINO_INDICADOR", "EMA005"),
  pais_residencia_atual = c("PAIS_RESIDENCIA_ATUAL_INDICADOR", "EMA006"),
  nivel_instrucao_partida = c("NIVEL_INSTRUCAO_PARTIDA_INDICADOR", "NIVEL_INSTRUCAO_EMIGRANTE_INDICADOR", "EMA007"),
  motivo_partida = c("MOTIVO_PARTIDA_INDICADOR", "MOTIVO_EMIGRACAO_INDICADOR", "EMA008"),
  motivo_partida_outro = c("MOTIVO_PARTIDA_OUTRO_INDICADOR", "EMA008A"),
  recebeu_remessa = c("RECEBEU_REMESSA_INDICADOR", "EMA009"),
  enviou_remessa = c("ENVIOU_REMESSA_INDICADOR", "EMA010")
)

candidatas_agregado_emigracao <- list(
  cod_regiao = c("COD_REGIAO_INDICADOR", "COD_REGIAO_PAD", "COD_REGIAO", "REGIAO"),
  cod_setor = c("COD_SETOR_INDICADOR", "COD_SETOR_PAD", "COD_SETOR", "SETOR"),
  cod_dr = c("COD_DR_INDICADOR", "COD_DR_PAD", "COD_DR", "DR"),
  meio = c("MEIO_INDICADOR", "MEIO_PAD", "MILIEU", "URBANO_RURAL", "MEIO"),
  houve_emigrante = c("HOUVE_EMIGRANTE_INDICADOR", "AFF001"),
  qtd_emigrantes = c("QTD_EMIGRANTES_INDICADOR", "NUM_EMIGRANTES_INDICADOR", "AFF002"),
  matriz_emigracao_preenchida = c("MATRIZ_EMIGRACAO_PREENCHIDA_INDICADOR", "AFF003"),
  todos_emigrantes_listados = c("TODOS_EMIGRANTES_LISTADOS_INDICADOR", "EMB001")
)

candidatas_pop <- list(
  idade = c("IDADE_INDICADOR", "IDADE_INDICADORES", "IDADE_BASE_PAD", "IDADE_CALCULADA", "IDADE_POR_DATA_PLAUSIBILIDADE", "IDADE", "IND0082", "IND0081"),
  sexo = c("SEXO_INDICADOR", "SEXO_PAD", "SEXO", "IND003"),
  condicao_populacao = c("CONDICAO_POPULACAO_INDICADOR", "CONDICAO_RESIDENCIA_INDICADOR", "TIPO_POPULACAO", "TIPO_RESIDENTE"),
  cod_regiao = c("COD_REGIAO_INDICADOR", "COD_REGIAO_PAD", "COD_REGIAO", "REGIAO"),
  cod_setor = c("COD_SETOR_INDICADOR", "COD_SETOR_PAD", "COD_SETOR", "SETOR"),
  cod_dr = c("COD_DR_INDICADOR", "COD_DR_PAD", "COD_DR", "DR"),
  meio = c("MEIO_INDICADOR", "MEIO_PAD", "MILIEU", "URBANO_RURAL", "MEIO")
)

recodificar_sim_nao_38 <- function(x) {
  y <- normalizar_categoria_38(x)
  dplyr::case_when(
    y %in% c("1", "SIM", "S", "YES", "Y") ~ "Sim",
    y %in% c("2", "NAO", "N", "NO") ~ "Não",
    y %in% c("8", "9", "88", "99", "NAO_SABE", "IGNORADO", "NAO_DECLARADO", "SEM_INFORMACAO") ~ "Não informado",
    is.na(y) ~ "Não informado",
    TRUE ~ "Outro/ignorado"
  )
}

recodificar_sexo_38 <- function(x) {
  y <- normalizar_categoria_38(x)
  dplyr::case_when(
    y %in% c("1", "M", "MASC", "MASCULINO", "HOMEM", "H") ~ "Masculino",
    y %in% c("2", "F", "FEM", "FEMININO", "MULHER") ~ "Feminino",
    is.na(y) ~ "Não informado",
    TRUE ~ "Outro/ignorado"
  )
}

recodificar_condicao_pop_38 <- function(x) {
  y <- normalizar_categoria_38(x)
  dplyr::case_when(
    y %in% c("RESIDENTE_PRESENTE", "PRESENTE", "RP", "1_RESIDENTE_PRESENTE") ~ "Residente presente",
    y %in% c("RESIDENTE_AUSENTE", "AUSENTE", "RA", "2_RESIDENTE_AUSENTE") ~ "Residente ausente",
    y %in% c("RESIDENTE_PRESENCA_NAO_INFORMADA", "RESIDENTE", "RESIDENTE_HABITUAL") ~ "Residente - presença não informada",
    y %in% c("VISITANTE", "NAO_RESIDENTE", "V", "3_VISITANTE") ~ "Visitante",
    is.na(y) ~ "Não classificado",
    TRUE ~ as.character(x)
  )
}

recodificar_nivel_instrucao_38 <- function(x) {
  y <- normalizar_categoria_38(x)
  dplyr::case_when(
    y %in% c("1") ~ "Sem instrução",
    y %in% c("2") ~ "Primário",
    y %in% c("3") ~ "Técnico profissional",
    y %in% c("4") ~ "Secundário",
    y %in% c("5") ~ "Médio",
    y %in% c("6") ~ "Superior",
    y %in% c("8", "88", "99", "NAO_SABE", "IGNORADO", "NAO_DECLARADO") ~ "Não sabe/não informado",
    is.na(y) ~ "Não informado",
    TRUE ~ paste0("Outro/valor original: ", as.character(x))
  )
}

recodificar_motivo_partida_38 <- function(x) {
  y <- normalizar_categoria_38(x)
  dplyr::case_when(
    y %in% c("1") ~ "Procura de trabalho",
    y %in% c("2") ~ "Estudos",
    y %in% c("3") ~ "Agrupamento familiar/reforma",
    y %in% c("4") ~ "Doença/razão de saúde",
    y %in% c("5") ~ "Afetação profissional",
    y %in% c("6") ~ "Conflitos comunitários",
    y %in% c("7") ~ "Mudanças climáticas",
    y %in% c("8") ~ "Outro",
    y %in% c("9", "88", "99", "NAO_SABE", "IGNORADO", "NAO_DECLARADO") ~ "Não sabe/não informado",
    is.na(y) ~ "Não informado",
    TRUE ~ paste0("Outro/valor original: ", as.character(x))
  )
}

# ============================================================
# 6. Preparar bases de emigração e denominadores
# ============================================================

base_emigracao$COD_REGIAO_INDICADOR <- coalesce_colunas_38(base_emigracao, candidatas_emigracao$cod_regiao, "Não informado")
base_emigracao$COD_SETOR_INDICADOR <- coalesce_colunas_38(base_emigracao, candidatas_emigracao$cod_setor, "Não informado")
base_emigracao$COD_DR_INDICADOR <- coalesce_colunas_38(base_emigracao, candidatas_emigracao$cod_dr, "Não informado")
base_emigracao$MEIO_INDICADOR <- coalesce_colunas_38(base_emigracao, candidatas_emigracao$meio, "Não informado")
base_emigracao$ID_EMIGRANTE_INDICADOR <- coalesce_colunas_38(base_emigracao, candidatas_emigracao$id_emigrante)
base_emigracao$NOME_EMIGRANTE_INDICADOR <- padronizar_texto_38(coalesce_colunas_38(base_emigracao, candidatas_emigracao$nome_emigrante))
base_emigracao$SEXO_EMIGRANTE_INDICADOR <- recodificar_sexo_38(coalesce_colunas_38(base_emigracao, candidatas_emigracao$sexo))
base_emigracao$IDADE_PARTIDA_INDICADOR <- como_numero_38(coalesce_colunas_38(base_emigracao, candidatas_emigracao$idade_partida))
base_emigracao$MES_PARTIDA_INDICADOR <- como_numero_38(coalesce_colunas_38(base_emigracao, candidatas_emigracao$mes_partida))
base_emigracao$ANO_PARTIDA_INDICADOR <- como_numero_38(coalesce_colunas_38(base_emigracao, candidatas_emigracao$ano_partida))
base_emigracao$PAIS_DESTINO_PARTIDA_INDICADOR <- padronizar_texto_38(coalesce_colunas_38(base_emigracao, candidatas_emigracao$pais_destino_partida))
base_emigracao$PAIS_RESIDENCIA_ATUAL_INDICADOR <- padronizar_texto_38(coalesce_colunas_38(base_emigracao, candidatas_emigracao$pais_residencia_atual))
base_emigracao$NIVEL_INSTRUCAO_PARTIDA_INDICADOR <- recodificar_nivel_instrucao_38(coalesce_colunas_38(base_emigracao, candidatas_emigracao$nivel_instrucao_partida))
base_emigracao$MOTIVO_PARTIDA_INDICADOR <- recodificar_motivo_partida_38(coalesce_colunas_38(base_emigracao, candidatas_emigracao$motivo_partida))
base_emigracao$MOTIVO_PARTIDA_OUTRO_INDICADOR <- padronizar_texto_38(coalesce_colunas_38(base_emigracao, candidatas_emigracao$motivo_partida_outro))
base_emigracao$RECEBEU_REMESSA_INDICADOR <- recodificar_sim_nao_38(coalesce_colunas_38(base_emigracao, candidatas_emigracao$recebeu_remessa))
base_emigracao$ENVIOU_REMESSA_INDICADOR <- recodificar_sim_nao_38(coalesce_colunas_38(base_emigracao, candidatas_emigracao$enviou_remessa))

base_emigracao$FLAG_REGISTRO_EMIGRANTE <- !valor_vazio_38(base_emigracao$ID_EMIGRANTE_INDICADOR) |
  !valor_vazio_38(base_emigracao$NOME_EMIGRANTE_INDICADOR) |
  base_emigracao$SEXO_EMIGRANTE_INDICADOR %in% c("Masculino", "Feminino") |
  !is.na(base_emigracao$IDADE_PARTIDA_INDICADOR) |
  !valor_vazio_38(base_emigracao$PAIS_DESTINO_PARTIDA_INDICADOR) |
  !valor_vazio_38(base_emigracao$PAIS_RESIDENCIA_ATUAL_INDICADOR)

base_emigracao$FLAG_SEXO_INFORMADO <- base_emigracao$SEXO_EMIGRANTE_INDICADOR %in% c("Masculino", "Feminino")
base_emigracao$FLAG_IDADE_PARTIDA_VALIDA <- !is.na(base_emigracao$IDADE_PARTIDA_INDICADOR) &
  base_emigracao$IDADE_PARTIDA_INDICADOR >= 0 &
  base_emigracao$IDADE_PARTIDA_INDICADOR <= 99
base_emigracao$FLAG_ANO_PARTIDA_VALIDO <- !is.na(base_emigracao$ANO_PARTIDA_INDICADOR) &
  base_emigracao$ANO_PARTIDA_INDICADOR >= 2020 &
  base_emigracao$ANO_PARTIDA_INDICADOR <= 2025
base_emigracao$FLAG_MES_PARTIDA_VALIDO <- !is.na(base_emigracao$MES_PARTIDA_INDICADOR) &
  base_emigracao$MES_PARTIDA_INDICADOR >= 1 &
  base_emigracao$MES_PARTIDA_INDICADOR <= 12
base_emigracao$FLAG_RECEBEU_REMESSA <- base_emigracao$RECEBEU_REMESSA_INDICADOR == "Sim"
base_emigracao$FLAG_ENVIOU_REMESSA <- base_emigracao$ENVIOU_REMESSA_INDICADOR == "Sim"
base_emigracao$FLAG_PAIS_DESTINO_INFORMADO <- !valor_vazio_38(base_emigracao$PAIS_DESTINO_PARTIDA_INDICADOR)
base_emigracao$FLAG_PAIS_RESIDENCIA_INFORMADO <- !valor_vazio_38(base_emigracao$PAIS_RESIDENCIA_ATUAL_INDICADOR)

base_emigracao$GRUPO_IDADE_PARTIDA <- dplyr::case_when(
  base_emigracao$FLAG_IDADE_PARTIDA_VALIDA & base_emigracao$IDADE_PARTIDA_INDICADOR <= 14 ~ "0-14",
  base_emigracao$FLAG_IDADE_PARTIDA_VALIDA & base_emigracao$IDADE_PARTIDA_INDICADOR >= 15 & base_emigracao$IDADE_PARTIDA_INDICADOR <= 24 ~ "15-24",
  base_emigracao$FLAG_IDADE_PARTIDA_VALIDA & base_emigracao$IDADE_PARTIDA_INDICADOR >= 25 & base_emigracao$IDADE_PARTIDA_INDICADOR <= 34 ~ "25-34",
  base_emigracao$FLAG_IDADE_PARTIDA_VALIDA & base_emigracao$IDADE_PARTIDA_INDICADOR >= 35 & base_emigracao$IDADE_PARTIDA_INDICADOR <= 49 ~ "35-49",
  base_emigracao$FLAG_IDADE_PARTIDA_VALIDA & base_emigracao$IDADE_PARTIDA_INDICADOR >= 50 & base_emigracao$IDADE_PARTIDA_INDICADOR <= 64 ~ "50-64",
  base_emigracao$FLAG_IDADE_PARTIDA_VALIDA & base_emigracao$IDADE_PARTIDA_INDICADOR >= 65 ~ "65+",
  TRUE ~ "Idade não informada"
)

# Preparar agregado, se existir.
if (!is.null(base_agregado_emigracao)) {
  base_agregado_emigracao$COD_REGIAO_INDICADOR <- coalesce_colunas_38(base_agregado_emigracao, candidatas_agregado_emigracao$cod_regiao, "Não informado")
  base_agregado_emigracao$COD_SETOR_INDICADOR <- coalesce_colunas_38(base_agregado_emigracao, candidatas_agregado_emigracao$cod_setor, "Não informado")
  base_agregado_emigracao$COD_DR_INDICADOR <- coalesce_colunas_38(base_agregado_emigracao, candidatas_agregado_emigracao$cod_dr, "Não informado")
  base_agregado_emigracao$MEIO_INDICADOR <- coalesce_colunas_38(base_agregado_emigracao, candidatas_agregado_emigracao$meio, "Não informado")
  base_agregado_emigracao$HOUVE_EMIGRANTE_INDICADOR <- recodificar_sim_nao_38(coalesce_colunas_38(base_agregado_emigracao, candidatas_agregado_emigracao$houve_emigrante))
  base_agregado_emigracao$QTD_EMIGRANTES_INDICADOR <- como_numero_38(coalesce_colunas_38(base_agregado_emigracao, candidatas_agregado_emigracao$qtd_emigrantes))
  base_agregado_emigracao$TODOS_EMIGRANTES_LISTADOS_INDICADOR <- recodificar_sim_nao_38(coalesce_colunas_38(base_agregado_emigracao, candidatas_agregado_emigracao$todos_emigrantes_listados))
  base_agregado_emigracao$FLAG_AGREGADO_COM_EMIGRANTE <- base_agregado_emigracao$HOUVE_EMIGRANTE_INDICADOR == "Sim"
}

# Preparar denominadores populacionais, se possível.
if (!is.null(base_populacao_emigracao)) {
  base_populacao_emigracao$IDADE_INDICADOR <- como_numero_38(coalesce_colunas_38(base_populacao_emigracao, candidatas_pop$idade))
  base_populacao_emigracao$SEXO_INDICADOR <- recodificar_sexo_38(coalesce_colunas_38(base_populacao_emigracao, candidatas_pop$sexo))
  base_populacao_emigracao$CONDICAO_POPULACAO_INDICADOR <- recodificar_condicao_pop_38(coalesce_colunas_38(base_populacao_emigracao, candidatas_pop$condicao_populacao))
  base_populacao_emigracao$COD_REGIAO_INDICADOR <- coalesce_colunas_38(base_populacao_emigracao, candidatas_pop$cod_regiao, "Não informado")
  base_populacao_emigracao$COD_SETOR_INDICADOR <- coalesce_colunas_38(base_populacao_emigracao, candidatas_pop$cod_setor, "Não informado")
  base_populacao_emigracao$COD_DR_INDICADOR <- coalesce_colunas_38(base_populacao_emigracao, candidatas_pop$cod_dr, "Não informado")
  base_populacao_emigracao$MEIO_INDICADOR <- coalesce_colunas_38(base_populacao_emigracao, candidatas_pop$meio, "Não informado")

  base_populacao_emigracao$FLAG_RESIDENTE <- base_populacao_emigracao$CONDICAO_POPULACAO_INDICADOR %in% c(
    "Residente presente", "Residente ausente", "Residente - presença não informada"
  )
  base_populacao_emigracao$FLAG_IDADE_VALIDA <- !is.na(base_populacao_emigracao$IDADE_INDICADOR) &
    base_populacao_emigracao$IDADE_INDICADOR >= 0 &
    base_populacao_emigracao$IDADE_INDICADOR <= 130
}

# ============================================================
# 7. Diagnóstico de variáveis detectadas
# ============================================================

variaveis_emigracao_detectadas <- data.frame(
  bloco = names(candidatas_emigracao),
  variaveis_encontradas = vapply(candidatas_emigracao, function(v) {
    enc <- v[v %in% names(base_emigracao)]
    if (length(enc) == 0) "Nenhuma" else paste(enc, collapse = "; ")
  }, character(1)),
  primeira_usada = vapply(candidatas_emigracao, function(v) {
    enc <- v[v %in% names(base_emigracao)]
    if (length(enc) == 0) NA_character_ else enc[1]
  }, character(1)),
  stringsAsFactors = FALSE
)

variaveis_agregado_emigracao_detectadas <- if (!is.null(base_agregado_emigracao)) {
  data.frame(
    bloco = names(candidatas_agregado_emigracao),
    variaveis_encontradas = vapply(candidatas_agregado_emigracao, function(v) {
      enc <- v[v %in% names(base_agregado_emigracao)]
      if (length(enc) == 0) "Nenhuma" else paste(enc, collapse = "; ")
    }, character(1)),
    primeira_usada = vapply(candidatas_agregado_emigracao, function(v) {
      enc <- v[v %in% names(base_agregado_emigracao)]
      if (length(enc) == 0) NA_character_ else enc[1]
    }, character(1)),
    stringsAsFactors = FALSE
  )
} else {
  data.frame(bloco = character(), variaveis_encontradas = character(), primeira_usada = character(), stringsAsFactors = FALSE)
}

# ============================================================
# 8. Funções de cálculo dos indicadores de emigração
# ============================================================

calcular_denominadores_populacao <- function(base_pop, grupo_cols = NULL, nivel = "País") {
  if (is.null(base_pop)) {
    out <- data.frame(populacao_residente = NA_real_)
    out$nivel_agregacao <- nivel
    return(out |> dplyr::select(.data$nivel_agregacao, dplyr::everything()))
  }

  df <- base_pop |> dplyr::filter(.data$FLAG_RESIDENTE)
  grupo_cols <- if (is.null(grupo_cols)) character() else grupo_cols[grupo_cols %in% names(df)]

  resumir <- function(data) {
    data |>
      dplyr::summarise(populacao_residente = dplyr::n(), .groups = "drop")
  }

  if (length(grupo_cols) == 0) {
    out <- resumir(df) |> dplyr::mutate(nivel_agregacao = nivel, .before = 1)
  } else {
    out <- df |>
      dplyr::group_by(dplyr::across(dplyr::all_of(grupo_cols))) |>
      resumir() |>
      dplyr::mutate(nivel_agregacao = nivel, .before = 1)
  }

  out
}

calcular_metricas_emigracao <- function(df_emi, base_pop = NULL, grupo_cols = NULL, nivel = "País") {
  df <- df_emi |> dplyr::filter(.data$FLAG_REGISTRO_EMIGRANTE)
  grupo_cols <- if (is.null(grupo_cols)) character() else grupo_cols[grupo_cols %in% names(df)]

  resumir <- function(data) {
    data |>
      dplyr::summarise(
        emigrantes_declarados = dplyr::n(),
        emigrantes_masculinos = sum(.data$SEXO_EMIGRANTE_INDICADOR == "Masculino", na.rm = TRUE),
        emigrantes_femininos = sum(.data$SEXO_EMIGRANTE_INDICADOR == "Feminino", na.rm = TRUE),
        emigrantes_sexo_informado = sum(.data$FLAG_SEXO_INFORMADO, na.rm = TRUE),
        emigrantes_idade_partida_informada = sum(.data$FLAG_IDADE_PARTIDA_VALIDA, na.rm = TRUE),
        emigrantes_ano_partida_valido = sum(.data$FLAG_ANO_PARTIDA_VALIDO, na.rm = TRUE),
        emigrantes_com_pais_destino = sum(.data$FLAG_PAIS_DESTINO_INFORMADO, na.rm = TRUE),
        emigrantes_com_pais_residencia_atual = sum(.data$FLAG_PAIS_RESIDENCIA_INFORMADO, na.rm = TRUE),
        emigrantes_recebem_remessa = sum(.data$FLAG_RECEBEU_REMESSA, na.rm = TRUE),
        emigrantes_enviam_remessa = sum(.data$FLAG_ENVIOU_REMESSA, na.rm = TRUE),
        idade_media_partida = mean(.data$IDADE_PARTIDA_INDICADOR[.data$FLAG_IDADE_PARTIDA_VALIDA], na.rm = TRUE),
        idade_mediana_partida = stats::median(.data$IDADE_PARTIDA_INDICADOR[.data$FLAG_IDADE_PARTIDA_VALIDA], na.rm = TRUE),
        .groups = "drop"
      )
  }

  if (length(grupo_cols) == 0) {
    out <- resumir(df) |> dplyr::mutate(nivel_agregacao = nivel, .before = 1)
  } else {
    out <- df |>
      dplyr::group_by(dplyr::across(dplyr::all_of(grupo_cols))) |>
      resumir() |>
      dplyr::mutate(nivel_agregacao = nivel, .before = 1)
  }

  den <- calcular_denominadores_populacao(base_pop, grupo_cols, nivel)
  chaves <- c("nivel_agregacao", grupo_cols)
  chaves <- chaves[chaves %in% names(out) & chaves %in% names(den)]

  out |>
    dplyr::left_join(den, by = chaves) |>
    dplyr::mutate(
      taxa_emigracao_declarada_por_mil_residentes = safe_div(.data$emigrantes_declarados, .data$populacao_residente, 1000),
      prop_emigrantes_masculinos = safe_div(.data$emigrantes_masculinos, .data$emigrantes_sexo_informado, 100),
      prop_emigrantes_femininos = safe_div(.data$emigrantes_femininos, .data$emigrantes_sexo_informado, 100),
      prop_idade_partida_informada = safe_div(.data$emigrantes_idade_partida_informada, .data$emigrantes_declarados, 100),
      prop_com_pais_destino = safe_div(.data$emigrantes_com_pais_destino, .data$emigrantes_declarados, 100),
      prop_com_pais_residencia_atual = safe_div(.data$emigrantes_com_pais_residencia_atual, .data$emigrantes_declarados, 100),
      prop_recebem_remessa = safe_div(.data$emigrantes_recebem_remessa, .data$emigrantes_declarados, 100),
      prop_enviam_remessa = safe_div(.data$emigrantes_enviam_remessa, .data$emigrantes_declarados, 100),
      tipo_resultado = "Preliminar - não oficial"
    ) |>
    corrigir_inf_nan_38()
}

calcular_distribuicao_emigracao <- function(df, grupo_cols = NULL, var, nivel, filtro_logico = NULL, top_n = Inf) {
  if (!var %in% names(df)) return(data.frame())

  df_res <- df |> dplyr::filter(.data$FLAG_REGISTRO_EMIGRANTE)
  if (!is.null(filtro_logico)) df_res <- df_res[filtro_logico(df_res), , drop = FALSE]

  df_res <- df_res |> dplyr::mutate(CATEGORIA = as.character(.data[[var]]))
  df_res$CATEGORIA[is.na(df_res$CATEGORIA) | trimws(df_res$CATEGORIA) == ""] <- "Não informado"

  grupo_cols <- if (is.null(grupo_cols)) character() else grupo_cols[grupo_cols %in% names(df_res)]

  if (length(grupo_cols) == 0) {
    out <- df_res |>
      dplyr::count(.data$CATEGORIA, name = "frequencia") |>
      dplyr::arrange(dplyr::desc(.data$frequencia), .data$CATEGORIA) |>
      dplyr::mutate(total = sum(.data$frequencia), percentual = safe_div(.data$frequencia, .data$total, 100)) |>
      dplyr::mutate(nivel_agregacao = nivel, variavel = var, .before = 1)

    if (is.finite(top_n)) out <- out |> dplyr::slice_head(n = top_n)
  } else {
    out <- df_res |>
      dplyr::group_by(dplyr::across(dplyr::all_of(grupo_cols)), .data$CATEGORIA) |>
      dplyr::summarise(frequencia = dplyr::n(), .groups = "drop_last") |>
      dplyr::mutate(total = sum(.data$frequencia), percentual = safe_div(.data$frequencia, .data$total, 100)) |>
      dplyr::arrange(dplyr::across(dplyr::all_of(grupo_cols)), dplyr::desc(.data$frequencia), .data$CATEGORIA) |>
      dplyr::ungroup() |>
      dplyr::mutate(nivel_agregacao = nivel, variavel = var, .before = 1)

    if (is.finite(top_n)) {
      out <- out |>
        dplyr::group_by(dplyr::across(dplyr::all_of(grupo_cols))) |>
        dplyr::slice_head(n = top_n) |>
        dplyr::ungroup()
    }
  }

  out |> dplyr::mutate(tipo_resultado = "Preliminar - não oficial")
}

calcular_agregados_emigracao <- function(df_agregado, grupo_cols = NULL, nivel = "País") {
  if (is.null(df_agregado)) return(data.frame())

  grupo_cols <- if (is.null(grupo_cols)) character() else grupo_cols[grupo_cols %in% names(df_agregado)]

  resumir <- function(data) {
    data |>
      dplyr::summarise(
        agregados = dplyr::n(),
        agregados_com_resposta_emigracao = sum(.data$HOUVE_EMIGRANTE_INDICADOR %in% c("Sim", "Não"), na.rm = TRUE),
        agregados_com_emigrante = sum(.data$FLAG_AGREGADO_COM_EMIGRANTE, na.rm = TRUE),
        emigrantes_declarados_no_agregado = sum(.data$QTD_EMIGRANTES_INDICADOR, na.rm = TRUE),
        agregados_com_todos_emigrantes_listados = sum(.data$TODOS_EMIGRANTES_LISTADOS_INDICADOR == "Sim", na.rm = TRUE),
        agregados_com_emigrantes_nao_listados = sum(.data$TODOS_EMIGRANTES_LISTADOS_INDICADOR == "Não", na.rm = TRUE),
        .groups = "drop"
      )
  }

  if (length(grupo_cols) == 0) {
    out <- resumir(df_agregado) |> dplyr::mutate(nivel_agregacao = nivel, .before = 1)
  } else {
    out <- df_agregado |>
      dplyr::group_by(dplyr::across(dplyr::all_of(grupo_cols))) |>
      resumir() |>
      dplyr::mutate(nivel_agregacao = nivel, .before = 1)
  }

  out |>
    dplyr::mutate(
      prop_agregados_com_resposta_emigracao = safe_div(.data$agregados_com_resposta_emigracao, .data$agregados, 100),
      prop_agregados_com_emigrante = safe_div(.data$agregados_com_emigrante, .data$agregados_com_resposta_emigracao, 100),
      media_emigrantes_por_agregado_com_emigrante = safe_div(.data$emigrantes_declarados_no_agregado, .data$agregados_com_emigrante, 1),
      prop_agregados_com_emigrantes_nao_listados = safe_div(.data$agregados_com_emigrantes_nao_listados, .data$agregados_com_emigrante, 100),
      tipo_resultado = "Preliminar - não oficial"
    ) |>
    corrigir_inf_nan_38()
}

# ============================================================
# 9. Calcular produtos
# ============================================================

indicadores_emigracao_pais <- calcular_metricas_emigracao(base_emigracao, base_populacao_emigracao, NULL, "País")
indicadores_emigracao_regiao <- calcular_metricas_emigracao(base_emigracao, base_populacao_emigracao, c("COD_REGIAO_INDICADOR"), "Região")
indicadores_emigracao_setor <- calcular_metricas_emigracao(base_emigracao, base_populacao_emigracao, c("COD_REGIAO_INDICADOR", "COD_SETOR_INDICADOR"), "Setor")
indicadores_emigracao_dr <- calcular_metricas_emigracao(base_emigracao, base_populacao_emigracao, c("COD_REGIAO_INDICADOR", "COD_SETOR_INDICADOR", "COD_DR_INDICADOR"), "DR")
indicadores_emigracao_meio <- calcular_metricas_emigracao(base_emigracao, base_populacao_emigracao, c("MEIO_INDICADOR"), "Meio urbano/rural")
indicadores_emigracao_sexo <- calcular_metricas_emigracao(base_emigracao, base_populacao_emigracao, c("SEXO_EMIGRANTE_INDICADOR"), "Sexo do emigrante")
indicadores_emigracao_ano_partida <- calcular_metricas_emigracao(base_emigracao, base_populacao_emigracao, c("ANO_PARTIDA_INDICADOR"), "Ano de partida")
indicadores_emigracao_grupo_idade <- calcular_metricas_emigracao(base_emigracao, base_populacao_emigracao, c("GRUPO_IDADE_PARTIDA"), "Grupo de idade na partida")

indicadores_emigracao_consolidados <- dplyr::bind_rows(
  indicadores_emigracao_pais,
  indicadores_emigracao_regiao,
  indicadores_emigracao_setor,
  indicadores_emigracao_dr,
  indicadores_emigracao_meio,
  indicadores_emigracao_sexo,
  indicadores_emigracao_ano_partida,
  indicadores_emigracao_grupo_idade
)

dist_emigrantes_sexo <- calcular_distribuicao_emigracao(base_emigracao, NULL, "SEXO_EMIGRANTE_INDICADOR", "País")
dist_emigrantes_grupo_idade <- calcular_distribuicao_emigracao(base_emigracao, NULL, "GRUPO_IDADE_PARTIDA", "País")
dist_emigrantes_ano_partida <- calcular_distribuicao_emigracao(base_emigracao, NULL, "ANO_PARTIDA_INDICADOR", "País")
dist_emigrantes_nivel_instrucao <- calcular_distribuicao_emigracao(base_emigracao, NULL, "NIVEL_INSTRUCAO_PARTIDA_INDICADOR", "País")
dist_emigrantes_motivo_partida <- calcular_distribuicao_emigracao(base_emigracao, NULL, "MOTIVO_PARTIDA_INDICADOR", "País")
dist_emigrantes_recebeu_remessa <- calcular_distribuicao_emigracao(base_emigracao, NULL, "RECEBEU_REMESSA_INDICADOR", "País")
dist_emigrantes_enviou_remessa <- calcular_distribuicao_emigracao(base_emigracao, NULL, "ENVIOU_REMESSA_INDICADOR", "País")

top_pais_destino_partida <- calcular_distribuicao_emigracao(
  base_emigracao,
  NULL,
  "PAIS_DESTINO_PARTIDA_INDICADOR",
  "País - destino na partida",
  top_n = 50
)

top_pais_residencia_atual <- calcular_distribuicao_emigracao(
  base_emigracao,
  NULL,
  "PAIS_RESIDENCIA_ATUAL_INDICADOR",
  "País - residência atual",
  top_n = 50
)

top_motivo_partida_outro <- calcular_distribuicao_emigracao(
  base_emigracao,
  NULL,
  "MOTIVO_PARTIDA_OUTRO_INDICADOR",
  "País - outro motivo especificado",
  function(d) d$MOTIVO_PARTIDA_INDICADOR == "Outro",
  top_n = 100
)

indicadores_agregados_emigracao_pais <- calcular_agregados_emigracao(base_agregado_emigracao, NULL, "País")
indicadores_agregados_emigracao_regiao <- calcular_agregados_emigracao(base_agregado_emigracao, c("COD_REGIAO_INDICADOR"), "Região")
indicadores_agregados_emigracao_consolidados <- dplyr::bind_rows(indicadores_agregados_emigracao_pais, indicadores_agregados_emigracao_regiao)

diagnostico_base_emigracao <- data.frame(
  indicador = c(
    "Registros na base agregado_emigracao",
    "Registros classificados como emigrante",
    "Emigrantes com sexo informado",
    "Emigrantes com idade de partida válida",
    "Emigrantes com ano de partida válido",
    "Emigrantes com país de destino na partida informado",
    "Emigrantes com país de residência atual informado",
    "Emigrantes que receberam remessa declarada",
    "Emigrantes que enviaram remessa declarada",
    "Base de agregados disponível",
    "Base populacional denominadora disponível"
  ),
  valor = c(
    nrow(base_emigracao),
    sum(base_emigracao$FLAG_REGISTRO_EMIGRANTE, na.rm = TRUE),
    sum(base_emigracao$FLAG_REGISTRO_EMIGRANTE & base_emigracao$FLAG_SEXO_INFORMADO, na.rm = TRUE),
    sum(base_emigracao$FLAG_REGISTRO_EMIGRANTE & base_emigracao$FLAG_IDADE_PARTIDA_VALIDA, na.rm = TRUE),
    sum(base_emigracao$FLAG_REGISTRO_EMIGRANTE & base_emigracao$FLAG_ANO_PARTIDA_VALIDO, na.rm = TRUE),
    sum(base_emigracao$FLAG_REGISTRO_EMIGRANTE & base_emigracao$FLAG_PAIS_DESTINO_INFORMADO, na.rm = TRUE),
    sum(base_emigracao$FLAG_REGISTRO_EMIGRANTE & base_emigracao$FLAG_PAIS_RESIDENCIA_INFORMADO, na.rm = TRUE),
    sum(base_emigracao$FLAG_REGISTRO_EMIGRANTE & base_emigracao$FLAG_RECEBEU_REMESSA, na.rm = TRUE),
    sum(base_emigracao$FLAG_REGISTRO_EMIGRANTE & base_emigracao$FLAG_ENVIOU_REMESSA, na.rm = TRUE),
    ifelse(is.null(base_agregado_emigracao), 0, 1),
    ifelse(is.null(base_populacao_emigracao), 0, 1)
  ),
  stringsAsFactors = FALSE
) |>
  dplyr::mutate(
    percentual_sobre_base_emigracao = safe_div(.data$valor, nrow(base_emigracao), 100),
    tipo_resultado = "Diagnóstico preliminar"
  ) |>
  corrigir_inf_nan_38()

# ============================================================
# 10. Salvar produtos
# ============================================================

pasta_ind_emigracao <- if (exists("pastas_indicadores", inherits = TRUE) && "indicadores_emigracao" %in% names(pastas_indicadores)) {
  criar_pasta(pastas_indicadores$indicadores_emigracao)
} else {
  criar_pasta(file.path(pasta_raiz, "output_indicadores_preliminares_rgph4", "indicadores_emigracao"))
}

pasta_graficos <- criar_pasta(pastas_indicadores$graficos)

produtos_emigracao <- list(
  base_emigracao = base_emigracao,
  base_agregado_emigracao = base_agregado_emigracao,
  variaveis_emigracao_detectadas = variaveis_emigracao_detectadas,
  variaveis_agregado_emigracao_detectadas = variaveis_agregado_emigracao_detectadas,
  diagnostico_base_emigracao = diagnostico_base_emigracao,
  indicadores_emigracao_pais = indicadores_emigracao_pais,
  indicadores_emigracao_regiao = indicadores_emigracao_regiao,
  indicadores_emigracao_setor = indicadores_emigracao_setor,
  indicadores_emigracao_dr = indicadores_emigracao_dr,
  indicadores_emigracao_meio = indicadores_emigracao_meio,
  indicadores_emigracao_sexo = indicadores_emigracao_sexo,
  indicadores_emigracao_ano_partida = indicadores_emigracao_ano_partida,
  indicadores_emigracao_grupo_idade = indicadores_emigracao_grupo_idade,
  indicadores_emigracao_consolidados = indicadores_emigracao_consolidados,
  indicadores_agregados_emigracao_pais = indicadores_agregados_emigracao_pais,
  indicadores_agregados_emigracao_regiao = indicadores_agregados_emigracao_regiao,
  indicadores_agregados_emigracao_consolidados = indicadores_agregados_emigracao_consolidados,
  dist_emigrantes_sexo = dist_emigrantes_sexo,
  dist_emigrantes_grupo_idade = dist_emigrantes_grupo_idade,
  dist_emigrantes_ano_partida = dist_emigrantes_ano_partida,
  dist_emigrantes_nivel_instrucao = dist_emigrantes_nivel_instrucao,
  dist_emigrantes_motivo_partida = dist_emigrantes_motivo_partida,
  dist_emigrantes_recebeu_remessa = dist_emigrantes_recebeu_remessa,
  dist_emigrantes_enviou_remessa = dist_emigrantes_enviou_remessa,
  top_pais_destino_partida = top_pais_destino_partida,
  top_pais_residencia_atual = top_pais_residencia_atual,
  top_motivo_partida_outro = top_motivo_partida_outro
)

arquivo_produtos_38_rds <- file.path(pasta_ind_emigracao, paste0("produtos_indicadores_emigracao_", id_execucao_indicadores, ".rds"))
arquivo_produtos_38_atual_rds <- file.path(pasta_ind_emigracao, "produtos_indicadores_emigracao_atual.rds")
arquivo_base_38_rds <- file.path(pasta_ind_emigracao, paste0("base_emigracao_", id_execucao_indicadores, ".rds"))
arquivo_base_38_atual_rds <- file.path(pasta_ind_emigracao, "base_emigracao_atual.rds")

salvar_rds_seguro(produtos_emigracao, arquivo_produtos_38_rds)
salvar_rds_seguro(produtos_emigracao, arquivo_produtos_38_atual_rds)
salvar_rds_seguro(base_emigracao, arquivo_base_38_rds)
salvar_rds_seguro(base_emigracao, arquivo_base_38_atual_rds)

tabelas_csv <- list(
  variaveis_emigracao_detectadas = variaveis_emigracao_detectadas,
  variaveis_agregado_emigracao_detectadas = variaveis_agregado_emigracao_detectadas,
  diagnostico_base_emigracao = diagnostico_base_emigracao,
  indicadores_emigracao_pais = indicadores_emigracao_pais,
  indicadores_emigracao_regiao = indicadores_emigracao_regiao,
  indicadores_emigracao_setor = indicadores_emigracao_setor,
  indicadores_emigracao_dr = indicadores_emigracao_dr,
  indicadores_emigracao_meio = indicadores_emigracao_meio,
  indicadores_emigracao_sexo = indicadores_emigracao_sexo,
  indicadores_emigracao_ano_partida = indicadores_emigracao_ano_partida,
  indicadores_emigracao_grupo_idade = indicadores_emigracao_grupo_idade,
  indicadores_emigracao_consolidados = indicadores_emigracao_consolidados,
  indicadores_agregados_emigracao_pais = indicadores_agregados_emigracao_pais,
  indicadores_agregados_emigracao_regiao = indicadores_agregados_emigracao_regiao,
  indicadores_agregados_emigracao_consolidados = indicadores_agregados_emigracao_consolidados,
  dist_emigrantes_sexo = dist_emigrantes_sexo,
  dist_emigrantes_grupo_idade = dist_emigrantes_grupo_idade,
  dist_emigrantes_ano_partida = dist_emigrantes_ano_partida,
  dist_emigrantes_nivel_instrucao = dist_emigrantes_nivel_instrucao,
  dist_emigrantes_motivo_partida = dist_emigrantes_motivo_partida,
  dist_emigrantes_recebeu_remessa = dist_emigrantes_recebeu_remessa,
  dist_emigrantes_enviou_remessa = dist_emigrantes_enviou_remessa,
  top_pais_destino_partida = top_pais_destino_partida,
  top_pais_residencia_atual = top_pais_residencia_atual,
  top_motivo_partida_outro = top_motivo_partida_outro
)

arquivos_csv_gerados <- list()
for (nm in names(tabelas_csv)) {
  arq <- file.path(pasta_ind_emigracao, paste0(nm, "_", id_execucao_indicadores, ".csv"))
  salvar_csv_seguro(tabelas_csv[[nm]], arq)
  arquivos_csv_gerados[[nm]] <- data.frame(
    produto = nm,
    tipo = "csv",
    arquivo = arq,
    linhas = nrow(tabelas_csv[[nm]]),
    colunas = ncol(tabelas_csv[[nm]]),
    stringsAsFactors = FALSE
  )
}

arquivos_csv_gerados <- dplyr::bind_rows(arquivos_csv_gerados)

# ============================================================
# 11. Gráficos básicos
# ============================================================

arquivos_graficos <- data.frame(grafico = character(), arquivo = character(), status = character(), stringsAsFactors = FALSE)

registrar_grafico <- function(nome_grafico, arquivo, status) {
  data.frame(grafico = nome_grafico, arquivo = arquivo, status = status, stringsAsFactors = FALSE)
}

if (usar_ggplot2) {
  grafico_emigrantes_regiao <- file.path(pasta_graficos, paste0("grafico_emigrantes_regiao_", id_execucao_indicadores, ".png"))
  tryCatch({
    dados <- indicadores_emigracao_regiao |>
      dplyr::filter(!is.na(.data$emigrantes_declarados)) |>
      dplyr::mutate(COD_REGIAO_PLOT = stats::reorder(as.character(.data$COD_REGIAO_INDICADOR), .data$emigrantes_declarados))

    if (nrow(dados) > 0) {
      p <- ggplot2::ggplot(dados, ggplot2::aes(x = .data$COD_REGIAO_PLOT, y = .data$emigrantes_declarados)) +
        ggplot2::geom_col() +
        ggplot2::coord_flip() +
        ggplot2::labs(title = "Emigrantes declarados por região - preliminar", x = "Região", y = "Emigrantes") +
        ggplot2::theme_minimal()
      ggplot2::ggsave(grafico_emigrantes_regiao, p, width = 9, height = 5, dpi = 120)
      arquivos_graficos <- dplyr::bind_rows(arquivos_graficos, registrar_grafico("Emigrantes por região", grafico_emigrantes_regiao, "gerado"))
    } else {
      arquivos_graficos <- dplyr::bind_rows(arquivos_graficos, registrar_grafico("Emigrantes por região", grafico_emigrantes_regiao, "não gerado: tabela vazia"))
    }
  }, error = function(e) {
    arquivos_graficos <<- dplyr::bind_rows(arquivos_graficos, registrar_grafico("Emigrantes por região", grafico_emigrantes_regiao, paste("erro:", conditionMessage(e))))
  })

  grafico_emigrantes_ano <- file.path(pasta_graficos, paste0("grafico_emigrantes_ano_partida_", id_execucao_indicadores, ".png"))
  tryCatch({
    dados <- dist_emigrantes_ano_partida |>
      dplyr::filter(!is.na(.data$CATEGORIA), .data$CATEGORIA != "Não informado")

    if (nrow(dados) > 0) {
      p <- ggplot2::ggplot(dados, ggplot2::aes(x = .data$CATEGORIA, y = .data$frequencia)) +
        ggplot2::geom_col() +
        ggplot2::labs(title = "Emigrantes declarados por ano de partida - preliminar", x = "Ano de partida", y = "Emigrantes") +
        ggplot2::theme_minimal()
      ggplot2::ggsave(grafico_emigrantes_ano, p, width = 9, height = 5, dpi = 120)
      arquivos_graficos <- dplyr::bind_rows(arquivos_graficos, registrar_grafico("Emigrantes por ano de partida", grafico_emigrantes_ano, "gerado"))
    } else {
      arquivos_graficos <- dplyr::bind_rows(arquivos_graficos, registrar_grafico("Emigrantes por ano de partida", grafico_emigrantes_ano, "não gerado: tabela vazia"))
    }
  }, error = function(e) {
    arquivos_graficos <<- dplyr::bind_rows(arquivos_graficos, registrar_grafico("Emigrantes por ano de partida", grafico_emigrantes_ano, paste("erro:", conditionMessage(e))))
  })

  grafico_motivo_partida <- file.path(pasta_graficos, paste0("grafico_motivo_partida_emigrantes_", id_execucao_indicadores, ".png"))
  tryCatch({
    dados <- dist_emigrantes_motivo_partida |>
      dplyr::filter(!is.na(.data$CATEGORIA), .data$CATEGORIA != "Não informado") |>
      dplyr::mutate(CATEGORIA_PLOT = stats::reorder(as.character(.data$CATEGORIA), .data$frequencia))

    if (nrow(dados) > 0) {
      p <- ggplot2::ggplot(dados, ggplot2::aes(x = .data$CATEGORIA_PLOT, y = .data$frequencia)) +
        ggplot2::geom_col() +
        ggplot2::coord_flip() +
        ggplot2::labs(title = "Motivo principal da partida dos emigrantes - preliminar", x = NULL, y = "Emigrantes") +
        ggplot2::theme_minimal()
      ggplot2::ggsave(grafico_motivo_partida, p, width = 9, height = 5, dpi = 120)
      arquivos_graficos <- dplyr::bind_rows(arquivos_graficos, registrar_grafico("Motivo principal da partida", grafico_motivo_partida, "gerado"))
    } else {
      arquivos_graficos <- dplyr::bind_rows(arquivos_graficos, registrar_grafico("Motivo principal da partida", grafico_motivo_partida, "não gerado: tabela vazia"))
    }
  }, error = function(e) {
    arquivos_graficos <<- dplyr::bind_rows(arquivos_graficos, registrar_grafico("Motivo principal da partida", grafico_motivo_partida, paste("erro:", conditionMessage(e))))
  })

  grafico_pais_residencia <- file.path(pasta_graficos, paste0("grafico_top_pais_residencia_emigrantes_", id_execucao_indicadores, ".png"))
  tryCatch({
    dados <- top_pais_residencia_atual |>
      dplyr::filter(!is.na(.data$CATEGORIA), .data$CATEGORIA != "Não informado") |>
      dplyr::slice_head(n = 15) |>
      dplyr::mutate(CATEGORIA_PLOT = stats::reorder(as.character(.data$CATEGORIA), .data$frequencia))

    if (nrow(dados) > 0) {
      p <- ggplot2::ggplot(dados, ggplot2::aes(x = .data$CATEGORIA_PLOT, y = .data$frequencia)) +
        ggplot2::geom_col() +
        ggplot2::coord_flip() +
        ggplot2::labs(title = "Principais países de residência atual dos emigrantes - preliminar", x = NULL, y = "Emigrantes") +
        ggplot2::theme_minimal()
      ggplot2::ggsave(grafico_pais_residencia, p, width = 9, height = 6, dpi = 120)
      arquivos_graficos <- dplyr::bind_rows(arquivos_graficos, registrar_grafico("Top países de residência atual", grafico_pais_residencia, "gerado"))
    } else {
      arquivos_graficos <- dplyr::bind_rows(arquivos_graficos, registrar_grafico("Top países de residência atual", grafico_pais_residencia, "não gerado: tabela vazia"))
    }
  }, error = function(e) {
    arquivos_graficos <<- dplyr::bind_rows(arquivos_graficos, registrar_grafico("Top países de residência atual", grafico_pais_residencia, paste("erro:", conditionMessage(e))))
  })
} else {
  arquivos_graficos <- data.frame(
    grafico = c("Emigrantes por região", "Emigrantes por ano de partida", "Motivo principal da partida", "Top países de residência atual"),
    arquivo = NA_character_,
    status = "não gerado: pacote ggplot2 ausente",
    stringsAsFactors = FALSE
  )
}

salvar_csv_seguro(arquivos_graficos, file.path(pasta_ind_emigracao, paste0("graficos_indicadores_emigracao_", id_execucao_indicadores, ".csv")))

# ============================================================
# 12. Relatório HTML
# ============================================================

formatar_indicadores_chave_38 <- function(df_pais) {
  campos <- c(
    "emigrantes_declarados",
    "populacao_residente",
    "taxa_emigracao_declarada_por_mil_residentes",
    "emigrantes_masculinos",
    "emigrantes_femininos",
    "prop_emigrantes_masculinos",
    "idade_media_partida",
    "idade_mediana_partida",
    "emigrantes_com_pais_residencia_atual",
    "prop_com_pais_residencia_atual",
    "emigrantes_recebem_remessa",
    "prop_recebem_remessa",
    "emigrantes_enviam_remessa",
    "prop_enviam_remessa"
  )

  rotulos <- c(
    "Emigrantes declarados",
    "População residente denominadora",
    "Taxa preliminar de emigração por mil residentes",
    "Emigrantes masculinos",
    "Emigrantes femininos",
    "Emigrantes masculinos entre sexo informado (%)",
    "Idade média na partida",
    "Idade mediana na partida",
    "Emigrantes com país de residência atual informado",
    "Emigrantes com país de residência atual informado (%)",
    "Emigrantes que receberam remessa",
    "Emigrantes que receberam remessa (%)",
    "Emigrantes que enviaram remessa",
    "Emigrantes que enviaram remessa (%)"
  )

  valores <- vapply(campos, function(campo) {
    if (campo %in% names(df_pais)) as.numeric(df_pais[[campo]][1]) else NA_real_
  }, numeric(1))

  data.frame(indicador = rotulos, valor = round(valores, 3), stringsAsFactors = FALSE)
}

indicadores_chave_38 <- formatar_indicadores_chave_38(indicadores_emigracao_pais)

img_html <- function(arquivo, titulo) {
  if (is.na(arquivo) || !file.exists(arquivo)) return("")
  paste0("<h3>", esc_html(titulo), "</h3><p><img src='", esc_html(normalizar_caminho(arquivo)), "' style='max-width:100%;height:auto;border:1px solid #ddd;'></p>")
}

html_graficos <- paste0(vapply(seq_len(nrow(arquivos_graficos)), function(i) {
  if (arquivos_graficos$status[i] == "gerado") {
    img_html(arquivos_graficos$arquivo[i], arquivos_graficos$grafico[i])
  } else {
    paste0("<p><em>", esc_html(arquivos_graficos$grafico[i]), ": ", esc_html(arquivos_graficos$status[i]), "</em></p>")
  }
}, character(1)), collapse = "\n")

corpo_relatorio_38 <- paste0(
  "<h1>RGPH4 - Indicadores preliminares de emigração internacional</h1>",
  "<p><strong>ID da execução:</strong> <span class='mono'>", esc_html(id_execucao_indicadores), "</span></p>",
  "<p><strong>Data/hora:</strong> ", esc_html(format(Sys.time(), "%Y-%m-%d %H:%M:%S")), "</p>",
  "<div class='nota'><strong>Aviso metodológico:</strong> Indicadores preliminares, internos e não oficiais. As taxas dependem da disponibilidade da base demográfica do script 33 como denominador e não substituem estimativas finais de migração.</div>",
  "<h2>1. Indicadores-chave - país</h2>", criar_tabela_html(indicadores_chave_38),
  "<h2>2. Diagnóstico da base</h2>", criar_tabela_html(diagnostico_base_emigracao),
  "<h2>3. Variáveis de emigração detectadas</h2>", criar_tabela_html(variaveis_emigracao_detectadas),
  "<h2>4. Variáveis de emigração no agregado detectadas</h2>", criar_tabela_html(variaveis_agregado_emigracao_detectadas),
  "<h2>5. Indicadores de emigração por região</h2>", criar_tabela_html(indicadores_emigracao_regiao),
  "<h2>6. Indicadores de emigração por ano de partida</h2>", criar_tabela_html(indicadores_emigracao_ano_partida),
  "<h2>7. Distribuição por sexo</h2>", criar_tabela_html(dist_emigrantes_sexo),
  "<h2>8. Distribuição por grupo de idade na partida</h2>", criar_tabela_html(dist_emigrantes_grupo_idade),
  "<h2>9. Distribuição por nível de instrução na partida</h2>", criar_tabela_html(dist_emigrantes_nivel_instrucao),
  "<h2>10. Motivo principal da partida</h2>", criar_tabela_html(dist_emigrantes_motivo_partida),
  "<h2>11. Principais países de destino na partida</h2>", criar_tabela_html(top_pais_destino_partida),
  "<h2>12. Principais países de residência atual</h2>", criar_tabela_html(top_pais_residencia_atual),
  "<h2>13. Remessas recebidas e enviadas</h2>", criar_tabela_html(dplyr::bind_rows(dist_emigrantes_recebeu_remessa, dist_emigrantes_enviou_remessa)),
  "<h2>14. Indicadores de emigração no agregado</h2>", criar_tabela_html(indicadores_agregados_emigracao_pais),
  "<h2>15. Gráficos exploratórios</h2>", html_graficos,
  "<h2>16. Arquivos gerados</h2>", criar_tabela_html(dplyr::bind_rows(
    data.frame(produto = "produtos_indicadores_emigracao_rds", tipo = "rds", arquivo = arquivo_produtos_38_rds, linhas = NA_integer_, colunas = NA_integer_, stringsAsFactors = FALSE),
    arquivos_csv_gerados,
    data.frame(produto = arquivos_graficos$grafico, tipo = "png", arquivo = arquivos_graficos$arquivo, linhas = NA_integer_, colunas = NA_integer_, stringsAsFactors = FALSE)
  )),
  "<div class='rodape'>Relatório gerado automaticamente pelo script 38_calcular_indicadores_emigracao_internacional.R.</div>"
)

arquivo_relatorio_38 <- file.path(pasta_ind_emigracao, paste0("relatorio_indicadores_emigracao_", id_execucao_indicadores, ".html"))
gerar_html_simples("RGPH4 - Indicadores preliminares de emigração internacional", corpo_relatorio_38, arquivo_relatorio_38)

arquivo_relatorio_38_relatorios <- file.path(pastas_indicadores$relatorios, paste0("relatorio_indicadores_emigracao_", id_execucao_indicadores, ".html"))
gerar_html_simples("RGPH4 - Indicadores preliminares de emigração internacional", corpo_relatorio_38, arquivo_relatorio_38_relatorios)

# ============================================================
# 13. Resumo final
# ============================================================

fim_script_38 <- Sys.time()
duracao_script_38 <- difftime(fim_script_38, inicio_script_38, units = "secs")

resumo_execucao_script_38 <- data.frame(
  id_execucao_indicadores = id_execucao_indicadores,
  script = "38_calcular_indicadores_emigracao_internacional.R",
  inicio = format(inicio_script_38, "%Y-%m-%d %H:%M:%S"),
  fim = format(fim_script_38, "%Y-%m-%d %H:%M:%S"),
  duracao_segundos = as.numeric(duracao_script_38),
  registros_emigracao = nrow(base_emigracao),
  emigrantes_declarados = indicadores_emigracao_pais$emigrantes_declarados[1],
  taxa_emigracao_declarada_por_mil_residentes = indicadores_emigracao_pais$taxa_emigracao_declarada_por_mil_residentes[1],
  idade_media_partida = indicadores_emigracao_pais$idade_media_partida[1],
  emigrantes_recebem_remessa = indicadores_emigracao_pais$emigrantes_recebem_remessa[1],
  emigrantes_enviam_remessa = indicadores_emigracao_pais$emigrantes_enviam_remessa[1],
  arquivo_produtos_rds = arquivo_produtos_38_rds,
  relatorio_html = arquivo_relatorio_38,
  stringsAsFactors = FALSE
)

salvar_csv_seguro(resumo_execucao_script_38, file.path(pasta_ind_emigracao, paste0("resumo_execucao_script_38_", id_execucao_indicadores, ".csv")))
salvar_rds_seguro(resumo_execucao_script_38, file.path(pasta_ind_emigracao, paste0("resumo_execucao_script_38_", id_execucao_indicadores, ".rds")))

cat("\nIndicadores preliminares de emigração internacional calculados.\n")
cat("Registros na base de emigração:", nrow(base_emigracao), "\n")
cat("Emigrantes declarados:", indicadores_emigracao_pais$emigrantes_declarados[1], "\n")
cat("Taxa preliminar de emigração por mil residentes:", round(indicadores_emigracao_pais$taxa_emigracao_declarada_por_mil_residentes[1], 3), "\n")
cat("Idade média na partida:", round(indicadores_emigracao_pais$idade_media_partida[1], 2), "\n")
cat("Emigrantes que receberam remessa:", indicadores_emigracao_pais$emigrantes_recebem_remessa[1], "\n")
cat("Emigrantes que enviaram remessa:", indicadores_emigracao_pais$emigrantes_enviam_remessa[1], "\n")
cat("Produtos RDS:", arquivo_produtos_38_rds, "\n")
cat("Relatório HTML:", arquivo_relatorio_38, "\n")
cat("Duração:", round(as.numeric(duracao_script_38), 2), "segundos\n")
cat("============================================================\n")
