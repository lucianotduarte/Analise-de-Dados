# -*- coding: UTF-8 -*-
# ============================================================
# RGPH4 - Etapa 3: Indicadores derivados preliminares
# Script 41: Calcular indicadores preliminares de edifício
# Arquivo: 41_calcular_indicadores_edificio.R
# ============================================================
# Objetivo:
# - Carregar a configuração da Etapa 3.
# - Reaproveitar a base de edifício preparada pelo script 32.
# - Padronizar variáveis do módulo de edifício.
# - Calcular indicadores preliminares sobre identificação, georreferenciamento,
#   tipo de ponto, tipo de estrutura, tipo de edifício, caracterização e estado
#   de construção.
# - Quando a base de alojamento estiver disponível, calcular vínculo preliminar
#   entre edifícios e alojamentos pelo código GEO do edifício.
# - Gerar saídas em RDS, CSV, HTML e gráficos básicos.
#
# Variáveis principais tratadas no dicionário SAR RGPH.xlsx:
# - EDA000: id do edifício.
# - ED_NUMESTRU: número da estrutura associada ao edifício.
# - ED_COD_GEO_FIXO: código GEO original do edifício.
# - ED_COD_GEO_FIXO_CARTOGRAFIA: código GEO original do edifício na cartografia.
# - COD_ESTRUTURA: código da estrutura associada ao edifício.
# - EDXPT: coordenada X do ponto.
# - EDYPT: coordenada Y do ponto.
# - EDZPT: coordenada Z do ponto.
# - ED_PRECISAO_PT: precisão horizontal do ponto.
# - ED_NUMSAT_PT: número de satélites usados para obter a coordenada do ponto.
# - ED_TIPO_PONTO: tipo de ponto do edifício, se já existente ou ponto novo.
# - EDA001: tipo de estrutura.
# - EDA002/EDA002A/EDA002B: localidade.
# - EDA003/EDA003A/EDA003B: tipo de edifício e nome/estrutura associada.
# - EDA004/EDA004A: caracterização do edifício.
# - EDA005: estado de construção.
#
# Observação metodológica:
# Os indicadores produzidos neste script são preliminares, internos e não oficiais.
# Eles servem para controle de qualidade, avaliação da coleta, sala de veille e
# coordenação técnica. Não substituem os resultados finais editados e imputados.
# ============================================================

options(stringsAsFactors = FALSE, scipen = 999, encoding = "UTF-8", warn = 1)

inicio_script_41 <- Sys.time()

cat("============================================================\n")
cat("RGPH4 - Etapa 3: Script 41 - Indicadores de edifício\n")
cat("Início:", format(inicio_script_41, "%Y-%m-%d %H:%M:%S"), "\n")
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

pacotes_obrigatorios_41 <- c("dplyr", "readr", "stringr", "tidyr")
pacotes_ausentes_41 <- pacotes_obrigatorios_41[
  !vapply(pacotes_obrigatorios_41, requireNamespace, logical(1), quietly = TRUE)
]

if (length(pacotes_ausentes_41) > 0) {
  stop(
    "Pacotes obrigatórios ausentes para o script 41: ",
    paste(pacotes_ausentes_41, collapse = ", "),
    ". Instale com install.packages(c(",
    paste(sprintf('"%s"', pacotes_ausentes_41), collapse = ", "),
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

remover_acentos_41 <- function(x) {
  x <- as.character(x)
  y <- suppressWarnings(iconv(x, from = "", to = "ASCII//TRANSLIT"))
  y[is.na(y)] <- x[is.na(y)]
  y
}

normalizar_categoria_41 <- function(x) {
  x <- as.character(x)
  x <- remover_acentos_41(x)
  x <- toupper(trimws(x))
  x <- gsub("[[:space:]]+", "_", x)
  x <- gsub("[^A-Z0-9_]+", "_", x)
  x <- gsub("_+", "_", x)
  x <- gsub("^_|_$", "", x)
  x[x == "" | is.na(x)] <- NA_character_
  x
}

padronizar_texto_41 <- function(x) {
  x <- as.character(x)
  x <- trimws(x)
  x <- gsub("[[:space:]]+", " ", x)
  x[x == "" | is.na(x)] <- NA_character_
  x
}

valor_vazio_41 <- function(x) {
  is.na(x) | trimws(as.character(x)) == ""
}

como_numero_41 <- function(x) {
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

coalesce_colunas_41 <- function(df, candidatas, padrao = NA_character_) {
  candidatas <- candidatas[candidatas %in% names(df)]
  if (length(candidatas) == 0) return(rep(padrao, nrow(df)))

  x <- as.character(df[[candidatas[1]]])

  if (length(candidatas) > 1) {
    for (col in candidatas[-1]) {
      vazio <- valor_vazio_41(x)
      x[vazio] <- as.character(df[[col]][vazio])
    }
  }

  x[valor_vazio_41(x)] <- NA_character_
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

corrigir_inf_nan_41 <- function(df) {
  df[] <- lapply(df, function(x) {
    if (is.numeric(x)) x[is.nan(x) | is.infinite(x)] <- NA_real_
    x
  })
  df
}

# ============================================================
# 4. Carregar base de edifício e, opcionalmente, alojamento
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

bases_32 <- carregar_bases_analiticas_32()

base_edificio <- extrair_base_lista(
  bases_32,
  c("edificio", "edificios", "base_edificio_indicadores", "base_edificios_indicadores", "edifício", "edifícios")
)

base_alojamento_vinculo <- extrair_base_lista(
  bases_32,
  c("alojamento", "alojamentos", "base_alojamento_indicadores", "base_alojamentos_indicadores", "unidades_alojamento")
)

if (is.null(base_edificio)) {
  stop(
    "Não foi possível localizar a base do módulo edifício. ",
    "Execute antes o script 32 e confirme se a lista contém a base 'edificio'.",
    call. = FALSE
  )
}

if (nrow(base_edificio) == 0) stop("A base de edifício carregada está vazia.", call. = FALSE)

# ============================================================
# 5. Variáveis candidatas e recodificações
# ============================================================

candidatas_edificio <- list(
  cod_regiao = c("COD_REGIAO_INDICADOR", "COD_REGIAO_PAD", "COD_REGIAO", "REGIAO"),
  cod_setor = c("COD_SETOR_INDICADOR", "COD_SETOR_PAD", "COD_SETOR", "SETOR"),
  cod_dr = c("COD_DR_INDICADOR", "COD_DR_PAD", "COD_DR", "DR"),
  cod_loc = c("COD_LOC_INDICADOR", "COD_LOC_PAD", "COD_LOC", "LOCALIDADE"),
  meio = c("MEIO_INDICADOR", "MEIO_PAD", "MILIEU", "URBANO_RURAL", "MEIO"),
  type = c("TYPE"),
  id_edificio = c("ID_EDIFICIO_INDICADOR", "EDA000"),
  ed_numestru = c("ED_NUMESTRU_INDICADOR", "ED_NUMESTRU"),
  ed_cod_geo_fixo = c("ED_COD_GEO_FIXO_INDICADOR", "ED_COD_GEO_FIXO"),
  ed_cod_geo_fixo_cartografia = c("ED_COD_GEO_FIXO_CARTOGRAFIA_INDICADOR", "ED_COD_GEO_FIXO_CARTOGRAFIA"),
  cod_estrutura = c("COD_ESTRUTURA_INDICADOR", "COD_ESTRUTURA"),
  x_pt = c("COORD_X_INDICADOR", "EDXPT"),
  y_pt = c("COORD_Y_INDICADOR", "EDYPT"),
  z_pt = c("COORD_Z_INDICADOR", "EDZPT"),
  precisao_pt = c("PRECISAO_PT_INDICADOR", "ED_PRECISAO_PT"),
  numsat_pt = c("NUMSAT_PT_INDICADOR", "ED_NUMSAT_PT"),
  tipo_ponto = c("TIPO_PONTO_INDICADOR", "ED_TIPO_PONTO"),
  tipo_estrutura = c("TIPO_ESTRUTURA_INDICADOR", "EDA001"),
  localidade_tipo = c("LOCALIDADE_TIPO_INDICADOR", "EDA002"),
  localidade_nome = c("LOCALIDADE_NOME_INDICADOR", "EDA002A"),
  localidade_outro_nome = c("LOCALIDADE_OUTRO_NOME_INDICADOR", "EDA002B"),
  tipo_edificio = c("TIPO_EDIFICIO_INDICADOR", "EDA003"),
  nome_edificio_principal = c("NOME_EDIFICIO_PRINCIPAL_INDICADOR", "EDA003A"),
  nome_estrutura_anexo = c("NOME_ESTRUTURA_ANEXO_INDICADOR", "EDA003B"),
  caracterizacao_edificio = c("CARACTERIZACAO_EDIFICIO_INDICADOR", "EDA004"),
  caracterizacao_edificio_outro = c("CARACTERIZACAO_EDIFICIO_OUTRO_INDICADOR", "EDA004A"),
  estado_construcao = c("ESTADO_CONSTRUCAO_INDICADOR", "EDA005")
)

candidatas_alojamento_vinculo <- list(
  id_alojamento = c("ID_ALOJAMENTO_INDICADOR", "ALA000"),
  ed_cod_geo_fixo = c("ED_COD_GEO_FIXO_INDICADOR", "ED_COD_GEO_FIXO"),
  tipo_unidade = c("TIPO_UNIDADE_INDICADOR", "ALA001"),
  condicao_ocupacao_familiar = c("CONDICAO_OCUPACAO_FAMILIAR_INDICADOR", "ALA003"),
  tipo_alojamento_coletivo = c("TIPO_ALOJAMENTO_COLETIVO_INDICADOR", "ALA006")
)

recodificar_tipo_ponto_41 <- function(x) {
  y <- normalizar_categoria_41(x)
  dplyr::case_when(
    y %in% c("NOVO", "PONTO_NOVO", "NEW", "N") ~ "Ponto novo",
    y %in% c("EXISTENTE", "PONTO_EXISTENTE", "ANTIGO", "CARTOGRAFIA", "E") ~ "Ponto existente/cartografia",
    is.na(y) ~ "Não informado",
    TRUE ~ as.character(x)
  )
}

recodificar_tipo_estrutura_41 <- function(x) {
  y <- normalizar_categoria_41(x)
  dplyr::case_when(
    y %in% c("1") ~ "Estrutura simples",
    y %in% c("2") ~ "Estrutura múltipla",
    y %in% c("3") ~ "Ponto sem estrutura",
    is.na(y) ~ "Não informado",
    TRUE ~ paste0("Outro/valor original: ", as.character(x))
  )
}

recodificar_localidade_tipo_41 <- function(x) {
  y <- normalizar_categoria_41(x)
  dplyr::case_when(
    y %in% c("1") ~ "Nome da localidade",
    y %in% c("2") ~ "Outro nome da localidade",
    is.na(y) ~ "Não informado",
    TRUE ~ paste0("Outro/valor original: ", as.character(x))
  )
}

recodificar_tipo_edificio_41 <- function(x) {
  y <- normalizar_categoria_41(x)
  dplyr::case_when(
    y %in% c("1") ~ "Edifício principal",
    y %in% c("2") ~ "Edifício anexo",
    is.na(y) ~ "Não informado",
    TRUE ~ paste0("Outro/valor original: ", as.character(x))
  )
}

recodificar_caracterizacao_edificio_41 <- function(x) {
  y <- normalizar_categoria_41(x)
  dplyr::case_when(
    y %in% c("1", "01") ~ "Casa ordinária/comum",
    y %in% c("2", "02") ~ "Prédio",
    y %in% c("3", "03") ~ "Vivenda simples",
    y %in% c("4", "04") ~ "Vivenda duplex",
    y %in% c("5", "05") ~ "Casa geminada/casa em banda",
    y %in% c("6", "06") ~ "Casa tradicional (natucasudo)",
    y %in% c("7", "07") ~ "Habitação precária",
    y %in% c("8", "08") ~ "Cabana",
    y %in% c("9", "09") ~ "Alojamento numa quina/ponta",
    y %in% c("99") ~ "Outro",
    is.na(y) ~ "Não informado",
    TRUE ~ paste0("Outro/valor original: ", as.character(x))
  )
}

recodificar_estado_construcao_41 <- function(x) {
  y <- normalizar_categoria_41(x)
  dplyr::case_when(
    y %in% c("1") ~ "Edifício concluído",
    y %in% c("2") ~ "Em construção",
    y %in% c("3") ~ "Em ruínas",
    is.na(y) ~ "Não informado",
    TRUE ~ paste0("Outro/valor original: ", as.character(x))
  )
}

recodificar_tipo_unidade_alojamento_41 <- function(x) {
  y <- normalizar_categoria_41(x)
  dplyr::case_when(
    y %in% c("1") ~ "Habitação",
    y %in% c("2") ~ "Infraestrutura ordinária",
    y %in% c("3") ~ "Infraestrutura coletiva",
    is.na(y) ~ "Não informado",
    TRUE ~ paste0("Outro/valor original: ", as.character(x))
  )
}

recodificar_condicao_ocupacao_41 <- function(x) {
  y <- normalizar_categoria_41(x)
  dplyr::case_when(
    y %in% c("1") ~ "Ocupado",
    y %in% c("2") ~ "Não ocupado",
    is.na(y) ~ "Não informado",
    TRUE ~ paste0("Outro/valor original: ", as.character(x))
  )
}

# ============================================================
# 6. Preparar base de edifício e vínculo com alojamento
# ============================================================

base_edificio$COD_REGIAO_INDICADOR <- coalesce_colunas_41(base_edificio, candidatas_edificio$cod_regiao, "Não informado")
base_edificio$COD_SETOR_INDICADOR <- coalesce_colunas_41(base_edificio, candidatas_edificio$cod_setor, "Não informado")
base_edificio$COD_DR_INDICADOR <- coalesce_colunas_41(base_edificio, candidatas_edificio$cod_dr, "Não informado")
base_edificio$COD_LOC_INDICADOR <- coalesce_colunas_41(base_edificio, candidatas_edificio$cod_loc, "Não informado")
base_edificio$MEIO_INDICADOR <- coalesce_colunas_41(base_edificio, candidatas_edificio$meio, "Não informado")
base_edificio$TYPE_INDICADOR <- coalesce_colunas_41(base_edificio, candidatas_edificio$type)
base_edificio$ID_EDIFICIO_INDICADOR <- coalesce_colunas_41(base_edificio, candidatas_edificio$id_edificio)
base_edificio$ED_NUMESTRU_INDICADOR <- coalesce_colunas_41(base_edificio, candidatas_edificio$ed_numestru)
base_edificio$ED_COD_GEO_FIXO_INDICADOR <- coalesce_colunas_41(base_edificio, candidatas_edificio$ed_cod_geo_fixo)
base_edificio$ED_COD_GEO_FIXO_CARTOGRAFIA_INDICADOR <- coalesce_colunas_41(base_edificio, candidatas_edificio$ed_cod_geo_fixo_cartografia)
base_edificio$COD_ESTRUTURA_INDICADOR <- coalesce_colunas_41(base_edificio, candidatas_edificio$cod_estrutura)
base_edificio$COORD_X_INDICADOR <- como_numero_41(coalesce_colunas_41(base_edificio, candidatas_edificio$x_pt))
base_edificio$COORD_Y_INDICADOR <- como_numero_41(coalesce_colunas_41(base_edificio, candidatas_edificio$y_pt))
base_edificio$COORD_Z_INDICADOR <- como_numero_41(coalesce_colunas_41(base_edificio, candidatas_edificio$z_pt))
base_edificio$PRECISAO_PT_INDICADOR <- como_numero_41(coalesce_colunas_41(base_edificio, candidatas_edificio$precisao_pt))
base_edificio$NUMSAT_PT_INDICADOR <- como_numero_41(coalesce_colunas_41(base_edificio, candidatas_edificio$numsat_pt))
base_edificio$TIPO_PONTO_INDICADOR <- recodificar_tipo_ponto_41(coalesce_colunas_41(base_edificio, candidatas_edificio$tipo_ponto))
base_edificio$TIPO_ESTRUTURA_INDICADOR <- recodificar_tipo_estrutura_41(coalesce_colunas_41(base_edificio, candidatas_edificio$tipo_estrutura))
base_edificio$LOCALIDADE_TIPO_INDICADOR <- recodificar_localidade_tipo_41(coalesce_colunas_41(base_edificio, candidatas_edificio$localidade_tipo))
base_edificio$LOCALIDADE_NOME_INDICADOR <- padronizar_texto_41(coalesce_colunas_41(base_edificio, candidatas_edificio$localidade_nome))
base_edificio$LOCALIDADE_OUTRO_NOME_INDICADOR <- padronizar_texto_41(coalesce_colunas_41(base_edificio, candidatas_edificio$localidade_outro_nome))
base_edificio$TIPO_EDIFICIO_INDICADOR <- recodificar_tipo_edificio_41(coalesce_colunas_41(base_edificio, candidatas_edificio$tipo_edificio))
base_edificio$NOME_EDIFICIO_PRINCIPAL_INDICADOR <- padronizar_texto_41(coalesce_colunas_41(base_edificio, candidatas_edificio$nome_edificio_principal))
base_edificio$NOME_ESTRUTURA_ANEXO_INDICADOR <- padronizar_texto_41(coalesce_colunas_41(base_edificio, candidatas_edificio$nome_estrutura_anexo))
base_edificio$CARACTERIZACAO_EDIFICIO_INDICADOR <- recodificar_caracterizacao_edificio_41(coalesce_colunas_41(base_edificio, candidatas_edificio$caracterizacao_edificio))
base_edificio$CARACTERIZACAO_EDIFICIO_OUTRO_INDICADOR <- padronizar_texto_41(coalesce_colunas_41(base_edificio, candidatas_edificio$caracterizacao_edificio_outro))
base_edificio$ESTADO_CONSTRUCAO_INDICADOR <- recodificar_estado_construcao_41(coalesce_colunas_41(base_edificio, candidatas_edificio$estado_construcao))

base_edificio$FLAG_ID_EDIFICIO_INFORMADO <- !valor_vazio_41(base_edificio$ID_EDIFICIO_INDICADOR)
base_edificio$FLAG_COD_GEO_FIXO_INFORMADO <- !valor_vazio_41(base_edificio$ED_COD_GEO_FIXO_INDICADOR)
base_edificio$FLAG_COD_ESTRUTURA_INFORMADO <- !valor_vazio_41(base_edificio$COD_ESTRUTURA_INDICADOR)
base_edificio$FLAG_COORD_X_INFORMADA <- !is.na(base_edificio$COORD_X_INDICADOR)
base_edificio$FLAG_COORD_Y_INFORMADA <- !is.na(base_edificio$COORD_Y_INDICADOR)
base_edificio$FLAG_COORDENADAS_INFORMADAS <- base_edificio$FLAG_COORD_X_INFORMADA & base_edificio$FLAG_COORD_Y_INFORMADA
base_edificio$FLAG_COORDENADAS_INTERVALO_GB_PRELIMINAR <- base_edificio$FLAG_COORDENADAS_INFORMADAS &
  base_edificio$COORD_X_INDICADOR >= -18 & base_edificio$COORD_X_INDICADOR <= -12 &
  base_edificio$COORD_Y_INDICADOR >= 10 & base_edificio$COORD_Y_INDICADOR <= 13.5
base_edificio$FLAG_PRECISAO_INFORMADA <- !is.na(base_edificio$PRECISAO_PT_INDICADOR)
base_edificio$FLAG_PRECISAO_ATE_10M <- base_edificio$FLAG_PRECISAO_INFORMADA & base_edificio$PRECISAO_PT_INDICADOR <= 10
base_edificio$FLAG_PRECISAO_ATE_20M <- base_edificio$FLAG_PRECISAO_INFORMADA & base_edificio$PRECISAO_PT_INDICADOR <= 20
base_edificio$FLAG_NUMSAT_INFORMADO <- !is.na(base_edificio$NUMSAT_PT_INDICADOR)
base_edificio$FLAG_NUMSAT_4_MAIS <- base_edificio$FLAG_NUMSAT_INFORMADO & base_edificio$NUMSAT_PT_INDICADOR >= 4
base_edificio$FLAG_ESTRUTURA_SIMPLES <- base_edificio$TIPO_ESTRUTURA_INDICADOR == "Estrutura simples"
base_edificio$FLAG_ESTRUTURA_MULTIPLA <- base_edificio$TIPO_ESTRUTURA_INDICADOR == "Estrutura múltipla"
base_edificio$FLAG_PONTO_SEM_ESTRUTURA <- base_edificio$TIPO_ESTRUTURA_INDICADOR == "Ponto sem estrutura"
base_edificio$FLAG_EDIFICIO_PRINCIPAL <- base_edificio$TIPO_EDIFICIO_INDICADOR == "Edifício principal"
base_edificio$FLAG_EDIFICIO_ANEXO <- base_edificio$TIPO_EDIFICIO_INDICADOR == "Edifício anexo"
base_edificio$FLAG_EDIFICIO_CONCLUIDO <- base_edificio$ESTADO_CONSTRUCAO_INDICADOR == "Edifício concluído"
base_edificio$FLAG_EM_CONSTRUCAO <- base_edificio$ESTADO_CONSTRUCAO_INDICADOR == "Em construção"
base_edificio$FLAG_EM_RUINAS <- base_edificio$ESTADO_CONSTRUCAO_INDICADOR == "Em ruínas"
base_edificio$FLAG_CARACTERIZACAO_PRECARIA <- base_edificio$CARACTERIZACAO_EDIFICIO_INDICADOR %in% c("Habitação precária", "Cabana", "Alojamento numa quina/ponta")
base_edificio$FLAG_CARACTERIZACAO_OUTRO <- base_edificio$CARACTERIZACAO_EDIFICIO_INDICADOR == "Outro"
base_edificio$FLAG_OUTRO_SEM_ESPECIFICAR <- base_edificio$FLAG_CARACTERIZACAO_OUTRO & valor_vazio_41(base_edificio$CARACTERIZACAO_EDIFICIO_OUTRO_INDICADOR)
base_edificio$FLAG_ANEXO_SEM_NOME_ESTRUTURA <- base_edificio$FLAG_EDIFICIO_ANEXO & valor_vazio_41(base_edificio$NOME_ESTRUTURA_ANEXO_INDICADOR)

# Vínculo opcional com alojamentos pelo código GEO do edifício.
alojamentos_por_edificio <- data.frame()
if (!is.null(base_alojamento_vinculo)) {
  base_alojamento_vinculo$ED_COD_GEO_FIXO_INDICADOR <- coalesce_colunas_41(base_alojamento_vinculo, candidatas_alojamento_vinculo$ed_cod_geo_fixo)
  base_alojamento_vinculo$ID_ALOJAMENTO_INDICADOR <- coalesce_colunas_41(base_alojamento_vinculo, candidatas_alojamento_vinculo$id_alojamento)
  base_alojamento_vinculo$TIPO_UNIDADE_INDICADOR <- recodificar_tipo_unidade_alojamento_41(coalesce_colunas_41(base_alojamento_vinculo, candidatas_alojamento_vinculo$tipo_unidade))
  base_alojamento_vinculo$CONDICAO_OCUPACAO_FAMILIAR_INDICADOR <- recodificar_condicao_ocupacao_41(coalesce_colunas_41(base_alojamento_vinculo, candidatas_alojamento_vinculo$condicao_ocupacao_familiar))
  base_alojamento_vinculo$TIPO_ALOJAMENTO_COLETIVO_INDICADOR <- coalesce_colunas_41(base_alojamento_vinculo, candidatas_alojamento_vinculo$tipo_alojamento_coletivo)

  alojamentos_por_edificio <- base_alojamento_vinculo |>
    dplyr::filter(!valor_vazio_41(.data$ED_COD_GEO_FIXO_INDICADOR)) |>
    dplyr::group_by(.data$ED_COD_GEO_FIXO_INDICADOR) |>
    dplyr::summarise(
      alojamentos_vinculados = dplyr::n(),
      habitacoes_vinculadas = sum(.data$TIPO_UNIDADE_INDICADOR == "Habitação", na.rm = TRUE),
      habitacoes_ocupadas_vinculadas = sum(.data$TIPO_UNIDADE_INDICADOR == "Habitação" & .data$CONDICAO_OCUPACAO_FAMILIAR_INDICADOR == "Ocupado", na.rm = TRUE),
      coletivos_vinculados = sum(.data$TIPO_UNIDADE_INDICADOR == "Infraestrutura coletiva" | !valor_vazio_41(.data$TIPO_ALOJAMENTO_COLETIVO_INDICADOR), na.rm = TRUE),
      .groups = "drop"
    )

  base_edificio <- base_edificio |>
    dplyr::left_join(alojamentos_por_edificio, by = "ED_COD_GEO_FIXO_INDICADOR")
}

for (col in c("alojamentos_vinculados", "habitacoes_vinculadas", "habitacoes_ocupadas_vinculadas", "coletivos_vinculados")) {
  if (!col %in% names(base_edificio)) base_edificio[[col]] <- NA_real_
}

base_edificio$FLAG_ALOJAMENTO_VINCULADO <- !is.na(base_edificio$alojamentos_vinculados) & base_edificio$alojamentos_vinculados > 0
base_edificio$FLAG_SEM_ALOJAMENTO_VINCULADO <- !is.null(base_alojamento_vinculo) & !base_edificio$FLAG_ALOJAMENTO_VINCULADO
base_edificio$GRUPO_ALOJAMENTOS_VINCULADOS <- dplyr::case_when(
  is.null(base_alojamento_vinculo) ~ "Base de alojamento não disponível",
  is.na(base_edificio$alojamentos_vinculados) | base_edificio$alojamentos_vinculados == 0 ~ "0 alojamento",
  base_edificio$alojamentos_vinculados == 1 ~ "1 alojamento",
  base_edificio$alojamentos_vinculados >= 2 & base_edificio$alojamentos_vinculados <= 3 ~ "2-3 alojamentos",
  base_edificio$alojamentos_vinculados >= 4 & base_edificio$alojamentos_vinculados <= 9 ~ "4-9 alojamentos",
  base_edificio$alojamentos_vinculados >= 10 ~ "10 alojamentos ou mais",
  TRUE ~ "Não informado"
)

# ============================================================
# 7. Diagnóstico de variáveis detectadas
# ============================================================

variaveis_edificio_detectadas <- data.frame(
  bloco = names(candidatas_edificio),
  variaveis_encontradas = vapply(candidatas_edificio, function(v) {
    enc <- v[v %in% names(base_edificio)]
    if (length(enc) == 0) "Nenhuma" else paste(enc, collapse = "; ")
  }, character(1)),
  primeira_usada = vapply(candidatas_edificio, function(v) {
    enc <- v[v %in% names(base_edificio)]
    if (length(enc) == 0) NA_character_ else enc[1]
  }, character(1)),
  stringsAsFactors = FALSE
)

variaveis_alojamento_vinculo_detectadas <- if (!is.null(base_alojamento_vinculo)) {
  data.frame(
    bloco = names(candidatas_alojamento_vinculo),
    variaveis_encontradas = vapply(candidatas_alojamento_vinculo, function(v) {
      enc <- v[v %in% names(base_alojamento_vinculo)]
      if (length(enc) == 0) "Nenhuma" else paste(enc, collapse = "; ")
    }, character(1)),
    primeira_usada = vapply(candidatas_alojamento_vinculo, function(v) {
      enc <- v[v %in% names(base_alojamento_vinculo)]
      if (length(enc) == 0) NA_character_ else enc[1]
    }, character(1)),
    stringsAsFactors = FALSE
  )
} else {
  data.frame(bloco = character(), variaveis_encontradas = character(), primeira_usada = character(), stringsAsFactors = FALSE)
}

# ============================================================
# 8. Funções de cálculo dos indicadores de edifício
# ============================================================

calcular_metricas_edificio <- function(df, grupo_cols = NULL, nivel = "País") {
  grupo_cols <- if (is.null(grupo_cols)) character() else grupo_cols[grupo_cols %in% names(df)]

  resumir <- function(data) {
    data |>
      dplyr::summarise(
        edificios = dplyr::n(),
        edificios_com_id = sum(.data$FLAG_ID_EDIFICIO_INFORMADO, na.rm = TRUE),
        edificios_com_cod_geo_fixo = sum(.data$FLAG_COD_GEO_FIXO_INFORMADO, na.rm = TRUE),
        edificios_com_cod_estrutura = sum(.data$FLAG_COD_ESTRUTURA_INFORMADO, na.rm = TRUE),
        edificios_com_coordenadas = sum(.data$FLAG_COORDENADAS_INFORMADAS, na.rm = TRUE),
        edificios_com_coordenadas_intervalo_gb = sum(.data$FLAG_COORDENADAS_INTERVALO_GB_PRELIMINAR, na.rm = TRUE),
        edificios_com_precisao_informada = sum(.data$FLAG_PRECISAO_INFORMADA, na.rm = TRUE),
        edificios_com_precisao_ate_10m = sum(.data$FLAG_PRECISAO_ATE_10M, na.rm = TRUE),
        edificios_com_precisao_ate_20m = sum(.data$FLAG_PRECISAO_ATE_20M, na.rm = TRUE),
        precisao_media = mean(.data$PRECISAO_PT_INDICADOR[.data$FLAG_PRECISAO_INFORMADA], na.rm = TRUE),
        precisao_mediana = stats::median(.data$PRECISAO_PT_INDICADOR[.data$FLAG_PRECISAO_INFORMADA], na.rm = TRUE),
        edificios_com_numsat_informado = sum(.data$FLAG_NUMSAT_INFORMADO, na.rm = TRUE),
        edificios_com_numsat_4_mais = sum(.data$FLAG_NUMSAT_4_MAIS, na.rm = TRUE),
        numsat_medio = mean(.data$NUMSAT_PT_INDICADOR[.data$FLAG_NUMSAT_INFORMADO], na.rm = TRUE),
        estruturas_simples = sum(.data$FLAG_ESTRUTURA_SIMPLES, na.rm = TRUE),
        estruturas_multiplas = sum(.data$FLAG_ESTRUTURA_MULTIPLA, na.rm = TRUE),
        pontos_sem_estrutura = sum(.data$FLAG_PONTO_SEM_ESTRUTURA, na.rm = TRUE),
        edificios_principais = sum(.data$FLAG_EDIFICIO_PRINCIPAL, na.rm = TRUE),
        edificios_anexos = sum(.data$FLAG_EDIFICIO_ANEXO, na.rm = TRUE),
        edificios_concluidos = sum(.data$FLAG_EDIFICIO_CONCLUIDO, na.rm = TRUE),
        edificios_em_construcao = sum(.data$FLAG_EM_CONSTRUCAO, na.rm = TRUE),
        edificios_em_ruinas = sum(.data$FLAG_EM_RUINAS, na.rm = TRUE),
        edificios_caracterizacao_precaria = sum(.data$FLAG_CARACTERIZACAO_PRECARIA, na.rm = TRUE),
        edificios_outro_sem_especificar = sum(.data$FLAG_OUTRO_SEM_ESPECIFICAR, na.rm = TRUE),
        anexos_sem_nome_estrutura = sum(.data$FLAG_ANEXO_SEM_NOME_ESTRUTURA, na.rm = TRUE),
        edificios_com_alojamento_vinculado = sum(.data$FLAG_ALOJAMENTO_VINCULADO, na.rm = TRUE),
        edificios_sem_alojamento_vinculado = sum(.data$FLAG_SEM_ALOJAMENTO_VINCULADO, na.rm = TRUE),
        alojamentos_vinculados_total = sum(.data$alojamentos_vinculados, na.rm = TRUE),
        habitacoes_vinculadas_total = sum(.data$habitacoes_vinculadas, na.rm = TRUE),
        coletivos_vinculados_total = sum(.data$coletivos_vinculados, na.rm = TRUE),
        media_alojamentos_por_edificio_com_vinculo = mean(.data$alojamentos_vinculados[.data$FLAG_ALOJAMENTO_VINCULADO], na.rm = TRUE),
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

  out |>
    dplyr::mutate(
      prop_edificios_com_id = safe_div(.data$edificios_com_id, .data$edificios, 100),
      prop_edificios_com_cod_geo_fixo = safe_div(.data$edificios_com_cod_geo_fixo, .data$edificios, 100),
      prop_edificios_com_cod_estrutura = safe_div(.data$edificios_com_cod_estrutura, .data$edificios, 100),
      prop_edificios_com_coordenadas = safe_div(.data$edificios_com_coordenadas, .data$edificios, 100),
      prop_coordenadas_intervalo_gb = safe_div(.data$edificios_com_coordenadas_intervalo_gb, .data$edificios_com_coordenadas, 100),
      prop_precisao_ate_10m = safe_div(.data$edificios_com_precisao_ate_10m, .data$edificios_com_precisao_informada, 100),
      prop_precisao_ate_20m = safe_div(.data$edificios_com_precisao_ate_20m, .data$edificios_com_precisao_informada, 100),
      prop_numsat_4_mais = safe_div(.data$edificios_com_numsat_4_mais, .data$edificios_com_numsat_informado, 100),
      prop_estrutura_multipla = safe_div(.data$estruturas_multiplas, .data$edificios, 100),
      prop_ponto_sem_estrutura = safe_div(.data$pontos_sem_estrutura, .data$edificios, 100),
      prop_edificios_anexos = safe_div(.data$edificios_anexos, .data$edificios, 100),
      prop_edificios_concluidos = safe_div(.data$edificios_concluidos, .data$edificios, 100),
      prop_edificios_em_construcao = safe_div(.data$edificios_em_construcao, .data$edificios, 100),
      prop_edificios_em_ruinas = safe_div(.data$edificios_em_ruinas, .data$edificios, 100),
      prop_caracterizacao_precaria = safe_div(.data$edificios_caracterizacao_precaria, .data$edificios, 100),
      prop_edificios_com_alojamento_vinculado = safe_div(.data$edificios_com_alojamento_vinculado, .data$edificios, 100),
      prop_edificios_sem_alojamento_vinculado = safe_div(.data$edificios_sem_alojamento_vinculado, .data$edificios, 100),
      tipo_resultado = "Preliminar - não oficial"
    ) |>
    corrigir_inf_nan_41()
}

calcular_distribuicao_edificio <- function(df, grupo_cols = NULL, var, nivel, filtro_logico = NULL, top_n = Inf) {
  if (!var %in% names(df)) return(data.frame())

  df_res <- df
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

# ============================================================
# 9. Calcular produtos
# ============================================================

indicadores_edificio_pais <- calcular_metricas_edificio(base_edificio, NULL, "País")
indicadores_edificio_regiao <- calcular_metricas_edificio(base_edificio, c("COD_REGIAO_INDICADOR"), "Região")
indicadores_edificio_setor <- calcular_metricas_edificio(base_edificio, c("COD_REGIAO_INDICADOR", "COD_SETOR_INDICADOR"), "Setor")
indicadores_edificio_dr <- calcular_metricas_edificio(base_edificio, c("COD_REGIAO_INDICADOR", "COD_SETOR_INDICADOR", "COD_DR_INDICADOR"), "DR")
indicadores_edificio_meio <- calcular_metricas_edificio(base_edificio, c("MEIO_INDICADOR"), "Meio urbano/rural")
indicadores_edificio_regiao_meio <- calcular_metricas_edificio(base_edificio, c("COD_REGIAO_INDICADOR", "MEIO_INDICADOR"), "Região x meio")

indicadores_edificio_consolidados <- dplyr::bind_rows(
  indicadores_edificio_pais,
  indicadores_edificio_regiao,
  indicadores_edificio_setor,
  indicadores_edificio_dr,
  indicadores_edificio_meio,
  indicadores_edificio_regiao_meio
)

dist_tipo_estrutura <- calcular_distribuicao_edificio(base_edificio, NULL, "TIPO_ESTRUTURA_INDICADOR", "País")
dist_tipo_ponto <- calcular_distribuicao_edificio(base_edificio, NULL, "TIPO_PONTO_INDICADOR", "País")
dist_localidade_tipo <- calcular_distribuicao_edificio(base_edificio, NULL, "LOCALIDADE_TIPO_INDICADOR", "País")
dist_tipo_edificio <- calcular_distribuicao_edificio(base_edificio, NULL, "TIPO_EDIFICIO_INDICADOR", "País")
dist_caracterizacao_edificio <- calcular_distribuicao_edificio(base_edificio, NULL, "CARACTERIZACAO_EDIFICIO_INDICADOR", "País")
dist_estado_construcao <- calcular_distribuicao_edificio(base_edificio, NULL, "ESTADO_CONSTRUCAO_INDICADOR", "País")
dist_alojamentos_vinculados <- calcular_distribuicao_edificio(base_edificio, NULL, "GRUPO_ALOJAMENTOS_VINCULADOS", "País")
dist_caracterizacao_regiao <- calcular_distribuicao_edificio(base_edificio, c("COD_REGIAO_INDICADOR"), "CARACTERIZACAO_EDIFICIO_INDICADOR", "Região")
dist_estado_regiao <- calcular_distribuicao_edificio(base_edificio, c("COD_REGIAO_INDICADOR"), "ESTADO_CONSTRUCAO_INDICADOR", "Região")

top_outros_caracterizacao <- calcular_distribuicao_edificio(
  base_edificio,
  NULL,
  "CARACTERIZACAO_EDIFICIO_OUTRO_INDICADOR",
  "Caracterização outro - país",
  function(d) d$FLAG_CARACTERIZACAO_OUTRO,
  top_n = 100
)

top_localidades_outro_nome <- calcular_distribuicao_edificio(
  base_edificio,
  NULL,
  "LOCALIDADE_OUTRO_NOME_INDICADOR",
  "Outro nome de localidade - país",
  function(d) d$LOCALIDADE_TIPO_INDICADOR == "Outro nome da localidade",
  top_n = 100
)

anomalias_edificio <- base_edificio |>
  dplyr::filter(
    !.data$FLAG_ID_EDIFICIO_INFORMADO |
      !.data$FLAG_COORDENADAS_INFORMADAS |
      (.data$FLAG_COORDENADAS_INFORMADAS & !.data$FLAG_COORDENADAS_INTERVALO_GB_PRELIMINAR) |
      .data$FLAG_OUTRO_SEM_ESPECIFICAR |
      .data$FLAG_ANEXO_SEM_NOME_ESTRUTURA |
      .data$FLAG_PONTO_SEM_ESTRUTURA |
      .data$FLAG_SEM_ALOJAMENTO_VINCULADO
  ) |>
  dplyr::select(
    dplyr::any_of(c(
      "COD_REGIAO_INDICADOR", "COD_SETOR_INDICADOR", "COD_DR_INDICADOR", "COD_LOC_INDICADOR",
      "ID_EDIFICIO_INDICADOR", "ED_COD_GEO_FIXO_INDICADOR", "COD_ESTRUTURA_INDICADOR",
      "COORD_X_INDICADOR", "COORD_Y_INDICADOR", "PRECISAO_PT_INDICADOR", "NUMSAT_PT_INDICADOR",
      "TIPO_PONTO_INDICADOR", "TIPO_ESTRUTURA_INDICADOR", "TIPO_EDIFICIO_INDICADOR",
      "CARACTERIZACAO_EDIFICIO_INDICADOR", "CARACTERIZACAO_EDIFICIO_OUTRO_INDICADOR", "ESTADO_CONSTRUCAO_INDICADOR",
      "alojamentos_vinculados", "habitacoes_vinculadas", "coletivos_vinculados"
    ))
  )

diagnostico_base_edificio <- data.frame(
  indicador = c(
    "Registros na base de edifício",
    "Edifícios com id informado",
    "Edifícios com código GEO fixo informado",
    "Edifícios com código de estrutura informado",
    "Edifícios com coordenadas X/Y informadas",
    "Edifícios com coordenadas dentro de intervalo preliminar da Guiné-Bissau",
    "Edifícios com precisão informada",
    "Edifícios com precisão até 10m",
    "Edifícios com precisão até 20m",
    "Edifícios com número de satélites informado",
    "Edifícios com 4 ou mais satélites",
    "Estruturas simples",
    "Estruturas múltiplas",
    "Pontos sem estrutura",
    "Edifícios principais",
    "Edifícios anexos",
    "Edifícios concluídos",
    "Edifícios em construção",
    "Edifícios em ruínas",
    "Edifícios com caracterização precária",
    "Edifícios com caracterização outro sem especificar",
    "Edifícios anexos sem nome da estrutura",
    "Base de alojamento disponível para vínculo",
    "Edifícios com alojamento vinculado",
    "Registros em lista de anomalias"
  ),
  valor = c(
    nrow(base_edificio),
    sum(base_edificio$FLAG_ID_EDIFICIO_INFORMADO, na.rm = TRUE),
    sum(base_edificio$FLAG_COD_GEO_FIXO_INFORMADO, na.rm = TRUE),
    sum(base_edificio$FLAG_COD_ESTRUTURA_INFORMADO, na.rm = TRUE),
    sum(base_edificio$FLAG_COORDENADAS_INFORMADAS, na.rm = TRUE),
    sum(base_edificio$FLAG_COORDENADAS_INTERVALO_GB_PRELIMINAR, na.rm = TRUE),
    sum(base_edificio$FLAG_PRECISAO_INFORMADA, na.rm = TRUE),
    sum(base_edificio$FLAG_PRECISAO_ATE_10M, na.rm = TRUE),
    sum(base_edificio$FLAG_PRECISAO_ATE_20M, na.rm = TRUE),
    sum(base_edificio$FLAG_NUMSAT_INFORMADO, na.rm = TRUE),
    sum(base_edificio$FLAG_NUMSAT_4_MAIS, na.rm = TRUE),
    sum(base_edificio$FLAG_ESTRUTURA_SIMPLES, na.rm = TRUE),
    sum(base_edificio$FLAG_ESTRUTURA_MULTIPLA, na.rm = TRUE),
    sum(base_edificio$FLAG_PONTO_SEM_ESTRUTURA, na.rm = TRUE),
    sum(base_edificio$FLAG_EDIFICIO_PRINCIPAL, na.rm = TRUE),
    sum(base_edificio$FLAG_EDIFICIO_ANEXO, na.rm = TRUE),
    sum(base_edificio$FLAG_EDIFICIO_CONCLUIDO, na.rm = TRUE),
    sum(base_edificio$FLAG_EM_CONSTRUCAO, na.rm = TRUE),
    sum(base_edificio$FLAG_EM_RUINAS, na.rm = TRUE),
    sum(base_edificio$FLAG_CARACTERIZACAO_PRECARIA, na.rm = TRUE),
    sum(base_edificio$FLAG_OUTRO_SEM_ESPECIFICAR, na.rm = TRUE),
    sum(base_edificio$FLAG_ANEXO_SEM_NOME_ESTRUTURA, na.rm = TRUE),
    ifelse(is.null(base_alojamento_vinculo), 0, 1),
    sum(base_edificio$FLAG_ALOJAMENTO_VINCULADO, na.rm = TRUE),
    nrow(anomalias_edificio)
  ),
  stringsAsFactors = FALSE
) |>
  dplyr::mutate(
    percentual_sobre_base = safe_div(.data$valor, nrow(base_edificio), 100),
    tipo_resultado = "Diagnóstico preliminar"
  ) |>
  corrigir_inf_nan_41()

# ============================================================
# 10. Salvar produtos
# ============================================================

pasta_ind_edificio <- if (exists("pastas_indicadores", inherits = TRUE) && "indicadores_edificio" %in% names(pastas_indicadores)) {
  criar_pasta(pastas_indicadores$indicadores_edificio)
} else {
  criar_pasta(file.path(pasta_raiz, "output_indicadores_preliminares_rgph4", "indicadores_edificio"))
}

pasta_graficos <- criar_pasta(pastas_indicadores$graficos)

produtos_edificio <- list(
  base_edificio = base_edificio,
  alojamentos_por_edificio = alojamentos_por_edificio,
  variaveis_edificio_detectadas = variaveis_edificio_detectadas,
  variaveis_alojamento_vinculo_detectadas = variaveis_alojamento_vinculo_detectadas,
  diagnostico_base_edificio = diagnostico_base_edificio,
  indicadores_edificio_pais = indicadores_edificio_pais,
  indicadores_edificio_regiao = indicadores_edificio_regiao,
  indicadores_edificio_setor = indicadores_edificio_setor,
  indicadores_edificio_dr = indicadores_edificio_dr,
  indicadores_edificio_meio = indicadores_edificio_meio,
  indicadores_edificio_regiao_meio = indicadores_edificio_regiao_meio,
  indicadores_edificio_consolidados = indicadores_edificio_consolidados,
  dist_tipo_estrutura = dist_tipo_estrutura,
  dist_tipo_ponto = dist_tipo_ponto,
  dist_localidade_tipo = dist_localidade_tipo,
  dist_tipo_edificio = dist_tipo_edificio,
  dist_caracterizacao_edificio = dist_caracterizacao_edificio,
  dist_estado_construcao = dist_estado_construcao,
  dist_alojamentos_vinculados = dist_alojamentos_vinculados,
  dist_caracterizacao_regiao = dist_caracterizacao_regiao,
  dist_estado_regiao = dist_estado_regiao,
  top_outros_caracterizacao = top_outros_caracterizacao,
  top_localidades_outro_nome = top_localidades_outro_nome,
  anomalias_edificio = anomalias_edificio
)

arquivo_produtos_41_rds <- file.path(pasta_ind_edificio, paste0("produtos_indicadores_edificio_", id_execucao_indicadores, ".rds"))
arquivo_produtos_41_atual_rds <- file.path(pasta_ind_edificio, "produtos_indicadores_edificio_atual.rds")
arquivo_base_41_rds <- file.path(pasta_ind_edificio, paste0("base_edificio_", id_execucao_indicadores, ".rds"))
arquivo_base_41_atual_rds <- file.path(pasta_ind_edificio, "base_edificio_atual.rds")

salvar_rds_seguro(produtos_edificio, arquivo_produtos_41_rds)
salvar_rds_seguro(produtos_edificio, arquivo_produtos_41_atual_rds)
salvar_rds_seguro(base_edificio, arquivo_base_41_rds)
salvar_rds_seguro(base_edificio, arquivo_base_41_atual_rds)

tabelas_csv <- list(
  variaveis_edificio_detectadas = variaveis_edificio_detectadas,
  variaveis_alojamento_vinculo_detectadas = variaveis_alojamento_vinculo_detectadas,
  diagnostico_base_edificio = diagnostico_base_edificio,
  indicadores_edificio_pais = indicadores_edificio_pais,
  indicadores_edificio_regiao = indicadores_edificio_regiao,
  indicadores_edificio_setor = indicadores_edificio_setor,
  indicadores_edificio_dr = indicadores_edificio_dr,
  indicadores_edificio_meio = indicadores_edificio_meio,
  indicadores_edificio_regiao_meio = indicadores_edificio_regiao_meio,
  indicadores_edificio_consolidados = indicadores_edificio_consolidados,
  dist_tipo_estrutura = dist_tipo_estrutura,
  dist_tipo_ponto = dist_tipo_ponto,
  dist_localidade_tipo = dist_localidade_tipo,
  dist_tipo_edificio = dist_tipo_edificio,
  dist_caracterizacao_edificio = dist_caracterizacao_edificio,
  dist_estado_construcao = dist_estado_construcao,
  dist_alojamentos_vinculados = dist_alojamentos_vinculados,
  dist_caracterizacao_regiao = dist_caracterizacao_regiao,
  dist_estado_regiao = dist_estado_regiao,
  top_outros_caracterizacao = top_outros_caracterizacao,
  top_localidades_outro_nome = top_localidades_outro_nome,
  alojamentos_por_edificio = alojamentos_por_edificio,
  anomalias_edificio = anomalias_edificio
)

arquivos_csv_gerados <- list()
for (nm in names(tabelas_csv)) {
  arq <- file.path(pasta_ind_edificio, paste0(nm, "_", id_execucao_indicadores, ".csv"))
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
  grafico_edificios_regiao <- file.path(pasta_graficos, paste0("grafico_edificios_regiao_", id_execucao_indicadores, ".png"))
  tryCatch({
    dados <- indicadores_edificio_regiao |>
      dplyr::filter(!is.na(.data$edificios)) |>
      dplyr::mutate(COD_REGIAO_PLOT = stats::reorder(as.character(.data$COD_REGIAO_INDICADOR), .data$edificios))

    if (nrow(dados) > 0) {
      p <- ggplot2::ggplot(dados, ggplot2::aes(x = .data$COD_REGIAO_PLOT, y = .data$edificios)) +
        ggplot2::geom_col() +
        ggplot2::coord_flip() +
        ggplot2::labs(title = "Edifícios por região - preliminar", x = "Região", y = "Edifícios") +
        ggplot2::theme_minimal()
      ggplot2::ggsave(grafico_edificios_regiao, p, width = 9, height = 5, dpi = 120)
      arquivos_graficos <- dplyr::bind_rows(arquivos_graficos, registrar_grafico("Edifícios por região", grafico_edificios_regiao, "gerado"))
    } else {
      arquivos_graficos <- dplyr::bind_rows(arquivos_graficos, registrar_grafico("Edifícios por região", grafico_edificios_regiao, "não gerado: tabela vazia"))
    }
  }, error = function(e) {
    arquivos_graficos <<- dplyr::bind_rows(arquivos_graficos, registrar_grafico("Edifícios por região", grafico_edificios_regiao, paste("erro:", conditionMessage(e))))
  })

  grafico_caracterizacao <- file.path(pasta_graficos, paste0("grafico_caracterizacao_edificio_", id_execucao_indicadores, ".png"))
  tryCatch({
    dados <- dist_caracterizacao_edificio |>
      dplyr::filter(!is.na(.data$CATEGORIA), .data$CATEGORIA != "Não informado") |>
      dplyr::mutate(CATEGORIA_PLOT = stats::reorder(as.character(.data$CATEGORIA), .data$frequencia))

    if (nrow(dados) > 0) {
      p <- ggplot2::ggplot(dados, ggplot2::aes(x = .data$CATEGORIA_PLOT, y = .data$frequencia)) +
        ggplot2::geom_col() +
        ggplot2::coord_flip() +
        ggplot2::labs(title = "Caracterização do edifício - preliminar", x = NULL, y = "Edifícios") +
        ggplot2::theme_minimal()
      ggplot2::ggsave(grafico_caracterizacao, p, width = 9, height = 6, dpi = 120)
      arquivos_graficos <- dplyr::bind_rows(arquivos_graficos, registrar_grafico("Caracterização do edifício", grafico_caracterizacao, "gerado"))
    } else {
      arquivos_graficos <- dplyr::bind_rows(arquivos_graficos, registrar_grafico("Caracterização do edifício", grafico_caracterizacao, "não gerado: tabela vazia"))
    }
  }, error = function(e) {
    arquivos_graficos <<- dplyr::bind_rows(arquivos_graficos, registrar_grafico("Caracterização do edifício", grafico_caracterizacao, paste("erro:", conditionMessage(e))))
  })

  grafico_estado <- file.path(pasta_graficos, paste0("grafico_estado_construcao_edificio_", id_execucao_indicadores, ".png"))
  tryCatch({
    dados <- dist_estado_construcao |>
      dplyr::filter(!is.na(.data$CATEGORIA), .data$CATEGORIA != "Não informado") |>
      dplyr::mutate(CATEGORIA_PLOT = stats::reorder(as.character(.data$CATEGORIA), .data$frequencia))

    if (nrow(dados) > 0) {
      p <- ggplot2::ggplot(dados, ggplot2::aes(x = .data$CATEGORIA_PLOT, y = .data$frequencia)) +
        ggplot2::geom_col() +
        ggplot2::coord_flip() +
        ggplot2::labs(title = "Estado de construção do edifício - preliminar", x = NULL, y = "Edifícios") +
        ggplot2::theme_minimal()
      ggplot2::ggsave(grafico_estado, p, width = 9, height = 5, dpi = 120)
      arquivos_graficos <- dplyr::bind_rows(arquivos_graficos, registrar_grafico("Estado de construção", grafico_estado, "gerado"))
    } else {
      arquivos_graficos <- dplyr::bind_rows(arquivos_graficos, registrar_grafico("Estado de construção", grafico_estado, "não gerado: tabela vazia"))
    }
  }, error = function(e) {
    arquivos_graficos <<- dplyr::bind_rows(arquivos_graficos, registrar_grafico("Estado de construção", grafico_estado, paste("erro:", conditionMessage(e))))
  })

  grafico_precisao_regiao <- file.path(pasta_graficos, paste0("grafico_precisao_ate20m_regiao_", id_execucao_indicadores, ".png"))
  tryCatch({
    dados <- indicadores_edificio_regiao |>
      dplyr::filter(!is.na(.data$prop_precisao_ate_20m)) |>
      dplyr::mutate(COD_REGIAO_PLOT = stats::reorder(as.character(.data$COD_REGIAO_INDICADOR), .data$prop_precisao_ate_20m))

    if (nrow(dados) > 0) {
      p <- ggplot2::ggplot(dados, ggplot2::aes(x = .data$COD_REGIAO_PLOT, y = .data$prop_precisao_ate_20m)) +
        ggplot2::geom_col() +
        ggplot2::coord_flip() +
        ggplot2::labs(title = "Edifícios com precisão horizontal até 20m por região - preliminar", x = "Região", y = "Percentual (%)") +
        ggplot2::theme_minimal()
      ggplot2::ggsave(grafico_precisao_regiao, p, width = 9, height = 5, dpi = 120)
      arquivos_graficos <- dplyr::bind_rows(arquivos_graficos, registrar_grafico("Precisão até 20m por região", grafico_precisao_regiao, "gerado"))
    } else {
      arquivos_graficos <- dplyr::bind_rows(arquivos_graficos, registrar_grafico("Precisão até 20m por região", grafico_precisao_regiao, "não gerado: tabela vazia ou precisão ausente"))
    }
  }, error = function(e) {
    arquivos_graficos <<- dplyr::bind_rows(arquivos_graficos, registrar_grafico("Precisão até 20m por região", grafico_precisao_regiao, paste("erro:", conditionMessage(e))))
  })
} else {
  arquivos_graficos <- data.frame(
    grafico = c("Edifícios por região", "Caracterização do edifício", "Estado de construção", "Precisão até 20m por região"),
    arquivo = NA_character_,
    status = "não gerado: pacote ggplot2 ausente",
    stringsAsFactors = FALSE
  )
}

salvar_csv_seguro(
  arquivos_graficos,
  file.path(pasta_ind_edificio, paste0("graficos_indicadores_edificio_", id_execucao_indicadores, ".csv"))
)

# ============================================================
# 12. Relatório HTML
# ============================================================

formatar_indicadores_chave_41 <- function(df_pais) {
  campos <- c(
    "edificios",
    "edificios_com_id",
    "prop_edificios_com_id",
    "edificios_com_cod_geo_fixo",
    "prop_edificios_com_cod_geo_fixo",
    "edificios_com_coordenadas",
    "prop_edificios_com_coordenadas",
    "prop_coordenadas_intervalo_gb",
    "precisao_media",
    "prop_precisao_ate_20m",
    "numsat_medio",
    "prop_numsat_4_mais",
    "estruturas_multiplas",
    "pontos_sem_estrutura",
    "edificios_anexos",
    "edificios_concluidos",
    "edificios_em_construcao",
    "edificios_em_ruinas",
    "edificios_caracterizacao_precaria",
    "edificios_com_alojamento_vinculado",
    "prop_edificios_com_alojamento_vinculado"
  )

  rotulos <- c(
    "Edifícios",
    "Edifícios com id informado",
    "Edifícios com id informado (%)",
    "Edifícios com código GEO fixo informado",
    "Edifícios com código GEO fixo informado (%)",
    "Edifícios com coordenadas X/Y informadas",
    "Edifícios com coordenadas X/Y informadas (%)",
    "Coordenadas dentro de intervalo preliminar da Guiné-Bissau (%)",
    "Precisão horizontal média",
    "Edifícios com precisão até 20m (%)",
    "Número médio de satélites",
    "Edifícios com 4 ou mais satélites (%)",
    "Estruturas múltiplas",
    "Pontos sem estrutura",
    "Edifícios anexos",
    "Edifícios concluídos",
    "Edifícios em construção",
    "Edifícios em ruínas",
    "Edifícios com caracterização precária",
    "Edifícios com alojamento vinculado",
    "Edifícios com alojamento vinculado (%)"
  )

  valores <- vapply(campos, function(campo) {
    if (campo %in% names(df_pais)) as.numeric(df_pais[[campo]][1]) else NA_real_
  }, numeric(1))

  data.frame(indicador = rotulos, valor = round(valores, 3), stringsAsFactors = FALSE)
}

indicadores_chave_41 <- formatar_indicadores_chave_41(indicadores_edificio_pais)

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

corpo_relatorio_41 <- paste0(
  "<h1>RGPH4 - Indicadores preliminares de edifício</h1>",
  "<p><strong>ID da execução:</strong> <span class='mono'>", esc_html(id_execucao_indicadores), "</span></p>",
  "<p><strong>Data/hora:</strong> ", esc_html(format(Sys.time(), "%Y-%m-%d %H:%M:%S")), "</p>",
  "<div class='nota'><strong>Aviso metodológico:</strong> Indicadores preliminares, internos e não oficiais. A validação de coordenadas usa intervalo geográfico amplo e preliminar para a Guiné-Bissau. O vínculo com alojamentos depende da presença da base de alojamento no produto do script 32.</div>",
  "<h2>1. Indicadores-chave - país</h2>", criar_tabela_html(indicadores_chave_41),
  "<h2>2. Diagnóstico da base de edifício</h2>", criar_tabela_html(diagnostico_base_edificio),
  "<h2>3. Variáveis de edifício detectadas</h2>", criar_tabela_html(variaveis_edificio_detectadas),
  "<h2>4. Variáveis de alojamento usadas para vínculo</h2>", criar_tabela_html(variaveis_alojamento_vinculo_detectadas),
  "<h2>5. Indicadores por região</h2>", criar_tabela_html(indicadores_edificio_regiao),
  "<h2>6. Indicadores por meio urbano/rural</h2>", criar_tabela_html(indicadores_edificio_meio),
  "<h2>7. Tipo de estrutura, ponto e edifício</h2>", criar_tabela_html(dplyr::bind_rows(dist_tipo_estrutura, dist_tipo_ponto, dist_tipo_edificio)),
  "<h2>8. Caracterização e estado de construção</h2>", criar_tabela_html(dplyr::bind_rows(dist_caracterizacao_edificio, dist_estado_construcao)),
  "<h2>9. Vínculo edifício-alojamento</h2>", criar_tabela_html(dist_alojamentos_vinculados),
  "<h2>10. Caracterização do edifício por região</h2>", criar_tabela_html(dist_caracterizacao_regiao),
  "<h2>11. Lista preliminar de outros tipos de edifício especificados</h2>", criar_tabela_html(top_outros_caracterizacao),
  "<h2>12. Lista preliminar de anomalias</h2>", criar_tabela_html(utils::head(anomalias_edificio, 200)),
  "<h2>13. Gráficos exploratórios</h2>", html_graficos,
  "<h2>14. Arquivos gerados</h2>", criar_tabela_html(dplyr::bind_rows(
    data.frame(produto = "produtos_indicadores_edificio_rds", tipo = "rds", arquivo = arquivo_produtos_41_rds, linhas = NA_integer_, colunas = NA_integer_, stringsAsFactors = FALSE),
    arquivos_csv_gerados,
    data.frame(produto = arquivos_graficos$grafico, tipo = "png", arquivo = arquivos_graficos$arquivo, linhas = NA_integer_, colunas = NA_integer_, stringsAsFactors = FALSE)
  )),
  "<div class='rodape'>Relatório gerado automaticamente pelo script 41_calcular_indicadores_edificio.R.</div>"
)

arquivo_relatorio_41 <- file.path(pasta_ind_edificio, paste0("relatorio_indicadores_edificio_", id_execucao_indicadores, ".html"))
gerar_html_simples("RGPH4 - Indicadores preliminares de edifício", corpo_relatorio_41, arquivo_relatorio_41)

arquivo_relatorio_41_relatorios <- file.path(pastas_indicadores$relatorios, paste0("relatorio_indicadores_edificio_", id_execucao_indicadores, ".html"))
gerar_html_simples("RGPH4 - Indicadores preliminares de edifício", corpo_relatorio_41, arquivo_relatorio_41_relatorios)

# ============================================================
# 13. Resumo final
# ============================================================

fim_script_41 <- Sys.time()
duracao_script_41 <- difftime(fim_script_41, inicio_script_41, units = "secs")

resumo_execucao_script_41 <- data.frame(
  id_execucao_indicadores = id_execucao_indicadores,
  script = "41_calcular_indicadores_edificio.R",
  inicio = format(inicio_script_41, "%Y-%m-%d %H:%M:%S"),
  fim = format(fim_script_41, "%Y-%m-%d %H:%M:%S"),
  duracao_segundos = as.numeric(duracao_script_41),
  registros_edificio = nrow(base_edificio),
  edificios = indicadores_edificio_pais$edificios[1],
  edificios_com_coordenadas = indicadores_edificio_pais$edificios_com_coordenadas[1],
  prop_edificios_com_coordenadas = indicadores_edificio_pais$prop_edificios_com_coordenadas[1],
  prop_precisao_ate_20m = indicadores_edificio_pais$prop_precisao_ate_20m[1],
  edificios_concluidos = indicadores_edificio_pais$edificios_concluidos[1],
  edificios_em_construcao = indicadores_edificio_pais$edificios_em_construcao[1],
  edificios_em_ruinas = indicadores_edificio_pais$edificios_em_ruinas[1],
  edificios_com_alojamento_vinculado = indicadores_edificio_pais$edificios_com_alojamento_vinculado[1],
  arquivo_produtos_rds = arquivo_produtos_41_rds,
  relatorio_html = arquivo_relatorio_41,
  stringsAsFactors = FALSE
)

salvar_csv_seguro(resumo_execucao_script_41, file.path(pasta_ind_edificio, paste0("resumo_execucao_script_41_", id_execucao_indicadores, ".csv")))
salvar_rds_seguro(resumo_execucao_script_41, file.path(pasta_ind_edificio, paste0("resumo_execucao_script_41_", id_execucao_indicadores, ".rds")))

cat("\nIndicadores preliminares de edifício calculados.\n")
cat("Registros na base de edifício:", nrow(base_edificio), "\n")
cat("Edifícios:", indicadores_edificio_pais$edificios[1], "\n")
cat("Edifícios com coordenadas:", indicadores_edificio_pais$edificios_com_coordenadas[1], "\n")
cat("Percentual com coordenadas:", round(indicadores_edificio_pais$prop_edificios_com_coordenadas[1], 2), "\n")
cat("Percentual com precisão até 20m:", round(indicadores_edificio_pais$prop_precisao_ate_20m[1], 2), "\n")
cat("Edifícios concluídos:", indicadores_edificio_pais$edificios_concluidos[1], "\n")
cat("Edifícios em construção:", indicadores_edificio_pais$edificios_em_construcao[1], "\n")
cat("Edifícios em ruínas:", indicadores_edificio_pais$edificios_em_ruinas[1], "\n")
cat("Edifícios com alojamento vinculado:", indicadores_edificio_pais$edificios_com_alojamento_vinculado[1], "\n")
cat("Produtos RDS:", arquivo_produtos_41_rds, "\n")
cat("Relatório HTML:", arquivo_relatorio_41, "\n")
cat("Duração:", round(as.numeric(duracao_script_41), 2), "segundos\n")
cat("============================================================\n")
