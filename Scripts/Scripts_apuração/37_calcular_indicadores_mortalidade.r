# -*- coding: UTF-8 -*-
# ============================================================
# RGPH4 - Etapa 3: Indicadores derivados preliminares
# Script 37: Calcular indicadores preliminares de mortalidade
# Arquivo: 37_calcular_indicadores_mortalidade.R
# ============================================================
# Objetivo:
# - Carregar a configuração da Etapa 3.
# - Reaproveitar as bases analíticas preparadas pelo script 32 e, quando
#   possível, a base individual demográfica preparada pelo script 33.
# - Padronizar as variáveis do módulo de mortalidade.
# - Calcular indicadores preliminares de óbitos declarados no agregado,
#   óbitos por sexo e idade, óbitos por causas externas e óbitos maternos
#   declarados.
# - Gerar saídas em RDS, CSV, HTML e gráficos básicos.
#
# Variáveis principais tratadas no dicionário SAR RGPH.xlsx:
# - AFG001: houve óbito no agregado familiar nos últimos 12 meses.
# - AFG002: número de pessoas falecidas no agregado.
# - MOB001: todas as pessoas falecidas foram listadas.
# - MOA001: sexo da pessoa falecida.
# - MOA002A: tipo de declaração da idade ao falecer.
# - MOA002: idade em dias, quando idade inferior a 1 mês.
# - MOA003: idade em meses, quando idade inferior a 1 ano.
# - MOA004: idade em anos completos.
# - MOA005/MOA006/MOA006A/MOA006B/MOA006C: data de falecimento.
# - MOA009: falecimento por causa externa declarada.
# - MOC002: condição relacionada a óbito materno para mulheres de 12 a 49 anos.
#
# Observação metodológica:
# Os indicadores produzidos neste script são preliminares, internos e não oficiais.
# Eles servem para controle de qualidade, avaliação da coleta, sala de veille e
# coordenação técnica. Não substituem os resultados finais editados e imputados.
# ============================================================

options(stringsAsFactors = FALSE, scipen = 999, encoding = "UTF-8", warn = 1)

inicio_script_37 <- Sys.time()

cat("============================================================\n")
cat("RGPH4 - Etapa 3: Script 37 - Indicadores de mortalidade\n")
cat("Início:", format(inicio_script_37, "%Y-%m-%d %H:%M:%S"), "\n")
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

pacotes_obrigatorios_37 <- c("dplyr", "readr", "stringr", "tidyr")
pacotes_ausentes_37 <- pacotes_obrigatorios_37[
  !vapply(pacotes_obrigatorios_37, requireNamespace, logical(1), quietly = TRUE)
]

if (length(pacotes_ausentes_37) > 0) {
  stop(
    "Pacotes obrigatórios ausentes para o script 37: ",
    paste(pacotes_ausentes_37, collapse = ", "),
    ". Instale com install.packages(c(",
    paste(sprintf('"%s"', pacotes_ausentes_37), collapse = ", "),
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

remover_acentos_37 <- function(x) {
  x <- as.character(x)
  y <- suppressWarnings(iconv(x, from = "", to = "ASCII//TRANSLIT"))
  y[is.na(y)] <- x[is.na(y)]
  y
}

normalizar_categoria_37 <- function(x) {
  x <- as.character(x)
  x <- remover_acentos_37(x)
  x <- toupper(trimws(x))
  x <- gsub("[[:space:]]+", "_", x)
  x <- gsub("[^A-Z0-9_]+", "_", x)
  x <- gsub("_+", "_", x)
  x <- gsub("^_|_$", "", x)
  x[x == "" | is.na(x)] <- NA_character_
  x
}

valor_vazio_37 <- function(x) {
  is.na(x) | trimws(as.character(x)) == ""
}

como_numero_37 <- function(x) {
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

coalesce_colunas_37 <- function(df, candidatas, padrao = NA_character_) {
  candidatas <- candidatas[candidatas %in% names(df)]
  if (length(candidatas) == 0) return(rep(padrao, nrow(df)))

  x <- as.character(df[[candidatas[1]]])

  if (length(candidatas) > 1) {
    for (col in candidatas[-1]) {
      vazio <- valor_vazio_37(x)
      x[vazio] <- as.character(df[[col]][vazio])
    }
  }

  x[valor_vazio_37(x)] <- NA_character_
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

corrigir_inf_nan_37 <- function(df) {
  df[] <- lapply(df, function(x) {
    if (is.numeric(x)) x[is.nan(x) | is.infinite(x)] <- NA_real_
    x
  })
  df
}

# ============================================================
# 4. Carregar bases para mortalidade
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

base_mortalidade <- extrair_base_lista(
  bases_32,
  c("agregado_mortalidade", "mortalidade", "obitos", "base_mortalidade", "base_agregado_mortalidade", "falecidos")
)

base_agregado_mortalidade <- extrair_base_lista(
  bases_32,
  c("agregado", "agregados", "base_agregado_indicadores", "base_agregados_indicadores")
)

if (is.null(base_mortalidade)) {
  stop(
    "Não foi possível localizar a base do módulo agregado_mortalidade. ",
    "Execute antes o script 32 e confirme se a lista contém a base 'agregado_mortalidade'.",
    call. = FALSE
  )
}

base_populacao_mortalidade <- carregar_base_populacao_demografica()

if (is.null(base_populacao_mortalidade)) {
  warning(
    "A base individual demográfica do script 33 não foi localizada. ",
    "O script calculará contagens de óbitos, mas as taxas com denominador populacional ficarão como NA.",
    call. = FALSE
  )
}

# ============================================================
# 5. Variáveis candidatas e recodificações
# ============================================================

candidatas_mortalidade <- list(
  cod_regiao = c("COD_REGIAO_INDICADOR", "COD_REGIAO_PAD", "COD_REGIAO", "REGIAO"),
  cod_setor = c("COD_SETOR_INDICADOR", "COD_SETOR_PAD", "COD_SETOR", "SETOR"),
  cod_dr = c("COD_DR_INDICADOR", "COD_DR_PAD", "COD_DR", "DR"),
  meio = c("MEIO_INDICADOR", "MEIO_PAD", "MILIEU", "URBANO_RURAL", "MEIO"),
  id_falecido = c("MOA000", "ID_FALECIDO", "ID_INDIVIDUO", "ID_INDIVIDUO_MOR"),
  nome_falecido = c("MOA000A", "NOME_FALECIDO_MOR", "NOME_FALECIDO"),
  apelido_falecido = c("MOA000B", "APELIDO_FALECIDO_MOR", "APELIDO_FALECIDO"),
  sexo = c("SEXO_FALECIDO_INDICADOR", "MOA001"),
  tipo_idade = c("TIPO_IDADE_FALECIDO_INDICADOR", "MOA002A"),
  idade_dias = c("IDADE_DIAS_FALECIDO_INDICADOR", "MOA002"),
  idade_meses = c("IDADE_MESES_FALECIDO_INDICADOR", "MOA003"),
  idade_anos = c("IDADE_ANOS_FALECIDO_INDICADOR", "IDADE_INDIVIDUO_EM_ANOS_MOR", "MOA004"),
  informa_data_falecimento = c("INFORMA_DATA_FALECIMENTO_INDICADOR", "MOA005"),
  data_falecimento = c("DATA_FALECIMENTO_INDICADOR", "MOA006"),
  dia_falecimento = c("DIA_FALECIMENTO_INDICADOR", "MOA006A"),
  mes_falecimento = c("MES_FALECIMENTO_INDICADOR", "MOA006B"),
  ano_falecimento = c("ANO_FALECIMENTO_INDICADOR", "MOA006C"),
  causa_externa = c("CAUSA_EXTERNA_INDICADOR", "MORTE_CAUSA_EXTERNA_INDICADOR", "MOA009"),
  obito_materno = c("OBITO_MATERNO_INDICADOR", "MOC002")
)

candidatas_agregado_mortalidade <- list(
  cod_regiao = c("COD_REGIAO_INDICADOR", "COD_REGIAO_PAD", "COD_REGIAO", "REGIAO"),
  cod_setor = c("COD_SETOR_INDICADOR", "COD_SETOR_PAD", "COD_SETOR", "SETOR"),
  cod_dr = c("COD_DR_INDICADOR", "COD_DR_PAD", "COD_DR", "DR"),
  meio = c("MEIO_INDICADOR", "MEIO_PAD", "MILIEU", "URBANO_RURAL", "MEIO"),
  houve_obito = c("HOUVE_OBITO_INDICADOR", "AFG001"),
  qtd_obitos = c("QTD_OBITOS_INDICADOR", "NUM_OBITOS_INDICADOR", "AFG002"),
  matriz_mortalidade_preenchida = c("MATRIZ_MORTALIDADE_PREENCHIDA_INDICADOR", "AFG003"),
  todos_falecidos_listados = c("TODOS_FALECIDOS_LISTADOS_INDICADOR", "MOB001")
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

recodificar_sim_nao_37 <- function(x) {
  y <- normalizar_categoria_37(x)
  dplyr::case_when(
    y %in% c("1", "SIM", "S", "YES", "Y") ~ "Sim",
    y %in% c("2", "NAO", "N", "NO") ~ "Não",
    y %in% c("8", "9", "88", "99", "NAO_SABE", "IGNORADO", "NAO_DECLARADO", "SEM_INFORMACAO") ~ "Não informado",
    is.na(y) ~ "Não informado",
    TRUE ~ "Outro/ignorado"
  )
}

recodificar_sexo_37 <- function(x) {
  y <- normalizar_categoria_37(x)
  dplyr::case_when(
    y %in% c("1", "M", "MASC", "MASCULINO", "HOMEM", "H") ~ "Masculino",
    y %in% c("2", "F", "FEM", "FEMININO", "MULHER") ~ "Feminino",
    is.na(y) ~ "Não informado",
    TRUE ~ "Outro/ignorado"
  )
}

recodificar_condicao_pop_37 <- function(x) {
  y <- normalizar_categoria_37(x)
  dplyr::case_when(
    y %in% c("RESIDENTE_PRESENTE", "PRESENTE", "RP", "1_RESIDENTE_PRESENTE") ~ "Residente presente",
    y %in% c("RESIDENTE_AUSENTE", "AUSENTE", "RA", "2_RESIDENTE_AUSENTE") ~ "Residente ausente",
    y %in% c("RESIDENTE_PRESENCA_NAO_INFORMADA", "RESIDENTE", "RESIDENTE_HABITUAL") ~ "Residente - presença não informada",
    y %in% c("VISITANTE", "NAO_RESIDENTE", "V", "3_VISITANTE") ~ "Visitante",
    is.na(y) ~ "Não classificado",
    TRUE ~ as.character(x)
  )
}

recodificar_tipo_idade_37 <- function(x) {
  y <- normalizar_categoria_37(x)
  dplyr::case_when(
    y %in% c("1") ~ "Inferior a 1 mês - dias",
    y %in% c("2") ~ "Inferior a 1 ano - meses",
    y %in% c("3") ~ "1 ano ou mais - anos completos",
    is.na(y) ~ "Não informado",
    TRUE ~ paste0("Outro/valor original: ", as.character(x))
  )
}

recodificar_obito_materno_37 <- function(x) {
  y <- normalizar_categoria_37(x)
  dplyr::case_when(
    y %in% c("1") ~ "Durante a gravidez",
    y %in% c("2") ~ "Durante o parto",
    y %in% c("3") ~ "Até 45 dias após o parto",
    y %in% c("4") ~ "Fora destas condições",
    y %in% c("8", "88", "99", "NAO_SABE", "IGNORADO", "NAO_DECLARADO") ~ "Não sabe/não informado",
    is.na(y) ~ "Não informado",
    TRUE ~ paste0("Outro/valor original: ", as.character(x))
  )
}

# ============================================================
# 6. Preparar bases de mortalidade e denominadores
# ============================================================

base_mortalidade$COD_REGIAO_INDICADOR <- coalesce_colunas_37(base_mortalidade, candidatas_mortalidade$cod_regiao, "Não informado")
base_mortalidade$COD_SETOR_INDICADOR <- coalesce_colunas_37(base_mortalidade, candidatas_mortalidade$cod_setor, "Não informado")
base_mortalidade$COD_DR_INDICADOR <- coalesce_colunas_37(base_mortalidade, candidatas_mortalidade$cod_dr, "Não informado")
base_mortalidade$MEIO_INDICADOR <- coalesce_colunas_37(base_mortalidade, candidatas_mortalidade$meio, "Não informado")
base_mortalidade$ID_FALECIDO_INDICADOR <- coalesce_colunas_37(base_mortalidade, candidatas_mortalidade$id_falecido)
base_mortalidade$NOME_FALECIDO_INDICADOR <- coalesce_colunas_37(base_mortalidade, candidatas_mortalidade$nome_falecido)
base_mortalidade$APELIDO_FALECIDO_INDICADOR <- coalesce_colunas_37(base_mortalidade, candidatas_mortalidade$apelido_falecido)
base_mortalidade$SEXO_FALECIDO_INDICADOR <- recodificar_sexo_37(coalesce_colunas_37(base_mortalidade, candidatas_mortalidade$sexo))
base_mortalidade$TIPO_IDADE_FALECIDO_CODIGO <- como_numero_37(coalesce_colunas_37(base_mortalidade, candidatas_mortalidade$tipo_idade))
base_mortalidade$TIPO_IDADE_FALECIDO_INDICADOR <- recodificar_tipo_idade_37(coalesce_colunas_37(base_mortalidade, candidatas_mortalidade$tipo_idade))
base_mortalidade$IDADE_DIAS_FALECIDO_INDICADOR <- como_numero_37(coalesce_colunas_37(base_mortalidade, candidatas_mortalidade$idade_dias))
base_mortalidade$IDADE_MESES_FALECIDO_INDICADOR <- como_numero_37(coalesce_colunas_37(base_mortalidade, candidatas_mortalidade$idade_meses))
base_mortalidade$IDADE_ANOS_FALECIDO_INDICADOR <- como_numero_37(coalesce_colunas_37(base_mortalidade, candidatas_mortalidade$idade_anos))
base_mortalidade$MES_FALECIMENTO_INDICADOR <- como_numero_37(coalesce_colunas_37(base_mortalidade, candidatas_mortalidade$mes_falecimento))
base_mortalidade$ANO_FALECIMENTO_INDICADOR <- como_numero_37(coalesce_colunas_37(base_mortalidade, candidatas_mortalidade$ano_falecimento))
base_mortalidade$CAUSA_EXTERNA_INDICADOR <- recodificar_sim_nao_37(coalesce_colunas_37(base_mortalidade, candidatas_mortalidade$causa_externa))
base_mortalidade$OBITO_MATERNO_INDICADOR <- recodificar_obito_materno_37(coalesce_colunas_37(base_mortalidade, candidatas_mortalidade$obito_materno))

base_mortalidade$IDADE_OBITO_ANOS_INDICADOR <- dplyr::case_when(
  !is.na(base_mortalidade$IDADE_ANOS_FALECIDO_INDICADOR) ~ base_mortalidade$IDADE_ANOS_FALECIDO_INDICADOR,
  base_mortalidade$TIPO_IDADE_FALECIDO_CODIGO %in% c(1, 2) ~ 0,
  TRUE ~ NA_real_
)

base_mortalidade$FLAG_REGISTRO_OBITO <- !valor_vazio_37(base_mortalidade$ID_FALECIDO_INDICADOR) |
  !valor_vazio_37(base_mortalidade$NOME_FALECIDO_INDICADOR) |
  !valor_vazio_37(base_mortalidade$APELIDO_FALECIDO_INDICADOR) |
  base_mortalidade$SEXO_FALECIDO_INDICADOR %in% c("Masculino", "Feminino") |
  !is.na(base_mortalidade$IDADE_OBITO_ANOS_INDICADOR)

base_mortalidade$FLAG_IDADE_OBITO_VALIDA <- !is.na(base_mortalidade$IDADE_OBITO_ANOS_INDICADOR) &
  base_mortalidade$IDADE_OBITO_ANOS_INDICADOR >= 0 &
  base_mortalidade$IDADE_OBITO_ANOS_INDICADOR <= 130

base_mortalidade$FLAG_OBITO_MASCULINO <- base_mortalidade$SEXO_FALECIDO_INDICADOR == "Masculino"
base_mortalidade$FLAG_OBITO_FEMININO <- base_mortalidade$SEXO_FALECIDO_INDICADOR == "Feminino"
base_mortalidade$FLAG_OBITO_MENOR_1_ANO <- base_mortalidade$FLAG_IDADE_OBITO_VALIDA & base_mortalidade$IDADE_OBITO_ANOS_INDICADOR < 1
base_mortalidade$FLAG_OBITO_MENOR_5_ANOS <- base_mortalidade$FLAG_IDADE_OBITO_VALIDA & base_mortalidade$IDADE_OBITO_ANOS_INDICADOR < 5
base_mortalidade$FLAG_OBITO_5_14 <- base_mortalidade$FLAG_IDADE_OBITO_VALIDA & base_mortalidade$IDADE_OBITO_ANOS_INDICADOR >= 5 & base_mortalidade$IDADE_OBITO_ANOS_INDICADOR <= 14
base_mortalidade$FLAG_OBITO_15_49 <- base_mortalidade$FLAG_IDADE_OBITO_VALIDA & base_mortalidade$IDADE_OBITO_ANOS_INDICADOR >= 15 & base_mortalidade$IDADE_OBITO_ANOS_INDICADOR <= 49
base_mortalidade$FLAG_OBITO_60_MAIS <- base_mortalidade$FLAG_IDADE_OBITO_VALIDA & base_mortalidade$IDADE_OBITO_ANOS_INDICADOR >= 60
base_mortalidade$FLAG_OBITO_MULHER_12_49 <- base_mortalidade$FLAG_OBITO_FEMININO &
  base_mortalidade$FLAG_IDADE_OBITO_VALIDA &
  base_mortalidade$IDADE_OBITO_ANOS_INDICADOR >= 12 &
  base_mortalidade$IDADE_OBITO_ANOS_INDICADOR <= 49
base_mortalidade$FLAG_OBITO_MATERNO_RELACIONADO <- base_mortalidade$FLAG_OBITO_MULHER_12_49 &
  base_mortalidade$OBITO_MATERNO_INDICADOR %in% c("Durante a gravidez", "Durante o parto", "Até 45 dias após o parto")
base_mortalidade$FLAG_CAUSA_EXTERNA <- base_mortalidade$CAUSA_EXTERNA_INDICADOR == "Sim"

base_mortalidade$GRUPO_IDADE_OBITO <- dplyr::case_when(
  base_mortalidade$FLAG_IDADE_OBITO_VALIDA & base_mortalidade$IDADE_OBITO_ANOS_INDICADOR < 1 ~ "Menor de 1 ano",
  base_mortalidade$FLAG_IDADE_OBITO_VALIDA & base_mortalidade$IDADE_OBITO_ANOS_INDICADOR >= 1 & base_mortalidade$IDADE_OBITO_ANOS_INDICADOR <= 4 ~ "1-4",
  base_mortalidade$FLAG_IDADE_OBITO_VALIDA & base_mortalidade$IDADE_OBITO_ANOS_INDICADOR >= 5 & base_mortalidade$IDADE_OBITO_ANOS_INDICADOR <= 14 ~ "5-14",
  base_mortalidade$FLAG_IDADE_OBITO_VALIDA & base_mortalidade$IDADE_OBITO_ANOS_INDICADOR >= 15 & base_mortalidade$IDADE_OBITO_ANOS_INDICADOR <= 24 ~ "15-24",
  base_mortalidade$FLAG_IDADE_OBITO_VALIDA & base_mortalidade$IDADE_OBITO_ANOS_INDICADOR >= 25 & base_mortalidade$IDADE_OBITO_ANOS_INDICADOR <= 34 ~ "25-34",
  base_mortalidade$FLAG_IDADE_OBITO_VALIDA & base_mortalidade$IDADE_OBITO_ANOS_INDICADOR >= 35 & base_mortalidade$IDADE_OBITO_ANOS_INDICADOR <= 49 ~ "35-49",
  base_mortalidade$FLAG_IDADE_OBITO_VALIDA & base_mortalidade$IDADE_OBITO_ANOS_INDICADOR >= 50 & base_mortalidade$IDADE_OBITO_ANOS_INDICADOR <= 59 ~ "50-59",
  base_mortalidade$FLAG_IDADE_OBITO_VALIDA & base_mortalidade$IDADE_OBITO_ANOS_INDICADOR >= 60 ~ "60+",
  TRUE ~ "Idade não informada"
)

# Preparar agregado, se existir.
if (!is.null(base_agregado_mortalidade)) {
  base_agregado_mortalidade$COD_REGIAO_INDICADOR <- coalesce_colunas_37(base_agregado_mortalidade, candidatas_agregado_mortalidade$cod_regiao, "Não informado")
  base_agregado_mortalidade$COD_SETOR_INDICADOR <- coalesce_colunas_37(base_agregado_mortalidade, candidatas_agregado_mortalidade$cod_setor, "Não informado")
  base_agregado_mortalidade$COD_DR_INDICADOR <- coalesce_colunas_37(base_agregado_mortalidade, candidatas_agregado_mortalidade$cod_dr, "Não informado")
  base_agregado_mortalidade$MEIO_INDICADOR <- coalesce_colunas_37(base_agregado_mortalidade, candidatas_agregado_mortalidade$meio, "Não informado")
  base_agregado_mortalidade$HOUVE_OBITO_INDICADOR <- recodificar_sim_nao_37(coalesce_colunas_37(base_agregado_mortalidade, candidatas_agregado_mortalidade$houve_obito))
  base_agregado_mortalidade$QTD_OBITOS_INDICADOR <- como_numero_37(coalesce_colunas_37(base_agregado_mortalidade, candidatas_agregado_mortalidade$qtd_obitos))
  base_agregado_mortalidade$TODOS_FALECIDOS_LISTADOS_INDICADOR <- recodificar_sim_nao_37(coalesce_colunas_37(base_agregado_mortalidade, candidatas_agregado_mortalidade$todos_falecidos_listados))
  base_agregado_mortalidade$FLAG_AGREGADO_COM_OBITO <- base_agregado_mortalidade$HOUVE_OBITO_INDICADOR == "Sim"
}

# Preparar denominadores populacionais, se possível.
if (!is.null(base_populacao_mortalidade)) {
  base_populacao_mortalidade$IDADE_INDICADOR <- como_numero_37(coalesce_colunas_37(base_populacao_mortalidade, candidatas_pop$idade))
  base_populacao_mortalidade$SEXO_INDICADOR <- recodificar_sexo_37(coalesce_colunas_37(base_populacao_mortalidade, candidatas_pop$sexo))
  base_populacao_mortalidade$CONDICAO_POPULACAO_INDICADOR <- recodificar_condicao_pop_37(coalesce_colunas_37(base_populacao_mortalidade, candidatas_pop$condicao_populacao))
  base_populacao_mortalidade$COD_REGIAO_INDICADOR <- coalesce_colunas_37(base_populacao_mortalidade, candidatas_pop$cod_regiao, "Não informado")
  base_populacao_mortalidade$COD_SETOR_INDICADOR <- coalesce_colunas_37(base_populacao_mortalidade, candidatas_pop$cod_setor, "Não informado")
  base_populacao_mortalidade$COD_DR_INDICADOR <- coalesce_colunas_37(base_populacao_mortalidade, candidatas_pop$cod_dr, "Não informado")
  base_populacao_mortalidade$MEIO_INDICADOR <- coalesce_colunas_37(base_populacao_mortalidade, candidatas_pop$meio, "Não informado")

  base_populacao_mortalidade$FLAG_RESIDENTE <- base_populacao_mortalidade$CONDICAO_POPULACAO_INDICADOR %in% c(
    "Residente presente", "Residente ausente", "Residente - presença não informada"
  )
  base_populacao_mortalidade$FLAG_IDADE_VALIDA <- !is.na(base_populacao_mortalidade$IDADE_INDICADOR) &
    base_populacao_mortalidade$IDADE_INDICADOR >= 0 &
    base_populacao_mortalidade$IDADE_INDICADOR <= 130
  base_populacao_mortalidade$FLAG_MULHER_12_49 <- base_populacao_mortalidade$SEXO_INDICADOR == "Feminino" &
    base_populacao_mortalidade$FLAG_IDADE_VALIDA &
    base_populacao_mortalidade$IDADE_INDICADOR >= 12 &
    base_populacao_mortalidade$IDADE_INDICADOR <= 49
}

# ============================================================
# 7. Diagnóstico de variáveis detectadas
# ============================================================

variaveis_mortalidade_detectadas <- data.frame(
  bloco = names(candidatas_mortalidade),
  variaveis_encontradas = vapply(candidatas_mortalidade, function(v) {
    enc <- v[v %in% names(base_mortalidade)]
    if (length(enc) == 0) "Nenhuma" else paste(enc, collapse = "; ")
  }, character(1)),
  primeira_usada = vapply(candidatas_mortalidade, function(v) {
    enc <- v[v %in% names(base_mortalidade)]
    if (length(enc) == 0) NA_character_ else enc[1]
  }, character(1)),
  stringsAsFactors = FALSE
)

variaveis_agregado_mortalidade_detectadas <- if (!is.null(base_agregado_mortalidade)) {
  data.frame(
    bloco = names(candidatas_agregado_mortalidade),
    variaveis_encontradas = vapply(candidatas_agregado_mortalidade, function(v) {
      enc <- v[v %in% names(base_agregado_mortalidade)]
      if (length(enc) == 0) "Nenhuma" else paste(enc, collapse = "; ")
    }, character(1)),
    primeira_usada = vapply(candidatas_agregado_mortalidade, function(v) {
      enc <- v[v %in% names(base_agregado_mortalidade)]
      if (length(enc) == 0) NA_character_ else enc[1]
    }, character(1)),
    stringsAsFactors = FALSE
  )
} else {
  data.frame(bloco = character(), variaveis_encontradas = character(), primeira_usada = character(), stringsAsFactors = FALSE)
}

# ============================================================
# 8. Funções de cálculo dos indicadores de mortalidade
# ============================================================

calcular_denominadores_populacao <- function(base_pop, grupo_cols = NULL, nivel = "País") {
  if (is.null(base_pop)) {
    out <- data.frame(populacao_residente = NA_real_, mulheres_12_49_residentes = NA_real_)
    out$nivel_agregacao <- nivel
    return(out |> dplyr::select(.data$nivel_agregacao, dplyr::everything()))
  }

  df <- base_pop |> dplyr::filter(.data$FLAG_RESIDENTE)
  grupo_cols <- if (is.null(grupo_cols)) character() else grupo_cols[grupo_cols %in% names(df)]

  resumir <- function(data) {
    data |>
      dplyr::summarise(
        populacao_residente = dplyr::n(),
        mulheres_12_49_residentes = sum(.data$FLAG_MULHER_12_49, na.rm = TRUE),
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

  out
}

calcular_metricas_mortalidade <- function(df_mort, base_pop = NULL, grupo_cols = NULL, nivel = "País") {
  df <- df_mort |> dplyr::filter(.data$FLAG_REGISTRO_OBITO)
  grupo_cols <- if (is.null(grupo_cols)) character() else grupo_cols[grupo_cols %in% names(df)]

  resumir <- function(data) {
    data |>
      dplyr::summarise(
        obitos_declarados = dplyr::n(),
        obitos_masculinos = sum(.data$FLAG_OBITO_MASCULINO, na.rm = TRUE),
        obitos_femininos = sum(.data$FLAG_OBITO_FEMININO, na.rm = TRUE),
        obitos_sexo_informado = sum(.data$SEXO_FALECIDO_INDICADOR %in% c("Masculino", "Feminino"), na.rm = TRUE),
        obitos_idade_informada = sum(.data$FLAG_IDADE_OBITO_VALIDA, na.rm = TRUE),
        obitos_menor_1_ano = sum(.data$FLAG_OBITO_MENOR_1_ANO, na.rm = TRUE),
        obitos_menor_5_anos = sum(.data$FLAG_OBITO_MENOR_5_ANOS, na.rm = TRUE),
        obitos_5_14 = sum(.data$FLAG_OBITO_5_14, na.rm = TRUE),
        obitos_15_49 = sum(.data$FLAG_OBITO_15_49, na.rm = TRUE),
        obitos_60_mais = sum(.data$FLAG_OBITO_60_MAIS, na.rm = TRUE),
        obitos_mulheres_12_49 = sum(.data$FLAG_OBITO_MULHER_12_49, na.rm = TRUE),
        obitos_maternos_relacionados = sum(.data$FLAG_OBITO_MATERNO_RELACIONADO, na.rm = TRUE),
        obitos_causa_externa = sum(.data$FLAG_CAUSA_EXTERNA, na.rm = TRUE),
        idade_media_obito = mean(.data$IDADE_OBITO_ANOS_INDICADOR[.data$FLAG_IDADE_OBITO_VALIDA], na.rm = TRUE),
        idade_mediana_obito = stats::median(.data$IDADE_OBITO_ANOS_INDICADOR[.data$FLAG_IDADE_OBITO_VALIDA], na.rm = TRUE),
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

  out <- out |>
    dplyr::left_join(den, by = chaves) |>
    dplyr::mutate(
      taxa_bruta_mortalidade_por_mil = safe_div(.data$obitos_declarados, .data$populacao_residente, 1000),
      taxa_obitos_menor_5_por_mil_pop = safe_div(.data$obitos_menor_5_anos, .data$populacao_residente, 1000),
      indicador_obitos_maternos_por_100mil_mulheres_12_49 = safe_div(.data$obitos_maternos_relacionados, .data$mulheres_12_49_residentes, 100000),
      prop_obitos_masculinos = safe_div(.data$obitos_masculinos, .data$obitos_sexo_informado, 100),
      prop_obitos_menor_5 = safe_div(.data$obitos_menor_5_anos, .data$obitos_declarados, 100),
      prop_obitos_60_mais = safe_div(.data$obitos_60_mais, .data$obitos_declarados, 100),
      prop_obitos_causa_externa = safe_div(.data$obitos_causa_externa, .data$obitos_declarados, 100),
      prop_obitos_maternos_entre_mulheres_12_49 = safe_div(.data$obitos_maternos_relacionados, .data$obitos_mulheres_12_49, 100),
      tipo_resultado = "Preliminar - não oficial"
    ) |>
    corrigir_inf_nan_37()

  out
}

calcular_distribuicao_mortalidade <- function(df, grupo_cols = NULL, var, nivel, filtro_logico = NULL) {
  if (!var %in% names(df)) return(data.frame())

  df_res <- df |> dplyr::filter(.data$FLAG_REGISTRO_OBITO)
  if (!is.null(filtro_logico)) df_res <- df_res[filtro_logico(df_res), , drop = FALSE]

  df_res <- df_res |> dplyr::mutate(CATEGORIA = as.character(.data[[var]]))
  df_res$CATEGORIA[is.na(df_res$CATEGORIA) | trimws(df_res$CATEGORIA) == ""] <- "Não informado"

  grupo_cols <- if (is.null(grupo_cols)) character() else grupo_cols[grupo_cols %in% names(df_res)]

  if (length(grupo_cols) == 0) {
    out <- df_res |>
      dplyr::count(.data$CATEGORIA, name = "frequencia") |>
      dplyr::mutate(total = sum(.data$frequencia), percentual = safe_div(.data$frequencia, .data$total, 100)) |>
      dplyr::mutate(nivel_agregacao = nivel, variavel = var, .before = 1)
  } else {
    out <- df_res |>
      dplyr::group_by(dplyr::across(dplyr::all_of(grupo_cols)), .data$CATEGORIA) |>
      dplyr::summarise(frequencia = dplyr::n(), .groups = "drop_last") |>
      dplyr::mutate(total = sum(.data$frequencia), percentual = safe_div(.data$frequencia, .data$total, 100)) |>
      dplyr::ungroup() |>
      dplyr::mutate(nivel_agregacao = nivel, variavel = var, .before = 1)
  }

  out |> dplyr::mutate(tipo_resultado = "Preliminar - não oficial")
}

calcular_agregados_obito <- function(df_agregado, grupo_cols = NULL, nivel = "País") {
  if (is.null(df_agregado)) return(data.frame())

  grupo_cols <- if (is.null(grupo_cols)) character() else grupo_cols[grupo_cols %in% names(df_agregado)]

  resumir <- function(data) {
    data |>
      dplyr::summarise(
        agregados = dplyr::n(),
        agregados_com_resposta_obito = sum(.data$HOUVE_OBITO_INDICADOR %in% c("Sim", "Não"), na.rm = TRUE),
        agregados_com_obito = sum(.data$FLAG_AGREGADO_COM_OBITO, na.rm = TRUE),
        obitos_declarados_no_agregado = sum(.data$QTD_OBITOS_INDICADOR, na.rm = TRUE),
        agregados_com_todos_falecidos_listados = sum(.data$TODOS_FALECIDOS_LISTADOS_INDICADOR == "Sim", na.rm = TRUE),
        agregados_com_falecidos_nao_listados = sum(.data$TODOS_FALECIDOS_LISTADOS_INDICADOR == "Não", na.rm = TRUE),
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
      prop_agregados_com_resposta_obito = safe_div(.data$agregados_com_resposta_obito, .data$agregados, 100),
      prop_agregados_com_obito = safe_div(.data$agregados_com_obito, .data$agregados_com_resposta_obito, 100),
      media_obitos_por_agregado_com_obito = safe_div(.data$obitos_declarados_no_agregado, .data$agregados_com_obito, 1),
      prop_agregados_com_falecidos_nao_listados = safe_div(.data$agregados_com_falecidos_nao_listados, .data$agregados_com_obito, 100),
      tipo_resultado = "Preliminar - não oficial"
    ) |>
    corrigir_inf_nan_37()
}

# ============================================================
# 9. Calcular produtos
# ============================================================

indicadores_mortalidade_pais <- calcular_metricas_mortalidade(base_mortalidade, base_populacao_mortalidade, NULL, "País")
indicadores_mortalidade_regiao <- calcular_metricas_mortalidade(base_mortalidade, base_populacao_mortalidade, c("COD_REGIAO_INDICADOR"), "Região")
indicadores_mortalidade_setor <- calcular_metricas_mortalidade(base_mortalidade, base_populacao_mortalidade, c("COD_REGIAO_INDICADOR", "COD_SETOR_INDICADOR"), "Setor")
indicadores_mortalidade_dr <- calcular_metricas_mortalidade(base_mortalidade, base_populacao_mortalidade, c("COD_REGIAO_INDICADOR", "COD_SETOR_INDICADOR", "COD_DR_INDICADOR"), "DR")
indicadores_mortalidade_meio <- calcular_metricas_mortalidade(base_mortalidade, base_populacao_mortalidade, c("MEIO_INDICADOR"), "Meio urbano/rural")
indicadores_mortalidade_sexo <- calcular_metricas_mortalidade(base_mortalidade, base_populacao_mortalidade, c("SEXO_FALECIDO_INDICADOR"), "Sexo do falecido")
indicadores_mortalidade_grupo_idade <- calcular_metricas_mortalidade(base_mortalidade, base_populacao_mortalidade, c("GRUPO_IDADE_OBITO"), "Grupo de idade do óbito")

indicadores_mortalidade_consolidados <- dplyr::bind_rows(
  indicadores_mortalidade_pais,
  indicadores_mortalidade_regiao,
  indicadores_mortalidade_setor,
  indicadores_mortalidade_dr,
  indicadores_mortalidade_meio,
  indicadores_mortalidade_sexo,
  indicadores_mortalidade_grupo_idade
)

dist_obitos_sexo <- calcular_distribuicao_mortalidade(base_mortalidade, NULL, "SEXO_FALECIDO_INDICADOR", "País")
dist_obitos_grupo_idade <- calcular_distribuicao_mortalidade(base_mortalidade, NULL, "GRUPO_IDADE_OBITO", "País")
dist_obitos_causa_externa <- calcular_distribuicao_mortalidade(base_mortalidade, NULL, "CAUSA_EXTERNA_INDICADOR", "País")
dist_obitos_maternos <- calcular_distribuicao_mortalidade(base_mortalidade, NULL, "OBITO_MATERNO_INDICADOR", "Mulheres 12-49", function(d) d$FLAG_OBITO_MULHER_12_49)
dist_tipo_idade_obito <- calcular_distribuicao_mortalidade(base_mortalidade, NULL, "TIPO_IDADE_FALECIDO_INDICADOR", "País")

indicadores_agregados_obito_pais <- calcular_agregados_obito(base_agregado_mortalidade, NULL, "País")
indicadores_agregados_obito_regiao <- calcular_agregados_obito(base_agregado_mortalidade, c("COD_REGIAO_INDICADOR"), "Região")
indicadores_agregados_obito_consolidados <- dplyr::bind_rows(indicadores_agregados_obito_pais, indicadores_agregados_obito_regiao)

diagnostico_base_mortalidade <- data.frame(
  indicador = c(
    "Registros na base agregado_mortalidade",
    "Registros classificados como óbito",
    "Óbitos com sexo informado",
    "Óbitos com idade válida",
    "Óbitos de menores de 1 ano",
    "Óbitos de menores de 5 anos",
    "Óbitos de mulheres 12-49 anos",
    "Óbitos maternos relacionados declarados",
    "Óbitos por causa externa declarada",
    "Base de agregados disponível",
    "Base populacional denominadora disponível"
  ),
  valor = c(
    nrow(base_mortalidade),
    sum(base_mortalidade$FLAG_REGISTRO_OBITO, na.rm = TRUE),
    sum(base_mortalidade$FLAG_REGISTRO_OBITO & base_mortalidade$SEXO_FALECIDO_INDICADOR %in% c("Masculino", "Feminino"), na.rm = TRUE),
    sum(base_mortalidade$FLAG_REGISTRO_OBITO & base_mortalidade$FLAG_IDADE_OBITO_VALIDA, na.rm = TRUE),
    sum(base_mortalidade$FLAG_REGISTRO_OBITO & base_mortalidade$FLAG_OBITO_MENOR_1_ANO, na.rm = TRUE),
    sum(base_mortalidade$FLAG_REGISTRO_OBITO & base_mortalidade$FLAG_OBITO_MENOR_5_ANOS, na.rm = TRUE),
    sum(base_mortalidade$FLAG_REGISTRO_OBITO & base_mortalidade$FLAG_OBITO_MULHER_12_49, na.rm = TRUE),
    sum(base_mortalidade$FLAG_REGISTRO_OBITO & base_mortalidade$FLAG_OBITO_MATERNO_RELACIONADO, na.rm = TRUE),
    sum(base_mortalidade$FLAG_REGISTRO_OBITO & base_mortalidade$FLAG_CAUSA_EXTERNA, na.rm = TRUE),
    ifelse(is.null(base_agregado_mortalidade), 0, 1),
    ifelse(is.null(base_populacao_mortalidade), 0, 1)
  ),
  stringsAsFactors = FALSE
) |>
  dplyr::mutate(
    percentual_sobre_base_mortalidade = safe_div(.data$valor, nrow(base_mortalidade), 100),
    tipo_resultado = "Diagnóstico preliminar"
  ) |>
  corrigir_inf_nan_37()

# ============================================================
# 10. Salvar produtos
# ============================================================

pasta_ind_mortalidade <- if (exists("pastas_indicadores", inherits = TRUE) && "indicadores_mortalidade" %in% names(pastas_indicadores)) {
  criar_pasta(pastas_indicadores$indicadores_mortalidade)
} else {
  criar_pasta(file.path(pasta_raiz, "output_indicadores_preliminares_rgph4", "indicadores_mortalidade"))
}

pasta_graficos <- criar_pasta(pastas_indicadores$graficos)

produtos_mortalidade <- list(
  base_mortalidade = base_mortalidade,
  base_agregado_mortalidade = base_agregado_mortalidade,
  variaveis_mortalidade_detectadas = variaveis_mortalidade_detectadas,
  variaveis_agregado_mortalidade_detectadas = variaveis_agregado_mortalidade_detectadas,
  diagnostico_base_mortalidade = diagnostico_base_mortalidade,
  indicadores_mortalidade_pais = indicadores_mortalidade_pais,
  indicadores_mortalidade_regiao = indicadores_mortalidade_regiao,
  indicadores_mortalidade_setor = indicadores_mortalidade_setor,
  indicadores_mortalidade_dr = indicadores_mortalidade_dr,
  indicadores_mortalidade_meio = indicadores_mortalidade_meio,
  indicadores_mortalidade_sexo = indicadores_mortalidade_sexo,
  indicadores_mortalidade_grupo_idade = indicadores_mortalidade_grupo_idade,
  indicadores_mortalidade_consolidados = indicadores_mortalidade_consolidados,
  indicadores_agregados_obito_pais = indicadores_agregados_obito_pais,
  indicadores_agregados_obito_regiao = indicadores_agregados_obito_regiao,
  indicadores_agregados_obito_consolidados = indicadores_agregados_obito_consolidados,
  dist_obitos_sexo = dist_obitos_sexo,
  dist_obitos_grupo_idade = dist_obitos_grupo_idade,
  dist_obitos_causa_externa = dist_obitos_causa_externa,
  dist_obitos_maternos = dist_obitos_maternos,
  dist_tipo_idade_obito = dist_tipo_idade_obito
)

arquivo_produtos_37_rds <- file.path(pasta_ind_mortalidade, paste0("produtos_indicadores_mortalidade_", id_execucao_indicadores, ".rds"))
arquivo_produtos_37_atual_rds <- file.path(pasta_ind_mortalidade, "produtos_indicadores_mortalidade_atual.rds")
arquivo_base_37_rds <- file.path(pasta_ind_mortalidade, paste0("base_mortalidade_", id_execucao_indicadores, ".rds"))
arquivo_base_37_atual_rds <- file.path(pasta_ind_mortalidade, "base_mortalidade_atual.rds")

salvar_rds_seguro(produtos_mortalidade, arquivo_produtos_37_rds)
salvar_rds_seguro(produtos_mortalidade, arquivo_produtos_37_atual_rds)
salvar_rds_seguro(base_mortalidade, arquivo_base_37_rds)
salvar_rds_seguro(base_mortalidade, arquivo_base_37_atual_rds)

tabelas_csv <- list(
  variaveis_mortalidade_detectadas = variaveis_mortalidade_detectadas,
  variaveis_agregado_mortalidade_detectadas = variaveis_agregado_mortalidade_detectadas,
  diagnostico_base_mortalidade = diagnostico_base_mortalidade,
  indicadores_mortalidade_pais = indicadores_mortalidade_pais,
  indicadores_mortalidade_regiao = indicadores_mortalidade_regiao,
  indicadores_mortalidade_setor = indicadores_mortalidade_setor,
  indicadores_mortalidade_dr = indicadores_mortalidade_dr,
  indicadores_mortalidade_meio = indicadores_mortalidade_meio,
  indicadores_mortalidade_sexo = indicadores_mortalidade_sexo,
  indicadores_mortalidade_grupo_idade = indicadores_mortalidade_grupo_idade,
  indicadores_mortalidade_consolidados = indicadores_mortalidade_consolidados,
  indicadores_agregados_obito_pais = indicadores_agregados_obito_pais,
  indicadores_agregados_obito_regiao = indicadores_agregados_obito_regiao,
  indicadores_agregados_obito_consolidados = indicadores_agregados_obito_consolidados,
  dist_obitos_sexo = dist_obitos_sexo,
  dist_obitos_grupo_idade = dist_obitos_grupo_idade,
  dist_obitos_causa_externa = dist_obitos_causa_externa,
  dist_obitos_maternos = dist_obitos_maternos,
  dist_tipo_idade_obito = dist_tipo_idade_obito
)

arquivos_csv_gerados <- list()
for (nm in names(tabelas_csv)) {
  arq <- file.path(pasta_ind_mortalidade, paste0(nm, "_", id_execucao_indicadores, ".csv"))
  salvar_csv_seguro(tabelas_csv[[nm]], arq)
  arquivos_csv_gerados[[nm]] <- data.frame(produto = nm, tipo = "csv", arquivo = arq, linhas = nrow(tabelas_csv[[nm]]), colunas = ncol(tabelas_csv[[nm]]), stringsAsFactors = FALSE)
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
  grafico_obitos_regiao <- file.path(pasta_graficos, paste0("grafico_obitos_regiao_", id_execucao_indicadores, ".png"))
  tryCatch({
    dados <- indicadores_mortalidade_regiao |>
      dplyr::filter(!is.na(.data$obitos_declarados)) |>
      dplyr::mutate(COD_REGIAO_PLOT = stats::reorder(as.character(.data$COD_REGIAO_INDICADOR), .data$obitos_declarados))

    if (nrow(dados) > 0) {
      p <- ggplot2::ggplot(dados, ggplot2::aes(x = .data$COD_REGIAO_PLOT, y = .data$obitos_declarados)) +
        ggplot2::geom_col() +
        ggplot2::coord_flip() +
        ggplot2::labs(title = "Óbitos declarados por região - preliminar", x = "Região", y = "Óbitos") +
        ggplot2::theme_minimal()
      ggplot2::ggsave(grafico_obitos_regiao, p, width = 9, height = 5, dpi = 120)
      arquivos_graficos <- dplyr::bind_rows(arquivos_graficos, registrar_grafico("Óbitos por região", grafico_obitos_regiao, "gerado"))
    } else {
      arquivos_graficos <- dplyr::bind_rows(arquivos_graficos, registrar_grafico("Óbitos por região", grafico_obitos_regiao, "não gerado: tabela vazia"))
    }
  }, error = function(e) {
    arquivos_graficos <<- dplyr::bind_rows(arquivos_graficos, registrar_grafico("Óbitos por região", grafico_obitos_regiao, paste("erro:", conditionMessage(e))))
  })

  grafico_obitos_idade <- file.path(pasta_graficos, paste0("grafico_obitos_grupo_idade_", id_execucao_indicadores, ".png"))
  tryCatch({
    dados <- dist_obitos_grupo_idade |>
      dplyr::filter(!is.na(.data$CATEGORIA)) |>
      dplyr::mutate(CATEGORIA_PLOT = factor(
        .data$CATEGORIA,
        levels = c("Menor de 1 ano", "1-4", "5-14", "15-24", "25-34", "35-49", "50-59", "60+", "Idade não informada")
      ))

    if (nrow(dados) > 0) {
      p <- ggplot2::ggplot(dados, ggplot2::aes(x = .data$CATEGORIA_PLOT, y = .data$frequencia)) +
        ggplot2::geom_col() +
        ggplot2::labs(title = "Óbitos por grupo de idade - preliminar", x = "Grupo de idade", y = "Óbitos") +
        ggplot2::theme_minimal()
      ggplot2::ggsave(grafico_obitos_idade, p, width = 9, height = 5, dpi = 120)
      arquivos_graficos <- dplyr::bind_rows(arquivos_graficos, registrar_grafico("Óbitos por grupo de idade", grafico_obitos_idade, "gerado"))
    } else {
      arquivos_graficos <- dplyr::bind_rows(arquivos_graficos, registrar_grafico("Óbitos por grupo de idade", grafico_obitos_idade, "não gerado: tabela vazia"))
    }
  }, error = function(e) {
    arquivos_graficos <<- dplyr::bind_rows(arquivos_graficos, registrar_grafico("Óbitos por grupo de idade", grafico_obitos_idade, paste("erro:", conditionMessage(e))))
  })

  grafico_taxa_mortalidade <- file.path(pasta_graficos, paste0("grafico_taxa_mortalidade_bruta_regiao_", id_execucao_indicadores, ".png"))
  tryCatch({
    dados <- indicadores_mortalidade_regiao |>
      dplyr::filter(!is.na(.data$taxa_bruta_mortalidade_por_mil)) |>
      dplyr::mutate(COD_REGIAO_PLOT = stats::reorder(as.character(.data$COD_REGIAO_INDICADOR), .data$taxa_bruta_mortalidade_por_mil))

    if (nrow(dados) > 0) {
      p <- ggplot2::ggplot(dados, ggplot2::aes(x = .data$COD_REGIAO_PLOT, y = .data$taxa_bruta_mortalidade_por_mil)) +
        ggplot2::geom_col() +
        ggplot2::coord_flip() +
        ggplot2::labs(title = "Taxa bruta preliminar de mortalidade por região", x = "Região", y = "Óbitos por mil residentes") +
        ggplot2::theme_minimal()
      ggplot2::ggsave(grafico_taxa_mortalidade, p, width = 9, height = 5, dpi = 120)
      arquivos_graficos <- dplyr::bind_rows(arquivos_graficos, registrar_grafico("Taxa bruta de mortalidade por região", grafico_taxa_mortalidade, "gerado"))
    } else {
      arquivos_graficos <- dplyr::bind_rows(arquivos_graficos, registrar_grafico("Taxa bruta de mortalidade por região", grafico_taxa_mortalidade, "não gerado: denominador populacional ausente ou taxa não calculada"))
    }
  }, error = function(e) {
    arquivos_graficos <<- dplyr::bind_rows(arquivos_graficos, registrar_grafico("Taxa bruta de mortalidade por região", grafico_taxa_mortalidade, paste("erro:", conditionMessage(e))))
  })
} else {
  arquivos_graficos <- data.frame(
    grafico = c("Óbitos por região", "Óbitos por grupo de idade", "Taxa bruta de mortalidade por região"),
    arquivo = NA_character_,
    status = "não gerado: pacote ggplot2 ausente",
    stringsAsFactors = FALSE
  )
}

salvar_csv_seguro(arquivos_graficos, file.path(pasta_ind_mortalidade, paste0("graficos_indicadores_mortalidade_", id_execucao_indicadores, ".csv")))

# ============================================================
# 12. Relatório HTML
# ============================================================

formatar_indicadores_chave_37 <- function(df_pais) {
  campos <- c(
    "obitos_declarados",
    "populacao_residente",
    "taxa_bruta_mortalidade_por_mil",
    "obitos_masculinos",
    "obitos_femininos",
    "obitos_menor_1_ano",
    "obitos_menor_5_anos",
    "obitos_60_mais",
    "obitos_causa_externa",
    "obitos_mulheres_12_49",
    "obitos_maternos_relacionados",
    "indicador_obitos_maternos_por_100mil_mulheres_12_49",
    "idade_media_obito",
    "idade_mediana_obito"
  )

  rotulos <- c(
    "Óbitos declarados",
    "População residente denominadora",
    "Taxa bruta preliminar de mortalidade por mil",
    "Óbitos masculinos",
    "Óbitos femininos",
    "Óbitos de menores de 1 ano",
    "Óbitos de menores de 5 anos",
    "Óbitos de 60 anos ou mais",
    "Óbitos por causa externa declarada",
    "Óbitos de mulheres 12-49 anos",
    "Óbitos maternos relacionados declarados",
    "Indicador por 100 mil mulheres 12-49",
    "Idade média ao óbito",
    "Idade mediana ao óbito"
  )

  valores <- vapply(campos, function(campo) {
    if (campo %in% names(df_pais)) as.numeric(df_pais[[campo]][1]) else NA_real_
  }, numeric(1))

  data.frame(indicador = rotulos, valor = round(valores, 3), stringsAsFactors = FALSE)
}

indicadores_chave_37 <- formatar_indicadores_chave_37(indicadores_mortalidade_pais)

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

corpo_relatorio_37 <- paste0(
  "<h1>RGPH4 - Indicadores preliminares de mortalidade</h1>",
  "<p><strong>ID da execução:</strong> <span class='mono'>", esc_html(id_execucao_indicadores), "</span></p>",
  "<p><strong>Data/hora:</strong> ", esc_html(format(Sys.time(), "%Y-%m-%d %H:%M:%S")), "</p>",
  "<div class='nota'><strong>Aviso metodológico:</strong> Indicadores preliminares, internos e não oficiais. As taxas dependem da disponibilidade da base demográfica do script 33 como denominador. O indicador de óbitos maternos por mulheres 12-49 não substitui a razão de mortalidade materna oficial.</div>",
  "<h2>1. Indicadores-chave - país</h2>", criar_tabela_html(indicadores_chave_37),
  "<h2>2. Diagnóstico da base</h2>", criar_tabela_html(diagnostico_base_mortalidade),
  "<h2>3. Variáveis de mortalidade detectadas</h2>", criar_tabela_html(variaveis_mortalidade_detectadas),
  "<h2>4. Variáveis de mortalidade no agregado detectadas</h2>", criar_tabela_html(variaveis_agregado_mortalidade_detectadas),
  "<h2>5. Indicadores de mortalidade por região</h2>", criar_tabela_html(indicadores_mortalidade_regiao),
  "<h2>6. Indicadores de mortalidade por grupo de idade</h2>", criar_tabela_html(indicadores_mortalidade_grupo_idade),
  "<h2>7. Distribuição dos óbitos por sexo</h2>", criar_tabela_html(dist_obitos_sexo),
  "<h2>8. Distribuição dos óbitos por grupo de idade</h2>", criar_tabela_html(dist_obitos_grupo_idade),
  "<h2>9. Óbitos por causa externa declarada</h2>", criar_tabela_html(dist_obitos_causa_externa),
  "<h2>10. Óbitos maternos declarados entre mulheres 12-49</h2>", criar_tabela_html(dist_obitos_maternos),
  "<h2>11. Indicadores de óbito no agregado</h2>", criar_tabela_html(indicadores_agregados_obito_pais),
  "<h2>12. Gráficos exploratórios</h2>", html_graficos,
  "<h2>13. Arquivos gerados</h2>", criar_tabela_html(dplyr::bind_rows(
    data.frame(produto = "produtos_indicadores_mortalidade_rds", tipo = "rds", arquivo = arquivo_produtos_37_rds, linhas = NA_integer_, colunas = NA_integer_, stringsAsFactors = FALSE),
    arquivos_csv_gerados,
    data.frame(produto = arquivos_graficos$grafico, tipo = "png", arquivo = arquivos_graficos$arquivo, linhas = NA_integer_, colunas = NA_integer_, stringsAsFactors = FALSE)
  )),
  "<div class='rodape'>Relatório gerado automaticamente pelo script 37_calcular_indicadores_mortalidade.R.</div>"
)

arquivo_relatorio_37 <- file.path(pasta_ind_mortalidade, paste0("relatorio_indicadores_mortalidade_", id_execucao_indicadores, ".html"))
gerar_html_simples("RGPH4 - Indicadores preliminares de mortalidade", corpo_relatorio_37, arquivo_relatorio_37)

arquivo_relatorio_37_relatorios <- file.path(pastas_indicadores$relatorios, paste0("relatorio_indicadores_mortalidade_", id_execucao_indicadores, ".html"))
gerar_html_simples("RGPH4 - Indicadores preliminares de mortalidade", corpo_relatorio_37, arquivo_relatorio_37_relatorios)

# ============================================================
# 13. Resumo final
# ============================================================

fim_script_37 <- Sys.time()
duracao_script_37 <- difftime(fim_script_37, inicio_script_37, units = "secs")

resumo_execucao_script_37 <- data.frame(
  id_execucao_indicadores = id_execucao_indicadores,
  script = "37_calcular_indicadores_mortalidade.R",
  inicio = format(inicio_script_37, "%Y-%m-%d %H:%M:%S"),
  fim = format(fim_script_37, "%Y-%m-%d %H:%M:%S"),
  duracao_segundos = as.numeric(duracao_script_37),
  registros_mortalidade = nrow(base_mortalidade),
  obitos_declarados = indicadores_mortalidade_pais$obitos_declarados[1],
  taxa_bruta_mortalidade_por_mil = indicadores_mortalidade_pais$taxa_bruta_mortalidade_por_mil[1],
  obitos_menor_5_anos = indicadores_mortalidade_pais$obitos_menor_5_anos[1],
  obitos_maternos_relacionados = indicadores_mortalidade_pais$obitos_maternos_relacionados[1],
  obitos_causa_externa = indicadores_mortalidade_pais$obitos_causa_externa[1],
  arquivo_produtos_rds = arquivo_produtos_37_rds,
  relatorio_html = arquivo_relatorio_37,
  stringsAsFactors = FALSE
)

salvar_csv_seguro(resumo_execucao_script_37, file.path(pasta_ind_mortalidade, paste0("resumo_execucao_script_37_", id_execucao_indicadores, ".csv")))
salvar_rds_seguro(resumo_execucao_script_37, file.path(pasta_ind_mortalidade, paste0("resumo_execucao_script_37_", id_execucao_indicadores, ".rds")))

cat("\nIndicadores preliminares de mortalidade calculados.\n")
cat("Registros na base de mortalidade:", nrow(base_mortalidade), "\n")
cat("Óbitos declarados:", indicadores_mortalidade_pais$obitos_declarados[1], "\n")
cat("Taxa bruta preliminar de mortalidade por mil:", round(indicadores_mortalidade_pais$taxa_bruta_mortalidade_por_mil[1], 3), "\n")
cat("Óbitos de menores de 5 anos:", indicadores_mortalidade_pais$obitos_menor_5_anos[1], "\n")
cat("Óbitos maternos relacionados declarados:", indicadores_mortalidade_pais$obitos_maternos_relacionados[1], "\n")
cat("Óbitos por causa externa declarada:", indicadores_mortalidade_pais$obitos_causa_externa[1], "\n")
cat("Produtos RDS:", arquivo_produtos_37_rds, "\n")
cat("Relatório HTML:", arquivo_relatorio_37, "\n")
cat("Duração:", round(as.numeric(duracao_script_37), 2), "segundos\n")
cat("============================================================\n")
