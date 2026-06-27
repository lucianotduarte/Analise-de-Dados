# -*- coding: UTF-8 -*-
# ============================================================
# RGPH4 - Etapa 3: Indicadores derivados preliminares
# Script 35: Calcular indicadores preliminares de trabalho
# Arquivo: 35_calcular_indicadores_trabalho.R
# Versão reiniciada e simplificada
# ============================================================
# Objetivo:
# - Carregar a configuração da Etapa 3.
# - Reaproveitar a base individual demográfica preparada pelo script 33.
# - Padronizar apenas as variáveis necessárias para condição de atividade.
# - Calcular indicadores preliminares de população em idade ativa,
#   ocupação, desemprego, força de trabalho, força de trabalho potencial e
#   população fora da força de trabalho.
# - Gerar saídas em RDS, CSV, HTML e gráficos básicos.
#
# Variáveis incluídas neste script:
# - IND0350: trabalhou pelo menos 1 hora no período de referência.
# - IND0361 a IND0369: atividades remuneradas feitas apesar de não ter trabalhado.
# - IND0370: motivo por que não trabalhou.
# - IND0380: procurou trabalho remunerado ou tentou criar negócio.
# - IND0381: disponível para trabalhar imediatamente ou nos próximos 15 dias.
# - IND0390: aceitaria emprego caso fosse proposto.
#
# Variáveis explicitamente excluídas deste script:
# - IND0371: outro motivo por que não trabalhou, texto aberto.
# - IND0400: profissão/ocupação/tarefa principal, texto aberto.
# - IND0410: atividade principal da empresa/negócio, texto aberto.
# - IND0420: estatuto/categoria socioprofissional.
# - IND0430: setor institucional/natureza da empresa/negócio.
# - IND0440: rendimento bruto mensal em dinheiro.
# - IND0450: faixa de rendimento bruto mensal.
#
# Observação metodológica:
# Os indicadores produzidos neste script são preliminares, internos e não oficiais.
# Eles servem para controle de qualidade, avaliação da coleta, sala de veille e
# coordenação técnica. Não substituem os resultados finais editados e imputados.
# ============================================================

options(stringsAsFactors = FALSE, scipen = 999, encoding = "UTF-8", warn = 1)

inicio_script_35 <- Sys.time()

cat("============================================================
")
cat("RGPH4 - Etapa 3: Script 35 - Indicadores de trabalho
")
cat("Início:", format(inicio_script_35, "%Y-%m-%d %H:%M:%S"), "
")
cat("============================================================

")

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
  
  cat("Carregando configuração pelo script 31:
", script_31, "

")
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

pacotes_obrigatorios_35 <- c("dplyr", "readr", "stringr", "tidyr")
pacotes_ausentes_35 <- pacotes_obrigatorios_35[
  !vapply(pacotes_obrigatorios_35, requireNamespace, logical(1), quietly = TRUE)
]

if (length(pacotes_ausentes_35) > 0) {
  stop(
    "Pacotes obrigatórios ausentes para o script 35: ",
    paste(pacotes_ausentes_35, collapse = ", "),
    ". Instale com install.packages(c(",
    paste(sprintf('"%s"', pacotes_ausentes_35), collapse = ", "),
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
if (usar_ggplot2) {
  suppressPackageStartupMessages(library(ggplot2))
}

# ============================================================
# 3. Funções auxiliares específicas do script 35
# ============================================================

remover_acentos_35 <- function(x) {
  x <- as.character(x)
  y <- suppressWarnings(iconv(x, from = "", to = "ASCII//TRANSLIT"))
  y[is.na(y)] <- x[is.na(y)]
  y
}

normalizar_categoria_35 <- function(x) {
  x <- as.character(x)
  x <- remover_acentos_35(x)
  x <- toupper(trimws(x))
  x <- gsub("[[:space:]]+", "_", x)
  x <- gsub("[^A-Z0-9_]+", "_", x)
  x <- gsub("_+", "_", x)
  x <- gsub("^_|_$", "", x)
  x[x == "" | is.na(x)] <- NA_character_
  x
}

valor_vazio_35 <- function(x) {
  is.na(x) | trimws(as.character(x)) == ""
}

como_numero_35 <- function(x) {
  if (is.numeric(x)) return(x)
  x <- as.character(x)
  x <- gsub(",", ".", x, fixed = TRUE)
  suppressWarnings(as.numeric(x))
}

safe_div <- function(num, den, mult = 1) {
  num <- as.numeric(num)
  den <- as.numeric(den)
  ifelse(!is.na(den) & den > 0, (num / den) * mult, NA_real_)
}

coalesce_colunas_35 <- function(df, candidatas, padrao = NA_character_) {
  candidatas <- candidatas[candidatas %in% names(df)]
  
  if (length(candidatas) == 0) {
    return(rep(padrao, nrow(df)))
  }
  
  x <- as.character(df[[candidatas[1]]])
  
  if (length(candidatas) > 1) {
    for (col in candidatas[-1]) {
      vazio <- valor_vazio_35(x)
      x[vazio] <- as.character(df[[col]][vazio])
    }
  }
  
  x[valor_vazio_35(x)] <- NA_character_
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

# ============================================================
# 4. Carregar base individual para indicadores de trabalho
# ============================================================

carregar_base_individuos_para_trabalho <- function() {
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
    cat("Carregando base individual a partir dos produtos do script 33:
", arquivo_produtos_33, "

")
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
    cat("Carregando base individual demográfica do script 33:
", arquivo_base_33, "

")
    return(as.data.frame(readRDS(arquivo_base_33), stringsAsFactors = FALSE))
  }
  
  arquivo_bases_32 <- mais_recente(c(
    file.path(pastas_indicadores$bases_analiticas, "bases_indicadores_atual.rds"),
    file.path(pastas_indicadores$bases_analiticas, "bases_analiticas_indicadores_atual.rds"),
    localizar_arquivo_mais_recente(
      pastas_indicadores$bases_analiticas,
      "^(bases_indicadores|bases_analiticas_indicadores).*[.]rds$"
    )
  ))
  
  if (!is.na(arquivo_bases_32) && file.exists(arquivo_bases_32)) {
    cat("Carregando base individual a partir das bases analíticas do script 32:
", arquivo_bases_32, "

")
    bases <- readRDS(arquivo_bases_32)
    if (is.list(bases)) {
      candidatos <- c("individuo", "individuos", "base_individuos_indicadores", "base_individuo_indicadores", "pessoas", "pessoa")
      nome <- candidatos[candidatos %in% names(bases)][1]
      if (!is.na(nome) && length(nome) > 0) {
        return(as.data.frame(bases[[nome]], stringsAsFactors = FALSE))
      }
    }
  }
  
  stop(
    "Não foi possível localizar a base individual para indicadores de trabalho. ",
    "Execute antes os scripts 32 e 33.",
    call. = FALSE
  )
}

base_individuos_trabalho <- carregar_base_individuos_para_trabalho()
if (nrow(base_individuos_trabalho) == 0) stop("A base individual carregada está vazia.", call. = FALSE)

# ============================================================
# 5. Variáveis candidatas e recodificações de trabalho
# ============================================================

candidatas_basicas <- list(
  idade = c("IDADE_INDICADOR", "IDADE_INDICADORES", "IDADE_BASE_PAD", "IDADE_CALCULADA", "IDADE_POR_DATA_PLAUSIBILIDADE", "IDADE", "IND0082", "IND0081"),
  sexo = c("SEXO_INDICADOR", "SEXO_PAD", "SEXO", "IND003"),
  condicao_populacao = c("CONDICAO_POPULACAO_INDICADOR", "CONDICAO_RESIDENCIA_INDICADOR", "TIPO_POPULACAO", "TIPO_RESIDENTE"),
  cod_regiao = c("COD_REGIAO_INDICADOR", "COD_REGIAO_PAD", "COD_REGIAO", "REGIAO"),
  cod_setor = c("COD_SETOR_INDICADOR", "COD_SETOR_PAD", "COD_SETOR", "SETOR"),
  cod_dr = c("COD_DR_INDICADOR", "COD_DR_PAD", "COD_DR", "DR"),
  meio = c("MEIO_INDICADOR", "MEIO_PAD", "URBANO_RURAL", "MEIO", "MILIEU")
)

candidatas_trabalho <- list(
  trabalhou_1h = c("TRABALHOU_1H_INDICADOR", "TRABALHOU_INDICADOR", "IND0350"),
  atividade_remunerada_1 = c("IND0361"),
  atividade_remunerada_2 = c("IND0362"),
  atividade_remunerada_3 = c("IND0363"),
  atividade_remunerada_4 = c("IND0364"),
  atividade_remunerada_5 = c("IND0365"),
  atividade_remunerada_6 = c("IND0366"),
  atividade_remunerada_7 = c("IND0367"),
  atividade_remunerada_8 = c("IND0368"),
  atividade_remunerada_9 = c("IND0369"),
  motivo_nao_trabalhou = c("MOTIVO_NAO_TRABALHOU_INDICADOR", "IND0370"),
  procurou_trabalho = c("PROCUROU_TRABALHO_INDICADOR", "IND0380"),
  disponivel_trabalho = c("DISPONIVEL_TRABALHO_INDICADOR", "IND0381"),
  aceitaria_emprego = c("ACEITARIA_EMPREGO_INDICADOR", "IND0390")
)

recodificar_sim_nao <- function(x) {
  y <- normalizar_categoria_35(x)
  dplyr::case_when(
    y %in% c("1", "SIM", "S", "YES", "Y") ~ "Sim",
    y %in% c("2", "NAO", "N", "NO") ~ "Não",
    y %in% c("8", "9", "88", "99", "NAO_SABE", "IGNORADO", "NAO_DECLARADO", "SEM_INFORMACAO") ~ "Não informado",
    is.na(y) ~ "Não informado",
    TRUE ~ "Outro/ignorado"
  )
}

recodificar_sim_nao_disponibilidade <- function(x) {
  y <- normalizar_categoria_35(x)
  dplyr::case_when(
    y %in% c("1", "SIM", "S") ~ "Sim",
    y %in% c("2", "NAO", "N") ~ "Não",
    y %in% c("3", "8", "9", "88", "99", "NAO_SABE", "IGNORADO", "NAO_DECLARADO") ~ "Não informado",
    is.na(y) ~ "Não informado",
    TRUE ~ "Outro/ignorado"
  )
}

recodificar_motivo_nao_trabalhou <- function(x) {
  y <- normalizar_categoria_35(x)
  dplyr::case_when(
    y %in% c("1") ~ "Férias",
    y %in% c("2") ~ "Doença ou acidente",
    y %in% c("3") ~ "Licença de maternidade/paternidade",
    y %in% c("4") ~ "Suspensão/licença temporária",
    y %in% c("5") ~ "Greve",
    y %in% c("6") ~ "Formação ou estágio",
    y %in% c("7") ~ "Trabalho temporário/sazonal",
    y %in% c("8") ~ "Fim da campanha/estação agrícola",
    y %in% c("9") ~ "Fim do contrato",
    y %in% c("10") ~ "Inicia novo/primeiro emprego em breve",
    y %in% c("11") ~ "Estudante/aluno",
    y %in% c("12") ~ "Reformado/idoso",
    y %in% c("13") ~ "Deficiência/incapacidade",
    y %in% c("14") ~ "Não precisa ou não quer trabalhar",
    y %in% c("15") ~ "Menor de idade",
    y %in% c("96") ~ "Outro",
    y %in% c("88", "99", "NAO_SABE", "IGNORADO", "NAO_DECLARADO") ~ "Não informado",
    is.na(y) ~ "Não informado",
    TRUE ~ paste0("Outro/valor original: ", as.character(x))
  )
}

recodificar_sexo_35 <- function(x) {
  y <- normalizar_categoria_35(x)
  dplyr::case_when(
    y %in% c("1", "M", "MASC", "MASCULINO", "HOMEM", "H") ~ "Masculino",
    y %in% c("2", "F", "FEM", "FEMININO", "MULHER") ~ "Feminino",
    is.na(y) ~ "Não informado",
    TRUE ~ "Outro/ignorado"
  )
}

recodificar_condicao_pop_35 <- function(x) {
  y <- normalizar_categoria_35(x)
  dplyr::case_when(
    y %in% c("RESIDENTE_PRESENTE", "PRESENTE", "RP", "1_RESIDENTE_PRESENTE") ~ "Residente presente",
    y %in% c("RESIDENTE_AUSENTE", "AUSENTE", "RA", "2_RESIDENTE_AUSENTE") ~ "Residente ausente",
    y %in% c("RESIDENTE_PRESENCA_NAO_INFORMADA", "RESIDENTE", "RESIDENTE_HABITUAL") ~ "Residente - presença não informada",
    y %in% c("VISITANTE", "NAO_RESIDENTE", "V", "3_VISITANTE") ~ "Visitante",
    is.na(y) ~ "Não classificado",
    TRUE ~ as.character(x)
  )
}

# ============================================================
# 6. Preparar base individual de trabalho
# ============================================================

base_individuos_trabalho$IDADE_INDICADOR <- como_numero_35(coalesce_colunas_35(base_individuos_trabalho, candidatas_basicas$idade))
base_individuos_trabalho$SEXO_INDICADOR <- recodificar_sexo_35(coalesce_colunas_35(base_individuos_trabalho, candidatas_basicas$sexo))
base_individuos_trabalho$CONDICAO_POPULACAO_INDICADOR <- recodificar_condicao_pop_35(coalesce_colunas_35(base_individuos_trabalho, candidatas_basicas$condicao_populacao))
base_individuos_trabalho$COD_REGIAO_INDICADOR <- coalesce_colunas_35(base_individuos_trabalho, candidatas_basicas$cod_regiao, "Não informado")
base_individuos_trabalho$COD_SETOR_INDICADOR <- coalesce_colunas_35(base_individuos_trabalho, candidatas_basicas$cod_setor, "Não informado")
base_individuos_trabalho$COD_DR_INDICADOR <- coalesce_colunas_35(base_individuos_trabalho, candidatas_basicas$cod_dr, "Não informado")
base_individuos_trabalho$MEIO_INDICADOR <- coalesce_colunas_35(base_individuos_trabalho, candidatas_basicas$meio, "Não informado")

base_individuos_trabalho$TRABALHOU_1H_INDICADOR <- recodificar_sim_nao(coalesce_colunas_35(base_individuos_trabalho, candidatas_trabalho$trabalhou_1h))
base_individuos_trabalho$ATIV_REMUNERADA_1_INDICADOR <- recodificar_sim_nao(coalesce_colunas_35(base_individuos_trabalho, candidatas_trabalho$atividade_remunerada_1))
base_individuos_trabalho$ATIV_REMUNERADA_2_INDICADOR <- recodificar_sim_nao(coalesce_colunas_35(base_individuos_trabalho, candidatas_trabalho$atividade_remunerada_2))
base_individuos_trabalho$ATIV_REMUNERADA_3_INDICADOR <- recodificar_sim_nao(coalesce_colunas_35(base_individuos_trabalho, candidatas_trabalho$atividade_remunerada_3))
base_individuos_trabalho$ATIV_REMUNERADA_4_INDICADOR <- recodificar_sim_nao(coalesce_colunas_35(base_individuos_trabalho, candidatas_trabalho$atividade_remunerada_4))
base_individuos_trabalho$ATIV_REMUNERADA_5_INDICADOR <- recodificar_sim_nao(coalesce_colunas_35(base_individuos_trabalho, candidatas_trabalho$atividade_remunerada_5))
base_individuos_trabalho$ATIV_REMUNERADA_6_INDICADOR <- recodificar_sim_nao(coalesce_colunas_35(base_individuos_trabalho, candidatas_trabalho$atividade_remunerada_6))
base_individuos_trabalho$ATIV_REMUNERADA_7_INDICADOR <- recodificar_sim_nao(coalesce_colunas_35(base_individuos_trabalho, candidatas_trabalho$atividade_remunerada_7))
base_individuos_trabalho$ATIV_REMUNERADA_8_INDICADOR <- recodificar_sim_nao(coalesce_colunas_35(base_individuos_trabalho, candidatas_trabalho$atividade_remunerada_8))
base_individuos_trabalho$ATIV_REMUNERADA_9_INDICADOR <- recodificar_sim_nao(coalesce_colunas_35(base_individuos_trabalho, candidatas_trabalho$atividade_remunerada_9))

cols_atividades_remuneradas <- c(
  "ATIV_REMUNERADA_1_INDICADOR",
  "ATIV_REMUNERADA_2_INDICADOR",
  "ATIV_REMUNERADA_3_INDICADOR",
  "ATIV_REMUNERADA_4_INDICADOR",
  "ATIV_REMUNERADA_5_INDICADOR",
  "ATIV_REMUNERADA_6_INDICADOR",
  "ATIV_REMUNERADA_7_INDICADOR",
  "ATIV_REMUNERADA_8_INDICADOR",
  "ATIV_REMUNERADA_9_INDICADOR"
)

base_individuos_trabalho$FLAG_ATIVIDADE_REMUNERADA_IN81 <- apply(
  base_individuos_trabalho[, cols_atividades_remuneradas, drop = FALSE],
  1,
  function(x) any(x == "Sim", na.rm = TRUE)
)

base_individuos_trabalho$MOTIVO_NAO_TRABALHOU_CODIGO <- como_numero_35(coalesce_colunas_35(base_individuos_trabalho, candidatas_trabalho$motivo_nao_trabalhou))
base_individuos_trabalho$MOTIVO_NAO_TRABALHOU_INDICADOR <- recodificar_motivo_nao_trabalhou(coalesce_colunas_35(base_individuos_trabalho, candidatas_trabalho$motivo_nao_trabalhou))
base_individuos_trabalho$PROCUROU_TRABALHO_INDICADOR <- recodificar_sim_nao(coalesce_colunas_35(base_individuos_trabalho, candidatas_trabalho$procurou_trabalho))
base_individuos_trabalho$DISPONIVEL_TRABALHO_INDICADOR <- recodificar_sim_nao_disponibilidade(coalesce_colunas_35(base_individuos_trabalho, candidatas_trabalho$disponivel_trabalho))
base_individuos_trabalho$ACEITARIA_EMPREGO_INDICADOR <- recodificar_sim_nao_disponibilidade(coalesce_colunas_35(base_individuos_trabalho, candidatas_trabalho$aceitaria_emprego))

idade_minima_trabalho <- if (!is.null(parametros_indicadores$idade_minima_trabalho)) parametros_indicadores$idade_minima_trabalho else 10
idade_minima_pia <- if (!is.null(parametros_indicadores$idade_minima_pia)) parametros_indicadores$idade_minima_pia else 15

base_individuos_trabalho$FLAG_RESIDENTE <- base_individuos_trabalho$CONDICAO_POPULACAO_INDICADOR %in% c("Residente presente", "Residente ausente", "Residente - presença não informada")
base_individuos_trabalho$FLAG_IDADE_VALIDA <- !is.na(base_individuos_trabalho$IDADE_INDICADOR) & base_individuos_trabalho$IDADE_INDICADOR >= 0 & base_individuos_trabalho$IDADE_INDICADOR <= 130
base_individuos_trabalho$FLAG_UNIVERSO_TRABALHO_10_MAIS <- base_individuos_trabalho$FLAG_IDADE_VALIDA & base_individuos_trabalho$IDADE_INDICADOR >= idade_minima_trabalho
base_individuos_trabalho$FLAG_PIA_15_MAIS <- base_individuos_trabalho$FLAG_IDADE_VALIDA & base_individuos_trabalho$IDADE_INDICADOR >= idade_minima_pia
base_individuos_trabalho$FLAG_15_24 <- base_individuos_trabalho$FLAG_IDADE_VALIDA & base_individuos_trabalho$IDADE_INDICADOR >= 15 & base_individuos_trabalho$IDADE_INDICADOR <= 24
base_individuos_trabalho$FLAG_15_64 <- base_individuos_trabalho$FLAG_IDADE_VALIDA & base_individuos_trabalho$IDADE_INDICADOR >= 15 & base_individuos_trabalho$IDADE_INDICADOR <= 64
base_individuos_trabalho$FLAG_25_59 <- base_individuos_trabalho$FLAG_IDADE_VALIDA & base_individuos_trabalho$IDADE_INDICADOR >= 25 & base_individuos_trabalho$IDADE_INDICADOR <= 59
base_individuos_trabalho$FLAG_60_MAIS <- base_individuos_trabalho$FLAG_IDADE_VALIDA & base_individuos_trabalho$IDADE_INDICADOR >= 60

motivos_ausencia_ocupado <- c(1, 2, 3, 4, 5, 6)

base_individuos_trabalho$FLAG_OCUPADO_DERIVADO <-
  base_individuos_trabalho$TRABALHOU_1H_INDICADOR == "Sim" |
  base_individuos_trabalho$FLAG_ATIVIDADE_REMUNERADA_IN81 |
  base_individuos_trabalho$MOTIVO_NAO_TRABALHOU_CODIGO %in% motivos_ausencia_ocupado

base_individuos_trabalho$FLAG_DESEMPREGADO_DERIVADO <-
  !base_individuos_trabalho$FLAG_OCUPADO_DERIVADO &
  base_individuos_trabalho$PROCUROU_TRABALHO_INDICADOR == "Sim" &
  base_individuos_trabalho$DISPONIVEL_TRABALHO_INDICADOR == "Sim"

base_individuos_trabalho$FLAG_FORA_FORCA_DERIVADO <-
  !base_individuos_trabalho$FLAG_OCUPADO_DERIVADO &
  !base_individuos_trabalho$FLAG_DESEMPREGADO_DERIVADO &
  base_individuos_trabalho$PROCUROU_TRABALHO_INDICADOR == "Não"

base_individuos_trabalho$FLAG_FORCA_TRABALHO_POTENCIAL <-
  !base_individuos_trabalho$FLAG_OCUPADO_DERIVADO &
  !base_individuos_trabalho$FLAG_DESEMPREGADO_DERIVADO &
  base_individuos_trabalho$ACEITARIA_EMPREGO_INDICADOR == "Sim"

base_individuos_trabalho$CONDICAO_ATIVIDADE_INDICADOR <- dplyr::case_when(
  base_individuos_trabalho$FLAG_OCUPADO_DERIVADO ~ "Ocupado",
  base_individuos_trabalho$FLAG_DESEMPREGADO_DERIVADO ~ "Desempregado",
  base_individuos_trabalho$FLAG_FORA_FORCA_DERIVADO ~ "Fora da força de trabalho",
  base_individuos_trabalho$FLAG_FORCA_TRABALHO_POTENCIAL ~ "Força de trabalho potencial",
  TRUE ~ "Não classificado"
)

base_individuos_trabalho$FLAG_OCUPADO <- base_individuos_trabalho$CONDICAO_ATIVIDADE_INDICADOR == "Ocupado"
base_individuos_trabalho$FLAG_DESEMPREGADO <- base_individuos_trabalho$CONDICAO_ATIVIDADE_INDICADOR == "Desempregado"
base_individuos_trabalho$FLAG_FORA_FORCA_TRABALHO <- base_individuos_trabalho$CONDICAO_ATIVIDADE_INDICADOR == "Fora da força de trabalho"
base_individuos_trabalho$FLAG_FORCA_TRABALHO_POTENCIAL_FINAL <- base_individuos_trabalho$CONDICAO_ATIVIDADE_INDICADOR == "Força de trabalho potencial"
base_individuos_trabalho$FLAG_FORCA_TRABALHO <- base_individuos_trabalho$FLAG_OCUPADO | base_individuos_trabalho$FLAG_DESEMPREGADO
base_individuos_trabalho$FLAG_CONDICAO_ATIVIDADE_CLASSIFICADA <- base_individuos_trabalho$CONDICAO_ATIVIDADE_INDICADOR %in% c("Ocupado", "Desempregado", "Fora da força de trabalho", "Força de trabalho potencial")

base_individuos_trabalho$GRUPO_IDADE_TRABALHO <- dplyr::case_when(
  base_individuos_trabalho$FLAG_IDADE_VALIDA & base_individuos_trabalho$IDADE_INDICADOR >= 10 & base_individuos_trabalho$IDADE_INDICADOR <= 14 ~ "10-14",
  base_individuos_trabalho$FLAG_15_24 ~ "15-24",
  base_individuos_trabalho$FLAG_25_59 ~ "25-59",
  base_individuos_trabalho$FLAG_60_MAIS ~ "60+",
  TRUE ~ "Fora do universo/idade não informada"
)

# ============================================================
# 7. Diagnóstico de variáveis de trabalho encontradas
# ============================================================

variaveis_trabalho_detectadas <- data.frame(
  bloco = names(candidatas_trabalho),
  variaveis_encontradas = vapply(candidatas_trabalho, function(v) {
    enc <- v[v %in% names(base_individuos_trabalho)]
    if (length(enc) == 0) "Nenhuma" else paste(enc, collapse = "; ")
  }, character(1)),
  primeira_usada = vapply(candidatas_trabalho, function(v) {
    enc <- v[v %in% names(base_individuos_trabalho)]
    if (length(enc) == 0) NA_character_ else enc[1]
  }, character(1)),
  stringsAsFactors = FALSE
)

# ============================================================
# 8. Funções de cálculo dos indicadores de trabalho
# ============================================================

calcular_metricas_trabalho <- function(df, grupo_cols = NULL, nivel = "País") {
  df <- df |> dplyr::filter(.data$FLAG_RESIDENTE)
  grupo_cols <- if (is.null(grupo_cols)) character() else grupo_cols[grupo_cols %in% names(df)]
  
  sumarizar <- function(data) {
    data |>
      dplyr::summarise(
        populacao_residente = dplyr::n(),
        residentes_idade_valida = sum(.data$FLAG_IDADE_VALIDA, na.rm = TRUE),
        pop_universo_trabalho_10_mais = sum(.data$FLAG_UNIVERSO_TRABALHO_10_MAIS, na.rm = TRUE),
        pop_pia_15_mais = sum(.data$FLAG_PIA_15_MAIS, na.rm = TRUE),
        pop_15_24 = sum(.data$FLAG_15_24, na.rm = TRUE),
        pop_15_64 = sum(.data$FLAG_15_64, na.rm = TRUE),
        condicao_classificada_10_mais = sum(.data$FLAG_UNIVERSO_TRABALHO_10_MAIS & .data$FLAG_CONDICAO_ATIVIDADE_CLASSIFICADA, na.rm = TRUE),
        ocupados_10_mais = sum(.data$FLAG_UNIVERSO_TRABALHO_10_MAIS & .data$FLAG_OCUPADO, na.rm = TRUE),
        desempregados_10_mais = sum(.data$FLAG_UNIVERSO_TRABALHO_10_MAIS & .data$FLAG_DESEMPREGADO, na.rm = TRUE),
        fora_forca_10_mais = sum(.data$FLAG_UNIVERSO_TRABALHO_10_MAIS & .data$FLAG_FORA_FORCA_TRABALHO, na.rm = TRUE),
        forca_potencial_10_mais = sum(.data$FLAG_UNIVERSO_TRABALHO_10_MAIS & .data$FLAG_FORCA_TRABALHO_POTENCIAL_FINAL, na.rm = TRUE),
        forca_trabalho_10_mais = sum(.data$FLAG_UNIVERSO_TRABALHO_10_MAIS & .data$FLAG_FORCA_TRABALHO, na.rm = TRUE),
        condicao_classificada_15_mais = sum(.data$FLAG_PIA_15_MAIS & .data$FLAG_CONDICAO_ATIVIDADE_CLASSIFICADA, na.rm = TRUE),
        ocupados_15_mais = sum(.data$FLAG_PIA_15_MAIS & .data$FLAG_OCUPADO, na.rm = TRUE),
        desempregados_15_mais = sum(.data$FLAG_PIA_15_MAIS & .data$FLAG_DESEMPREGADO, na.rm = TRUE),
        fora_forca_15_mais = sum(.data$FLAG_PIA_15_MAIS & .data$FLAG_FORA_FORCA_TRABALHO, na.rm = TRUE),
        forca_potencial_15_mais = sum(.data$FLAG_PIA_15_MAIS & .data$FLAG_FORCA_TRABALHO_POTENCIAL_FINAL, na.rm = TRUE),
        forca_trabalho_15_mais = sum(.data$FLAG_PIA_15_MAIS & .data$FLAG_FORCA_TRABALHO, na.rm = TRUE),
        ocupados_15_24 = sum(.data$FLAG_15_24 & .data$FLAG_OCUPADO, na.rm = TRUE),
        desempregados_15_24 = sum(.data$FLAG_15_24 & .data$FLAG_DESEMPREGADO, na.rm = TRUE),
        forca_trabalho_15_24 = sum(.data$FLAG_15_24 & .data$FLAG_FORCA_TRABALHO, na.rm = TRUE),
        ocupados_15_64 = sum(.data$FLAG_15_64 & .data$FLAG_OCUPADO, na.rm = TRUE),
        desempregados_15_64 = sum(.data$FLAG_15_64 & .data$FLAG_DESEMPREGADO, na.rm = TRUE),
        forca_trabalho_15_64 = sum(.data$FLAG_15_64 & .data$FLAG_FORCA_TRABALHO, na.rm = TRUE),
        .groups = "drop"
      )
  }
  
  if (length(grupo_cols) == 0) {
    out <- sumarizar(df) |> dplyr::mutate(nivel_agregacao = nivel, .before = 1)
  } else {
    out <- df |>
      dplyr::group_by(dplyr::across(dplyr::all_of(grupo_cols))) |>
      sumarizar() |>
      dplyr::mutate(nivel_agregacao = nivel, .before = 1)
  }
  
  out |>
    dplyr::mutate(
      taxa_atividade_10_mais = safe_div(.data$forca_trabalho_10_mais, .data$pop_universo_trabalho_10_mais, 100),
      taxa_ocupacao_10_mais = safe_div(.data$ocupados_10_mais, .data$pop_universo_trabalho_10_mais, 100),
      taxa_desemprego_10_mais = safe_div(.data$desempregados_10_mais, .data$forca_trabalho_10_mais, 100),
      prop_fora_forca_10_mais = safe_div(.data$fora_forca_10_mais, .data$pop_universo_trabalho_10_mais, 100),
      prop_forca_potencial_10_mais = safe_div(.data$forca_potencial_10_mais, .data$pop_universo_trabalho_10_mais, 100),
      taxa_atividade_15_mais = safe_div(.data$forca_trabalho_15_mais, .data$pop_pia_15_mais, 100),
      taxa_ocupacao_15_mais = safe_div(.data$ocupados_15_mais, .data$pop_pia_15_mais, 100),
      taxa_desemprego_15_mais = safe_div(.data$desempregados_15_mais, .data$forca_trabalho_15_mais, 100),
      prop_fora_forca_15_mais = safe_div(.data$fora_forca_15_mais, .data$pop_pia_15_mais, 100),
      prop_forca_potencial_15_mais = safe_div(.data$forca_potencial_15_mais, .data$pop_pia_15_mais, 100),
      taxa_desemprego_15_24 = safe_div(.data$desempregados_15_24, .data$forca_trabalho_15_24, 100),
      taxa_ocupacao_15_24 = safe_div(.data$ocupados_15_24, .data$pop_15_24, 100),
      taxa_desemprego_15_64 = safe_div(.data$desempregados_15_64, .data$forca_trabalho_15_64, 100),
      taxa_ocupacao_15_64 = safe_div(.data$ocupados_15_64, .data$pop_15_64, 100),
      prop_condicao_classificada_10_mais = safe_div(.data$condicao_classificada_10_mais, .data$pop_universo_trabalho_10_mais, 100),
      prop_condicao_classificada_15_mais = safe_div(.data$condicao_classificada_15_mais, .data$pop_pia_15_mais, 100),
      tipo_resultado = "Preliminar - não oficial"
    )
}

calcular_distribuicao_trabalho <- function(df, grupo_cols = NULL, var, nivel, filtro_logico = NULL) {
  if (!var %in% names(df)) return(data.frame())
  
  df_res <- df |> dplyr::filter(.data$FLAG_RESIDENTE)
  if (!is.null(filtro_logico)) df_res <- df_res[filtro_logico(df_res), , drop = FALSE]
  
  df_res <- df_res |> dplyr::mutate(CATEGORIA = as.character(.data[[var]]))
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

# ============================================================
# 9. Calcular produtos
# ============================================================

indicadores_trabalho_pais <- calcular_metricas_trabalho(base_individuos_trabalho, NULL, "País")
indicadores_trabalho_regiao <- calcular_metricas_trabalho(base_individuos_trabalho, c("COD_REGIAO_INDICADOR"), "Região")
indicadores_trabalho_setor <- calcular_metricas_trabalho(base_individuos_trabalho, c("COD_REGIAO_INDICADOR", "COD_SETOR_INDICADOR"), "Setor")
indicadores_trabalho_dr <- calcular_metricas_trabalho(base_individuos_trabalho, c("COD_REGIAO_INDICADOR", "COD_SETOR_INDICADOR", "COD_DR_INDICADOR"), "DR")
indicadores_trabalho_meio <- calcular_metricas_trabalho(base_individuos_trabalho, c("MEIO_INDICADOR"), "Meio urbano/rural")
indicadores_trabalho_sexo <- calcular_metricas_trabalho(base_individuos_trabalho, c("SEXO_INDICADOR"), "Sexo")
indicadores_trabalho_grupo_idade <- calcular_metricas_trabalho(base_individuos_trabalho, c("GRUPO_IDADE_TRABALHO"), "Grupo de idade de trabalho")
indicadores_trabalho_regiao_sexo <- calcular_metricas_trabalho(base_individuos_trabalho, c("COD_REGIAO_INDICADOR", "SEXO_INDICADOR"), "Região x sexo")

indicadores_trabalho_consolidados <- dplyr::bind_rows(
  indicadores_trabalho_pais,
  indicadores_trabalho_regiao,
  indicadores_trabalho_setor,
  indicadores_trabalho_dr,
  indicadores_trabalho_meio,
  indicadores_trabalho_sexo,
  indicadores_trabalho_grupo_idade,
  indicadores_trabalho_regiao_sexo
)

dist_condicao_atividade_15_mais_pais <- calcular_distribuicao_trabalho(
  base_individuos_trabalho,
  NULL,
  "CONDICAO_ATIVIDADE_INDICADOR",
  "País - 15+",
  function(d) d$FLAG_PIA_15_MAIS
)

dist_condicao_atividade_15_mais_regiao <- calcular_distribuicao_trabalho(
  base_individuos_trabalho,
  c("COD_REGIAO_INDICADOR"),
  "CONDICAO_ATIVIDADE_INDICADOR",
  "Região - 15+",
  function(d) d$FLAG_PIA_15_MAIS
)

dist_condicao_atividade_grupo_idade <- calcular_distribuicao_trabalho(
  base_individuos_trabalho,
  c("GRUPO_IDADE_TRABALHO"),
  "CONDICAO_ATIVIDADE_INDICADOR",
  "Grupo de idade de trabalho",
  function(d) d$FLAG_UNIVERSO_TRABALHO_10_MAIS
)

dist_motivo_nao_trabalhou_15_mais <- calcular_distribuicao_trabalho(
  base_individuos_trabalho,
  NULL,
  "MOTIVO_NAO_TRABALHOU_INDICADOR",
  "Motivo por que não trabalhou - 15+",
  function(d) d$FLAG_PIA_15_MAIS & !d$FLAG_OCUPADO
)

diagnostico_base_trabalho <- data.frame(
  indicador = c(
    "Registros na base individual de trabalho",
    "População residente preliminar",
    "Residentes com idade válida",
    "Residentes no universo de trabalho 10+",
    "Residentes na PIA 15+",
    "PIA 15+ com condição de atividade classificada",
    "PIA 15+ sem condição de atividade classificada",
    "PIA 15+ ocupada",
    "PIA 15+ desempregada",
    "PIA 15+ fora da força de trabalho",
    "PIA 15+ em força de trabalho potencial"
  ),
  valor = c(
    nrow(base_individuos_trabalho),
    sum(base_individuos_trabalho$FLAG_RESIDENTE, na.rm = TRUE),
    sum(base_individuos_trabalho$FLAG_RESIDENTE & base_individuos_trabalho$FLAG_IDADE_VALIDA, na.rm = TRUE),
    sum(base_individuos_trabalho$FLAG_RESIDENTE & base_individuos_trabalho$FLAG_UNIVERSO_TRABALHO_10_MAIS, na.rm = TRUE),
    sum(base_individuos_trabalho$FLAG_RESIDENTE & base_individuos_trabalho$FLAG_PIA_15_MAIS, na.rm = TRUE),
    sum(base_individuos_trabalho$FLAG_RESIDENTE & base_individuos_trabalho$FLAG_PIA_15_MAIS & base_individuos_trabalho$FLAG_CONDICAO_ATIVIDADE_CLASSIFICADA, na.rm = TRUE),
    sum(base_individuos_trabalho$FLAG_RESIDENTE & base_individuos_trabalho$FLAG_PIA_15_MAIS & !base_individuos_trabalho$FLAG_CONDICAO_ATIVIDADE_CLASSIFICADA, na.rm = TRUE),
    sum(base_individuos_trabalho$FLAG_RESIDENTE & base_individuos_trabalho$FLAG_PIA_15_MAIS & base_individuos_trabalho$FLAG_OCUPADO, na.rm = TRUE),
    sum(base_individuos_trabalho$FLAG_RESIDENTE & base_individuos_trabalho$FLAG_PIA_15_MAIS & base_individuos_trabalho$FLAG_DESEMPREGADO, na.rm = TRUE),
    sum(base_individuos_trabalho$FLAG_RESIDENTE & base_individuos_trabalho$FLAG_PIA_15_MAIS & base_individuos_trabalho$FLAG_FORA_FORCA_TRABALHO, na.rm = TRUE),
    sum(base_individuos_trabalho$FLAG_RESIDENTE & base_individuos_trabalho$FLAG_PIA_15_MAIS & base_individuos_trabalho$FLAG_FORCA_TRABALHO_POTENCIAL_FINAL, na.rm = TRUE)
  ),
  stringsAsFactors = FALSE
) |>
  dplyr::mutate(
    percentual_sobre_base = safe_div(.data$valor, nrow(base_individuos_trabalho), 100),
    tipo_resultado = "Diagnóstico preliminar"
  )

# ============================================================
# 10. Salvar produtos
# ============================================================

produtos_trabalho <- list(
  base_individuos_trabalho = base_individuos_trabalho,
  variaveis_trabalho_detectadas = variaveis_trabalho_detectadas,
  diagnostico_base_trabalho = diagnostico_base_trabalho,
  indicadores_trabalho_pais = indicadores_trabalho_pais,
  indicadores_trabalho_regiao = indicadores_trabalho_regiao,
  indicadores_trabalho_setor = indicadores_trabalho_setor,
  indicadores_trabalho_dr = indicadores_trabalho_dr,
  indicadores_trabalho_meio = indicadores_trabalho_meio,
  indicadores_trabalho_sexo = indicadores_trabalho_sexo,
  indicadores_trabalho_grupo_idade = indicadores_trabalho_grupo_idade,
  indicadores_trabalho_regiao_sexo = indicadores_trabalho_regiao_sexo,
  indicadores_trabalho_consolidados = indicadores_trabalho_consolidados,
  dist_condicao_atividade_15_mais_pais = dist_condicao_atividade_15_mais_pais,
  dist_condicao_atividade_15_mais_regiao = dist_condicao_atividade_15_mais_regiao,
  dist_condicao_atividade_grupo_idade = dist_condicao_atividade_grupo_idade,
  dist_motivo_nao_trabalhou_15_mais = dist_motivo_nao_trabalhou_15_mais
)

pasta_ind_trab <- criar_pasta(pastas_indicadores$indicadores_trabalho)
pasta_graficos <- criar_pasta(pastas_indicadores$graficos)

arquivo_produtos_trabalho_rds <- file.path(pasta_ind_trab, paste0("produtos_indicadores_trabalho_", id_execucao_indicadores, ".rds"))
arquivo_produtos_trabalho_atual_rds <- file.path(pasta_ind_trab, "produtos_indicadores_trabalho_atual.rds")
arquivo_base_trabalho_rds <- file.path(pasta_ind_trab, paste0("base_individuos_trabalho_", id_execucao_indicadores, ".rds"))
arquivo_base_trabalho_atual_rds <- file.path(pasta_ind_trab, "base_individuos_trabalho_atual.rds")

salvar_rds_seguro(produtos_trabalho, arquivo_produtos_trabalho_rds)
salvar_rds_seguro(produtos_trabalho, arquivo_produtos_trabalho_atual_rds)
salvar_rds_seguro(base_individuos_trabalho, arquivo_base_trabalho_rds)
salvar_rds_seguro(base_individuos_trabalho, arquivo_base_trabalho_atual_rds)

tabelas_csv <- list(
  variaveis_trabalho_detectadas = variaveis_trabalho_detectadas,
  diagnostico_base_trabalho = diagnostico_base_trabalho,
  indicadores_trabalho_pais = indicadores_trabalho_pais,
  indicadores_trabalho_regiao = indicadores_trabalho_regiao,
  indicadores_trabalho_setor = indicadores_trabalho_setor,
  indicadores_trabalho_dr = indicadores_trabalho_dr,
  indicadores_trabalho_meio = indicadores_trabalho_meio,
  indicadores_trabalho_sexo = indicadores_trabalho_sexo,
  indicadores_trabalho_grupo_idade = indicadores_trabalho_grupo_idade,
  indicadores_trabalho_regiao_sexo = indicadores_trabalho_regiao_sexo,
  indicadores_trabalho_consolidados = indicadores_trabalho_consolidados,
  dist_condicao_atividade_15_mais_pais = dist_condicao_atividade_15_mais_pais,
  dist_condicao_atividade_15_mais_regiao = dist_condicao_atividade_15_mais_regiao,
  dist_condicao_atividade_grupo_idade = dist_condicao_atividade_grupo_idade,
  dist_motivo_nao_trabalhou_15_mais = dist_motivo_nao_trabalhou_15_mais
)

arquivos_csv_gerados <- list()

for (nm in names(tabelas_csv)) {
  arq <- file.path(pasta_ind_trab, paste0(nm, "_", id_execucao_indicadores, ".csv"))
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

arquivos_graficos <- data.frame(
  grafico = character(),
  arquivo = character(),
  status = character(),
  stringsAsFactors = FALSE
)

registrar_grafico <- function(nome_grafico, arquivo, status) {
  data.frame(
    grafico = nome_grafico,
    arquivo = arquivo,
    status = status,
    stringsAsFactors = FALSE
  )
}

if (usar_ggplot2) {
  # ------------------------------------------------------------
  # 11.1 Taxa de desemprego 15+ por região
  # ------------------------------------------------------------
  
  grafico_desemprego <- file.path(
    pasta_graficos,
    paste0("grafico_taxa_desemprego_15_mais_regiao_", id_execucao_indicadores, ".png")
  )
  
  tryCatch({
    dados_grafico_desemprego <- indicadores_trabalho_regiao |>
      dplyr::filter(!is.na(.data$taxa_desemprego_15_mais)) |>
      dplyr::mutate(
        COD_REGIAO_PLOT = stats::reorder(
          as.character(.data$COD_REGIAO_INDICADOR),
          .data$taxa_desemprego_15_mais
        )
      )
    
    if (nrow(dados_grafico_desemprego) == 0) {
      arquivos_graficos <- dplyr::bind_rows(
        arquivos_graficos,
        registrar_grafico(
          "Taxa de desemprego 15+ por região",
          grafico_desemprego,
          "não gerado: tabela vazia ou taxa não calculada"
        )
      )
    } else {
      p1 <- ggplot2::ggplot(
        dados_grafico_desemprego,
        ggplot2::aes(x = .data$COD_REGIAO_PLOT, y = .data$taxa_desemprego_15_mais)
      ) +
        ggplot2::geom_col() +
        ggplot2::coord_flip() +
        ggplot2::labs(
          title = "Taxa de desemprego 15+ por região - preliminar",
          x = "Região",
          y = "Taxa (%)"
        ) +
        ggplot2::theme_minimal()
      
      ggplot2::ggsave(grafico_desemprego, p1, width = 9, height = 5, dpi = 120)
      
      arquivos_graficos <- dplyr::bind_rows(
        arquivos_graficos,
        registrar_grafico("Taxa de desemprego 15+ por região", grafico_desemprego, "gerado")
      )
    }
  }, error = function(e) {
    arquivos_graficos <<- dplyr::bind_rows(
      arquivos_graficos,
      registrar_grafico(
        "Taxa de desemprego 15+ por região",
        grafico_desemprego,
        paste("erro:", conditionMessage(e))
      )
    )
  })
  
  # ------------------------------------------------------------
  # 11.2 Condição de atividade 15+ - país
  # ------------------------------------------------------------
  
  grafico_condicao <- file.path(
    pasta_graficos,
    paste0("grafico_condicao_atividade_15_mais_", id_execucao_indicadores, ".png")
  )
  
  tryCatch({
    dados_grafico_condicao <- dist_condicao_atividade_15_mais_pais |>
      dplyr::filter(!is.na(.data$CATEGORIA), !is.na(.data$frequencia)) |>
      dplyr::mutate(
        CATEGORIA_PLOT = stats::reorder(as.character(.data$CATEGORIA), .data$frequencia)
      )
    
    if (nrow(dados_grafico_condicao) == 0) {
      arquivos_graficos <- dplyr::bind_rows(
        arquivos_graficos,
        registrar_grafico(
          "Condição de atividade 15+",
          grafico_condicao,
          "não gerado: tabela vazia"
        )
      )
    } else {
      p2 <- ggplot2::ggplot(
        dados_grafico_condicao,
        ggplot2::aes(x = .data$CATEGORIA_PLOT, y = .data$frequencia)
      ) +
        ggplot2::geom_col() +
        ggplot2::coord_flip() +
        ggplot2::labs(
          title = "Condição de atividade 15+ - preliminar",
          x = NULL,
          y = "Frequência"
        ) +
        ggplot2::theme_minimal()
      
      ggplot2::ggsave(grafico_condicao, p2, width = 9, height = 5, dpi = 120)
      
      arquivos_graficos <- dplyr::bind_rows(
        arquivos_graficos,
        registrar_grafico("Condição de atividade 15+", grafico_condicao, "gerado")
      )
    }
  }, error = function(e) {
    arquivos_graficos <<- dplyr::bind_rows(
      arquivos_graficos,
      registrar_grafico(
        "Condição de atividade 15+",
        grafico_condicao,
        paste("erro:", conditionMessage(e))
      )
    )
  })
  
  # ------------------------------------------------------------
  # 11.3 Taxa de atividade 15+ por sexo
  # ------------------------------------------------------------
  
  grafico_atividade_sexo <- file.path(
    pasta_graficos,
    paste0("grafico_taxa_atividade_15_mais_sexo_", id_execucao_indicadores, ".png")
  )
  
  tryCatch({
    dados_grafico_atividade_sexo <- indicadores_trabalho_sexo |>
      dplyr::filter(!is.na(.data$taxa_atividade_15_mais)) |>
      dplyr::mutate(
        SEXO_PLOT = stats::reorder(as.character(.data$SEXO_INDICADOR), .data$taxa_atividade_15_mais)
      )
    
    if (nrow(dados_grafico_atividade_sexo) == 0) {
      arquivos_graficos <- dplyr::bind_rows(
        arquivos_graficos,
        registrar_grafico(
          "Taxa de atividade 15+ por sexo",
          grafico_atividade_sexo,
          "não gerado: tabela vazia ou taxa não calculada"
        )
      )
    } else {
      p3 <- ggplot2::ggplot(
        dados_grafico_atividade_sexo,
        ggplot2::aes(x = .data$SEXO_PLOT, y = .data$taxa_atividade_15_mais)
      ) +
        ggplot2::geom_col() +
        ggplot2::coord_flip() +
        ggplot2::labs(
          title = "Taxa de atividade 15+ por sexo - preliminar",
          x = "Sexo",
          y = "Taxa (%)"
        ) +
        ggplot2::theme_minimal()
      
      ggplot2::ggsave(grafico_atividade_sexo, p3, width = 8, height = 5, dpi = 120)
      
      arquivos_graficos <- dplyr::bind_rows(
        arquivos_graficos,
        registrar_grafico("Taxa de atividade 15+ por sexo", grafico_atividade_sexo, "gerado")
      )
    }
  }, error = function(e) {
    arquivos_graficos <<- dplyr::bind_rows(
      arquivos_graficos,
      registrar_grafico(
        "Taxa de atividade 15+ por sexo",
        grafico_atividade_sexo,
        paste("erro:", conditionMessage(e))
      )
    )
  })
} else {
  arquivos_graficos <- data.frame(
    grafico = c(
      "Taxa de desemprego 15+ por região",
      "Condição de atividade 15+",
      "Taxa de atividade 15+ por sexo"
    ),
    arquivo = NA_character_,
    status = "não gerado: pacote ggplot2 ausente",
    stringsAsFactors = FALSE
  )
}

salvar_csv_seguro(
  arquivos_graficos,
  file.path(pasta_ind_trab, paste0("graficos_indicadores_trabalho_", id_execucao_indicadores, ".csv"))
)

# ============================================================
# 12. Relatório HTML
# ============================================================

formatar_indicadores_chave_trabalho <- function(df_pais) {
  campos <- c(
    "populacao_residente",
    "pop_universo_trabalho_10_mais",
    "pop_pia_15_mais",
    "forca_trabalho_15_mais",
    "ocupados_15_mais",
    "desempregados_15_mais",
    "fora_forca_15_mais",
    "forca_potencial_15_mais",
    "taxa_atividade_15_mais",
    "taxa_ocupacao_15_mais",
    "taxa_desemprego_15_mais",
    "prop_fora_forca_15_mais",
    "prop_forca_potencial_15_mais",
    "taxa_desemprego_15_24",
    "prop_condicao_classificada_15_mais"
  )
  
  rotulos <- c(
    "População residente preliminar",
    "População 10+",
    "População em idade ativa 15+",
    "Força de trabalho 15+",
    "Ocupados 15+",
    "Desempregados 15+",
    "Fora da força de trabalho 15+",
    "Força de trabalho potencial 15+",
    "Taxa de atividade 15+ (%)",
    "Taxa de ocupação 15+ (%)",
    "Taxa de desemprego 15+ (%)",
    "Fora da força de trabalho 15+ (%)",
    "Força de trabalho potencial 15+ (%)",
    "Taxa de desemprego 15-24 (%)",
    "Condição de atividade classificada 15+ (%)"
  )
  
  valores <- vapply(campos, function(campo) {
    if (campo %in% names(df_pais)) as.numeric(df_pais[[campo]][1]) else NA_real_
  }, numeric(1))
  
  data.frame(
    indicador = rotulos,
    valor = round(valores, 3),
    stringsAsFactors = FALSE
  )
}

indicadores_chave_trabalho <- formatar_indicadores_chave_trabalho(indicadores_trabalho_pais)

img_html <- function(arquivo, titulo) {
  if (is.na(arquivo) || !file.exists(arquivo)) return("")
  paste0(
    "<h3>", esc_html(titulo), "</h3>",
    "<p><img src='", esc_html(normalizar_caminho(arquivo)), "' style='max-width:100%;height:auto;border:1px solid #ddd;'></p>"
  )
}

html_graficos <- paste0(vapply(seq_len(nrow(arquivos_graficos)), function(i) {
  if (arquivos_graficos$status[i] == "gerado") {
    img_html(arquivos_graficos$arquivo[i], arquivos_graficos$grafico[i])
  } else {
    paste0(
      "<p><em>",
      esc_html(arquivos_graficos$grafico[i]),
      ": ",
      esc_html(arquivos_graficos$status[i]),
      "</em></p>"
    )
  }
}, character(1)), collapse = "\n")

corpo_relatorio_35 <- paste0(
  "<h1>RGPH4 - Indicadores preliminares de trabalho</h1>",
  "<p><strong>ID da execução:</strong> <span class='mono'>", esc_html(id_execucao_indicadores), "</span></p>",
  "<p><strong>Data/hora:</strong> ", esc_html(format(Sys.time(), "%Y-%m-%d %H:%M:%S")), "</p>",
  "<div class='nota'><strong>Aviso metodológico:</strong> Indicadores preliminares, internos e não oficiais. Este relatório considera apenas condição de atividade e não inclui ocupação aberta, atividade econômica aberta, categoria socioprofissional, setor institucional ou rendimento.</div>",
  "<h2>1. Indicadores-chave - país</h2>", criar_tabela_html(indicadores_chave_trabalho),
  "<h2>2. Diagnóstico da base de trabalho</h2>", criar_tabela_html(diagnostico_base_trabalho),
  "<h2>3. Variáveis de trabalho detectadas</h2>", criar_tabela_html(variaveis_trabalho_detectadas),
  "<h2>4. Indicadores por região</h2>", criar_tabela_html(indicadores_trabalho_regiao),
  "<h2>5. Condição de atividade 15+ - país</h2>", criar_tabela_html(dist_condicao_atividade_15_mais_pais),
  "<h2>6. Condição de atividade por grupo de idade</h2>", criar_tabela_html(dist_condicao_atividade_grupo_idade),
  "<h2>7. Motivo por que não trabalhou - 15+</h2>", criar_tabela_html(dist_motivo_nao_trabalhou_15_mais),
  "<h2>8. Gráficos exploratórios</h2>", html_graficos,
  "<h2>9. Arquivos gerados</h2>", criar_tabela_html(dplyr::bind_rows(
    data.frame(
      produto = "produtos_indicadores_trabalho_rds",
      tipo = "rds",
      arquivo = arquivo_produtos_trabalho_rds,
      linhas = NA_integer_,
      colunas = NA_integer_,
      stringsAsFactors = FALSE
    ),
    arquivos_csv_gerados,
    data.frame(
      produto = arquivos_graficos$grafico,
      tipo = "png",
      arquivo = arquivos_graficos$arquivo,
      linhas = NA_integer_,
      colunas = NA_integer_,
      stringsAsFactors = FALSE
    )
  )),
  "<div class='rodape'>Relatório gerado automaticamente pelo script 35_calcular_indicadores_trabalho.R.</div>"
)

arquivo_relatorio_35 <- file.path(
  pasta_ind_trab,
  paste0("relatorio_indicadores_trabalho_", id_execucao_indicadores, ".html")
)

gerar_html_simples(
  "RGPH4 - Indicadores preliminares de trabalho",
  corpo_relatorio_35,
  arquivo_relatorio_35
)

arquivo_relatorio_35_relatorios <- file.path(
  pastas_indicadores$relatorios,
  paste0("relatorio_indicadores_trabalho_", id_execucao_indicadores, ".html")
)

gerar_html_simples(
  "RGPH4 - Indicadores preliminares de trabalho",
  corpo_relatorio_35,
  arquivo_relatorio_35_relatorios
)

# ============================================================
# 13. Resumo final da execução
# ============================================================

fim_script_35 <- Sys.time()
duracao_script_35 <- difftime(fim_script_35, inicio_script_35, units = "secs")

resumo_execucao_script_35 <- data.frame(
  id_execucao_indicadores = id_execucao_indicadores,
  script = "35_calcular_indicadores_trabalho.R",
  inicio = format(inicio_script_35, "%Y-%m-%d %H:%M:%S"),
  fim = format(fim_script_35, "%Y-%m-%d %H:%M:%S"),
  duracao_segundos = as.numeric(duracao_script_35),
  registros_individuos = nrow(base_individuos_trabalho),
  populacao_residente_preliminar = indicadores_trabalho_pais$populacao_residente[1],
  pop_pia_15_mais = indicadores_trabalho_pais$pop_pia_15_mais[1],
  ocupados_15_mais = indicadores_trabalho_pais$ocupados_15_mais[1],
  desempregados_15_mais = indicadores_trabalho_pais$desempregados_15_mais[1],
  fora_forca_15_mais = indicadores_trabalho_pais$fora_forca_15_mais[1],
  forca_potencial_15_mais = indicadores_trabalho_pais$forca_potencial_15_mais[1],
  taxa_atividade_15_mais = indicadores_trabalho_pais$taxa_atividade_15_mais[1],
  taxa_ocupacao_15_mais = indicadores_trabalho_pais$taxa_ocupacao_15_mais[1],
  taxa_desemprego_15_mais = indicadores_trabalho_pais$taxa_desemprego_15_mais[1],
  arquivo_produtos_rds = arquivo_produtos_trabalho_rds,
  relatorio_html = arquivo_relatorio_35,
  stringsAsFactors = FALSE
)

salvar_csv_seguro(
  resumo_execucao_script_35,
  file.path(pasta_ind_trab, paste0("resumo_execucao_script_35_", id_execucao_indicadores, ".csv"))
)

salvar_rds_seguro(
  resumo_execucao_script_35,
  file.path(pasta_ind_trab, paste0("resumo_execucao_script_35_", id_execucao_indicadores, ".rds"))
)

cat("\nIndicadores preliminares de trabalho calculados.\n")
cat("Registros na base individual:", nrow(base_individuos_trabalho), "\n")
cat("População residente preliminar:", indicadores_trabalho_pais$populacao_residente[1], "\n")
cat("PIA 15+:", indicadores_trabalho_pais$pop_pia_15_mais[1], "\n")
cat("Ocupados 15+:", indicadores_trabalho_pais$ocupados_15_mais[1], "\n")
cat("Desempregados 15+:", indicadores_trabalho_pais$desempregados_15_mais[1], "\n")
cat("Fora da força de trabalho 15+:", indicadores_trabalho_pais$fora_forca_15_mais[1], "\n")
cat("Força de trabalho potencial 15+:", indicadores_trabalho_pais$forca_potencial_15_mais[1], "\n")
cat("Taxa de atividade 15+:", round(indicadores_trabalho_pais$taxa_atividade_15_mais[1], 2), "\n")
cat("Taxa de ocupação 15+:", round(indicadores_trabalho_pais$taxa_ocupacao_15_mais[1], 2), "\n")
cat("Taxa de desemprego 15+:", round(indicadores_trabalho_pais$taxa_desemprego_15_mais[1], 2), "\n")
cat("Produtos RDS:", arquivo_produtos_trabalho_rds, "\n")
cat("Relatório HTML:", arquivo_relatorio_35, "\n")
cat("Duração:", round(as.numeric(duracao_script_35), 2), "segundos\n")
cat("============================================================\n")
