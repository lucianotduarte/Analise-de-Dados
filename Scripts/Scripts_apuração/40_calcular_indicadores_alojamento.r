# -*- coding: UTF-8 -*-
# ============================================================
# RGPH4 - Etapa 3: Indicadores derivados preliminares
# Script 40: Calcular indicadores preliminares de alojamento
# Arquivo: 40_calcular_indicadores_alojamento.R
# ============================================================
# Objetivo:
# - Carregar a configuração da Etapa 3.
# - Reaproveitar a base de alojamento preparada pelo script 32.
# - Padronizar variáveis do módulo de alojamento.
# - Calcular indicadores preliminares sobre tipo de unidade, condição de
#   ocupação, características físicas do alojamento, água, saneamento, lixo,
#   combustível de cozinha, iluminação, bens/meios de conforto e alojamentos
#   coletivos.
# - Gerar saídas em RDS, CSV, HTML e gráficos básicos.
#
# Variáveis principais tratadas no dicionário SAR RGPH.xlsx:
# - ALA001: tipo de unidade.
# - ALA002: tipo de construção da unidade de alojamento familiar.
# - ALA003: condição de ocupação da unidade familiar.
# - ALA004: consentimento.
# - ALB001: número de divisões para dormir.
# - ALB002: estatuto de ocupação do alojamento.
# - ALB003: material predominante do pavimento.
# - ALB004: material predominante das paredes exteriores.
# - ALB005: material predominante da cobertura.
# - ALB006: principal fonte de água utilizada no alojamento.
# - ALB007: principal fonte de água para beber.
# - ALB008: tipo de instalação sanitária.
# - ALB009: uso exclusivo ou compartilhado da instalação sanitária.
# - ALB010: destino do lixo.
# - ALB011: combustível mais usado para cozinhar.
# - ALB012: principal fonte de iluminação.
# - ALB013 a ALB031: bens/meios de conforto.
# - ALC001: número de agregados familiares no alojamento.
# - ALA005: condição de ocupação da unidade coletiva.
# - ALA006: tipo de alojamento coletivo.
# - ALA007: nome do alojamento coletivo.
# - ALI001: total de pessoas no alojamento coletivo.
#
# Observação metodológica:
# Os indicadores produzidos neste script são preliminares, internos e não oficiais.
# Eles servem para controle de qualidade, avaliação da coleta, sala de veille e
# coordenação técnica. Não substituem os resultados finais editados e imputados.
# ============================================================

options(stringsAsFactors = FALSE, scipen = 999, encoding = "UTF-8", warn = 1)

inicio_script_40 <- Sys.time()

cat("============================================================\n")
cat("RGPH4 - Etapa 3: Script 40 - Indicadores de alojamento\n")
cat("Início:", format(inicio_script_40, "%Y-%m-%d %H:%M:%S"), "\n")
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

pacotes_obrigatorios_40 <- c("dplyr", "readr", "stringr", "tidyr")
pacotes_ausentes_40 <- pacotes_obrigatorios_40[
  !vapply(pacotes_obrigatorios_40, requireNamespace, logical(1), quietly = TRUE)
]

if (length(pacotes_ausentes_40) > 0) {
  stop(
    "Pacotes obrigatórios ausentes para o script 40: ",
    paste(pacotes_ausentes_40, collapse = ", "),
    ". Instale com install.packages(c(",
    paste(sprintf('"%s"', pacotes_ausentes_40), collapse = ", "),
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

remover_acentos_40 <- function(x) {
  x <- as.character(x)
  y <- suppressWarnings(iconv(x, from = "", to = "ASCII//TRANSLIT"))
  y[is.na(y)] <- x[is.na(y)]
  y
}

normalizar_categoria_40 <- function(x) {
  x <- as.character(x)
  x <- remover_acentos_40(x)
  x <- toupper(trimws(x))
  x <- gsub("[[:space:]]+", "_", x)
  x <- gsub("[^A-Z0-9_]+", "_", x)
  x <- gsub("_+", "_", x)
  x <- gsub("^_|_$", "", x)
  x[x == "" | is.na(x)] <- NA_character_
  x
}

padronizar_texto_40 <- function(x) {
  x <- as.character(x)
  x <- trimws(x)
  x <- gsub("[[:space:]]+", " ", x)
  x[x == "" | is.na(x)] <- NA_character_
  x
}

valor_vazio_40 <- function(x) {
  is.na(x) | trimws(as.character(x)) == ""
}

como_numero_40 <- function(x) {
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

coalesce_colunas_40 <- function(df, candidatas, padrao = NA_character_) {
  candidatas <- candidatas[candidatas %in% names(df)]
  if (length(candidatas) == 0) return(rep(padrao, nrow(df)))

  x <- as.character(df[[candidatas[1]]])

  if (length(candidatas) > 1) {
    for (col in candidatas[-1]) {
      vazio <- valor_vazio_40(x)
      x[vazio] <- as.character(df[[col]][vazio])
    }
  }

  x[valor_vazio_40(x)] <- NA_character_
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

corrigir_inf_nan_40 <- function(df) {
  df[] <- lapply(df, function(x) {
    if (is.numeric(x)) x[is.nan(x) | is.infinite(x)] <- NA_real_
    x
  })
  df
}

# ============================================================
# 4. Carregar base de alojamento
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

base_alojamento <- extrair_base_lista(
  bases_32,
  c("alojamento", "alojamentos", "base_alojamento_indicadores", "base_alojamentos_indicadores", "unidades_alojamento")
)

if (is.null(base_alojamento)) {
  stop(
    "Não foi possível localizar a base do módulo alojamento. ",
    "Execute antes o script 32 e confirme se a lista contém a base 'alojamento'.",
    call. = FALSE
  )
}

if (nrow(base_alojamento) == 0) stop("A base de alojamento carregada está vazia.", call. = FALSE)

# ============================================================
# 5. Variáveis candidatas e recodificações
# ============================================================

candidatas_alojamento <- list(
  cod_regiao = c("COD_REGIAO_INDICADOR", "COD_REGIAO_PAD", "COD_REGIAO", "REGIAO"),
  cod_setor = c("COD_SETOR_INDICADOR", "COD_SETOR_PAD", "COD_SETOR", "SETOR"),
  cod_dr = c("COD_DR_INDICADOR", "COD_DR_PAD", "COD_DR", "DR"),
  cod_loc = c("COD_LOC_INDICADOR", "COD_LOC_PAD", "COD_LOC", "LOCALIDADE"),
  meio = c("MEIO_INDICADOR", "MEIO_PAD", "MILIEU", "URBANO_RURAL", "MEIO"),
  type = c("TYPE"),
  id_alojamento = c("ID_ALOJAMENTO_INDICADOR", "ALA000"),
  qr_code = c("ALAQRCODE", "QR_CODE", "QRCODE"),
  ed_cod_geo_fixo = c("ED_COD_GEO_FIXO", "COD_EDIFICIO", "ID_EDIFICIO"),
  tipo_elemento = c("TIPO_ELEMENTO"),
  tipo_unidade = c("TIPO_UNIDADE_INDICADOR", "ALA001"),
  tipo_construcao_familiar = c("TIPO_CONSTRUCAO_FAMILIAR_INDICADOR", "ALA002"),
  condicao_ocupacao_familiar = c("CONDICAO_OCUPACAO_FAMILIAR_INDICADOR", "ALA003"),
  consentimento = c("CONSENTIMENTO_INDICADOR", "ALA004"),
  divisoes_dormir = c("DIVISOES_DORMIR_INDICADOR", "ALB001"),
  estatuto_ocupacao = c("ESTATUTO_OCUPACAO_INDICADOR", "ALB002"),
  estatuto_ocupacao_outro = c("ESTATUTO_OCUPACAO_OUTRO_INDICADOR", "ALB002A"),
  material_pavimento = c("MATERIAL_PAVIMENTO_INDICADOR", "ALB003"),
  material_pavimento_outro = c("MATERIAL_PAVIMENTO_OUTRO_INDICADOR", "ALB003A"),
  material_parede = c("MATERIAL_PAREDE_INDICADOR", "MATERIAL_PAREDES_EXTERIORES_INDICADOR", "ALB004"),
  material_parede_outro = c("MATERIAL_PAREDE_OUTRO_INDICADOR", "ALB004A"),
  material_cobertura = c("MATERIAL_COBERTURA_INDICADOR", "ALB005"),
  material_cobertura_outro = c("MATERIAL_COBERTURA_OUTRO_INDICADOR", "ALB005A"),
  fonte_agua_alojamento = c("FONTE_AGUA_ALOJAMENTO_INDICADOR", "FONTE_AGUA_USO_INDICADOR", "ALB006"),
  fonte_agua_alojamento_outro = c("FONTE_AGUA_ALOJAMENTO_OUTRO_INDICADOR", "ALB006A"),
  fonte_agua_beber = c("FONTE_AGUA_BEBER_INDICADOR", "ALB007"),
  fonte_agua_beber_outro = c("FONTE_AGUA_BEBER_OUTRO_INDICADOR", "ALB007A"),
  instalacao_sanitaria = c("INSTALACAO_SANITARIA_INDICADOR", "CASA_BANHO_INDICADOR", "ALB008"),
  instalacao_sanitaria_outro = c("INSTALACAO_SANITARIA_OUTRO_INDICADOR", "ALB008A"),
  uso_sanitario = c("USO_SANITARIO_INDICADOR", "ALB009"),
  destino_lixo = c("DESTINO_LIXO_INDICADOR", "ALB010"),
  destino_lixo_outro = c("DESTINO_LIXO_OUTRO_INDICADOR", "ALB010A"),
  combustivel_cozinhar = c("COMBUSTIVEL_COZINHAR_INDICADOR", "ALB011"),
  combustivel_cozinhar_outro = c("COMBUSTIVEL_COZINHAR_OUTRO_INDICADOR", "ALB011A"),
  fonte_iluminacao = c("FONTE_ILUMINACAO_INDICADOR", "ALB012"),
  fonte_iluminacao_outro = c("FONTE_ILUMINACAO_OUTRO_INDICADOR", "ALB012A"),
  filtro_agua = c("FILTRO_AGUA_INDICADOR", "ALB013"),
  arca_frigorifico = c("ARCA_FRIGORIFICO_INDICADOR", "ALB014"),
  radio = c("RADIO_INDICADOR", "ALB015"),
  televisor = c("TELEVISOR_INDICADOR", "ALB016"),
  tv_cabo_parabolica = c("TV_CABO_PARABOLICA_INDICADOR", "ALB017"),
  gerador_eletrico = c("GERADOR_ELETRICO_INDICADOR", "ALB018"),
  fogao_gas = c("FOGAO_GAS_INDICADOR", "ALB019"),
  ventoinha = c("VENTOINHA_INDICADOR", "ALB020"),
  ar_condicionado = c("AR_CONDICIONADO_INDICADOR", "ALB021"),
  maquina_costura = c("MAQUINA_COSTURA_INDICADOR", "ALB022"),
  telemovel = c("TELEMOVEL_INDICADOR", "ALB023"),
  telefone_fixo = c("TELEFONE_FIXO_INDICADOR", "ALB024"),
  computador_tablet = c("COMPUTADOR_TABLET_INDICADOR", "COMPUTADOR_PORTATIL_TABLET_INDICADOR", "ALB025"),
  bicicleta = c("BICICLETA_INDICADOR", "ALB026"),
  motorizada_mota = c("MOTORIZADA_MOTA_INDICADOR", "ALB027"),
  automovel = c("AUTOMOVEL_INDICADOR", "ALB028"),
  canoa_motor_piroga = c("CANOA_MOTOR_PIROGA_INDICADOR", "ALB029"),
  maquina_lavar = c("MAQUINA_LAVAR_ROUPA_INDICADOR", "ALB030"),
  microonda = c("MICROONDA_INDICADOR", "ALB031"),
  qtd_agregados_alojamento = c("QTD_AGREGADOS_ALOJAMENTO_INDICADOR", "ALC001"),
  condicao_ocupacao_coletivo = c("CONDICAO_OCUPACAO_COLETIVO_INDICADOR", "ALA005"),
  tipo_alojamento_coletivo = c("TIPO_ALOJAMENTO_COLETIVO_INDICADOR", "ALA006"),
  nome_alojamento_coletivo = c("NOME_ALOJAMENTO_COLETIVO_INDICADOR", "ALA007"),
  total_pessoas_coletivo = c("TOTAL_PESSOAS_COLETIVO_INDICADOR", "ALI001")
)

recodificar_sim_nao_40 <- function(x) {
  y <- normalizar_categoria_40(x)
  dplyr::case_when(
    y %in% c("1", "SIM", "S", "YES", "Y") ~ "Sim",
    y %in% c("2", "NAO", "N", "NO") ~ "Não",
    y %in% c("8", "9", "88", "99", "NAO_SABE", "IGNORADO", "NAO_DECLARADO", "SEM_INFORMACAO") ~ "Não informado",
    is.na(y) ~ "Não informado",
    TRUE ~ "Outro/ignorado"
  )
}

recodificar_tipo_unidade_40 <- function(x) {
  y <- normalizar_categoria_40(x)
  dplyr::case_when(
    y %in% c("1") ~ "Habitação",
    y %in% c("2") ~ "Infraestrutura ordinária",
    y %in% c("3") ~ "Infraestrutura coletiva",
    is.na(y) ~ "Não informado",
    TRUE ~ paste0("Outro/valor original: ", as.character(x))
  )
}

recodificar_tipo_construcao_familiar_40 <- function(x) {
  y <- normalizar_categoria_40(x)
  dplyr::case_when(
    y %in% c("1") ~ "Construção definitiva",
    y %in% c("2") ~ "Construção precária",
    is.na(y) ~ "Não informado",
    TRUE ~ paste0("Outro/valor original: ", as.character(x))
  )
}

recodificar_condicao_ocupacao_40 <- function(x) {
  y <- normalizar_categoria_40(x)
  dplyr::case_when(
    y %in% c("1") ~ "Ocupado",
    y %in% c("2") ~ "Não ocupado",
    is.na(y) ~ "Não informado",
    TRUE ~ paste0("Outro/valor original: ", as.character(x))
  )
}

recodificar_consentimento_40 <- function(x) {
  y <- normalizar_categoria_40(x)
  dplyr::case_when(
    y %in% c("1") ~ "Aceitar",
    y %in% c("2") ~ "Ausente",
    y %in% c("3") ~ "Recusa",
    is.na(y) ~ "Não informado",
    TRUE ~ paste0("Outro/valor original: ", as.character(x))
  )
}

recodificar_estatuto_ocupacao_40 <- function(x) {
  y <- normalizar_categoria_40(x)
  dplyr::case_when(
    y %in% c("1") ~ "Ocupado pelo proprietário",
    y %in% c("2") ~ "Arrendado à entidade privada",
    y %in% c("3") ~ "Cedido/emprestado",
    y %in% c("4") ~ "Arrendado à entidade pública",
    y %in% c("5") ~ "Outro",
    is.na(y) ~ "Não informado",
    TRUE ~ paste0("Outro/valor original: ", as.character(x))
  )
}

recodificar_material_pavimento_40 <- function(x) {
  y <- normalizar_categoria_40(x)
  dplyr::case_when(
    y %in% c("1") ~ "Cimento",
    y %in% c("2") ~ "Mosaico",
    y %in% c("3") ~ "Terra batida",
    y %in% c("4") ~ "Bosta de vaca",
    y %in% c("5") ~ "Tapete em plástico",
    y %in% c("6") ~ "Tapete",
    y %in% c("7") ~ "Soalho em madeira",
    y %in% c("8") ~ "Outro",
    is.na(y) ~ "Não informado",
    TRUE ~ paste0("Outro/valor original: ", as.character(x))
  )
}

recodificar_material_parede_40 <- function(x) {
  y <- normalizar_categoria_40(x)
  dplyr::case_when(
    y %in% c("1") ~ "Krintim/troncos/palha",
    y %in% c("2") ~ "Lama/taipe",
    y %in% c("3") ~ "Krintim com lama",
    y %in% c("4") ~ "Pedras com lama",
    y %in% c("5") ~ "Adobe",
    y %in% c("6") ~ "Contraplacado",
    y %in% c("7") ~ "Cartão",
    y %in% c("8") ~ "Madeira reciclada",
    y %in% c("9") ~ "Blocos de cimento/betão",
    y %in% c("10") ~ "Pedra com cimento",
    y %in% c("11") ~ "Tijolos",
    y %in% c("12") ~ "Adobe reforçado",
    y %in% c("13") ~ "Pranchas de madeira",
    y %in% c("14") ~ "Outro",
    is.na(y) ~ "Não informado",
    TRUE ~ paste0("Outro/valor original: ", as.character(x))
  )
}

recodificar_material_cobertura_40 <- function(x) {
  y <- normalizar_categoria_40(x)
  dplyr::case_when(
    y %in% c("1") ~ "Zinco/alumínio",
    y %in% c("2") ~ "Telha",
    y %in% c("3") ~ "Palha",
    y %in% c("4") ~ "Fibrocimento",
    y %in% c("5") ~ "Cimento/betão/lage",
    y %in% c("6") ~ "Folha de cibe",
    y %in% c("7") ~ "Folha de palmeira",
    y %in% c("8") ~ "Outro",
    is.na(y) ~ "Não informado",
    TRUE ~ paste0("Outro/valor original: ", as.character(x))
  )
}

recodificar_fonte_agua_alojamento_40 <- function(x) {
  y <- normalizar_categoria_40(x)
  dplyr::case_when(
    y %in% c("1") ~ "No interior da casa",
    y %in% c("2") ~ "No quintal/jardim/parcela",
    y %in% c("3") ~ "Na casa do vizinho",
    y %in% c("4") ~ "Fontenário público/boca de incêndio",
    y %in% c("5") ~ "Furo",
    y %in% c("6") ~ "Poço protegido",
    y %in% c("7") ~ "Poço não protegido",
    y %in% c("8") ~ "Nascente protegida",
    y %in% c("9") ~ "Nascente desprotegida",
    y %in% c("10") ~ "Água da chuva",
    y %in% c("11") ~ "Camião cisterna",
    y %in% c("12") ~ "Carreta com pequena cisterna",
    y %in% c("13") ~ "Água de superfície",
    y %in% c("96") ~ "Outro",
    is.na(y) ~ "Não informado",
    TRUE ~ paste0("Outro/valor original: ", as.character(x))
  )
}

recodificar_fonte_agua_beber_40 <- function(x) {
  y <- normalizar_categoria_40(x)
  dplyr::case_when(
    y %in% c("1") ~ "No interior da casa",
    y %in% c("2") ~ "No quintal/jardim/parcela",
    y %in% c("3") ~ "Na casa do vizinho",
    y %in% c("4") ~ "Fontenário público",
    y %in% c("5") ~ "Furo",
    y %in% c("6") ~ "Poço protegido",
    y %in% c("7") ~ "Poço não protegido",
    y %in% c("8") ~ "Nascente protegida",
    y %in% c("9") ~ "Nascente desprotegida",
    y %in% c("10") ~ "Água da chuva",
    y %in% c("11") ~ "Camião cisterna",
    y %in% c("12") ~ "Carreta com pequena cisterna",
    y %in% c("13") ~ "Água de superfície",
    y %in% c("14") ~ "Água engarrafada",
    y %in% c("15") ~ "Água empacotada",
    y %in% c("96") ~ "Outro",
    is.na(y) ~ "Não informado",
    TRUE ~ paste0("Outro/valor original: ", as.character(x))
  )
}

recodificar_instalacao_sanitaria_40 <- function(x) {
  y <- normalizar_categoria_40(x)
  dplyr::case_when(
    y %in% c("1") ~ "Conectada ao sistema de esgoto",
    y %in% c("2") ~ "Conectada a fossa séptica",
    y %in% c("3") ~ "Conectada às latrinas",
    y %in% c("4") ~ "Conectada ao ar livre",
    y %in% c("5") ~ "Conectada a lugar desconhecido",
    y %in% c("6") ~ "Latrina melhorada com tampa/fossa/ventilada",
    y %in% c("7") ~ "Latrina melhorada coberta",
    y %in% c("8") ~ "Retrete",
    y %in% c("9") ~ "Latrina a compostagem",
    y %in% c("10") ~ "Não tem casa de banho/mato/natureza",
    y %in% c("96") ~ "Outro",
    is.na(y) ~ "Não informado",
    TRUE ~ paste0("Outro/valor original: ", as.character(x))
  )
}

recodificar_uso_sanitario_40 <- function(x) {
  y <- normalizar_categoria_40(x)
  dplyr::case_when(
    y %in% c("1") ~ "Uso exclusivo",
    y %in% c("2") ~ "Uso compartilhado",
    is.na(y) ~ "Não informado",
    TRUE ~ paste0("Outro/valor original: ", as.character(x))
  )
}

recodificar_destino_lixo_40 <- function(x) {
  y <- normalizar_categoria_40(x)
  dplyr::case_when(
    y %in% c("1") ~ "Coletado por serviço de limpeza",
    y %in% c("2") ~ "Colocado em tanque de lixo",
    y %in% c("3") ~ "Queimado ou enterrado no quintal",
    y %in% c("4") ~ "Vazado em terreno livre ou rua",
    y %in% c("8") ~ "Outro",
    is.na(y) ~ "Não informado",
    TRUE ~ paste0("Outro/valor original: ", as.character(x))
  )
}

recodificar_combustivel_40 <- function(x) {
  y <- normalizar_categoria_40(x)
  dplyr::case_when(
    y %in% c("1") ~ "Lenha",
    y %in% c("2") ~ "Carvão",
    y %in% c("3") ~ "Gás",
    y %in% c("4") ~ "Petróleo",
    y %in% c("5") ~ "Resíduos agrícolas/palhas/arbustos",
    y %in% c("6") ~ "Eletricidade",
    y %in% c("8") ~ "Outro",
    is.na(y) ~ "Não informado",
    TRUE ~ paste0("Outro/valor original: ", as.character(x))
  )
}

recodificar_iluminacao_40 <- function(x) {
  y <- normalizar_categoria_40(x)
  dplyr::case_when(
    y %in% c("1") ~ "Rede pública",
    y %in% c("2") ~ "Rede privada",
    y %in% c("3") ~ "Gerador particular no domicílio",
    y %in% c("4") ~ "Gerador do vizinho",
    y %in% c("5") ~ "Gerador de empresa ou serviço",
    y %in% c("6") ~ "Painel solar",
    y %in% c("7") ~ "Lanterna/pilha/bateria recarregável",
    y %in% c("8") ~ "Vela",
    y %in% c("9") ~ "Gasóleo/petróleo",
    y %in% c("10") ~ "Gás",
    y %in% c("11") ~ "Lâmpada a óleo vegetal",
    y %in% c("96") ~ "Outro",
    is.na(y) ~ "Não informado",
    TRUE ~ paste0("Outro/valor original: ", as.character(x))
  )
}

recodificar_tipo_coletivo_40 <- function(x) {
  y <- normalizar_categoria_40(x)
  dplyr::case_when(
    y %in% c("1") ~ "Hotel",
    y %in% c("2") ~ "Apart hotel",
    y %in% c("3") ~ "Residência",
    y %in% c("4") ~ "Orfanato",
    y %in% c("5") ~ "Pensão",
    y %in% c("6") ~ "Lar de freiras/irmãs",
    y %in% c("7") ~ "Lar de padres/seminário",
    y %in% c("8") ~ "Hospital de referência nacional",
    y %in% c("9") ~ "Hospital de referência regional",
    y %in% c("10") ~ "Quartel militar",
    y %in% c("11") ~ "Quartel/acampamento da polícia",
    y %in% c("12") ~ "Prisão",
    y %in% c("13") ~ "Centro de atendimento a deficientes",
    y %in% c("14") ~ "Centro de atendimento psicossocial/VBG",
    y %in% c("15") ~ "Centro de atendimento infantil",
    y %in% c("16") ~ "Centro de acolhimento de crianças muçulmanas/Daara",
    y %in% c("17") ~ "Centro de ensino religioso",
    y %in% c("18") ~ "Centro de acolhimento para desabrigados",
    is.na(y) ~ "Não informado",
    TRUE ~ paste0("Outro/valor original: ", as.character(x))
  )
}

# ============================================================
# 6. Preparar base de alojamento
# ============================================================

base_alojamento$COD_REGIAO_INDICADOR <- coalesce_colunas_40(base_alojamento, candidatas_alojamento$cod_regiao, "Não informado")
base_alojamento$COD_SETOR_INDICADOR <- coalesce_colunas_40(base_alojamento, candidatas_alojamento$cod_setor, "Não informado")
base_alojamento$COD_DR_INDICADOR <- coalesce_colunas_40(base_alojamento, candidatas_alojamento$cod_dr, "Não informado")
base_alojamento$COD_LOC_INDICADOR <- coalesce_colunas_40(base_alojamento, candidatas_alojamento$cod_loc, "Não informado")
base_alojamento$MEIO_INDICADOR <- coalesce_colunas_40(base_alojamento, candidatas_alojamento$meio, "Não informado")
base_alojamento$TYPE_INDICADOR <- coalesce_colunas_40(base_alojamento, candidatas_alojamento$type)
base_alojamento$ID_ALOJAMENTO_INDICADOR <- coalesce_colunas_40(base_alojamento, candidatas_alojamento$id_alojamento)
base_alojamento$QR_CODE_INDICADOR <- coalesce_colunas_40(base_alojamento, candidatas_alojamento$qr_code)
base_alojamento$ED_COD_GEO_FIXO_INDICADOR <- coalesce_colunas_40(base_alojamento, candidatas_alojamento$ed_cod_geo_fixo)
base_alojamento$TIPO_ELEMENTO_INDICADOR <- coalesce_colunas_40(base_alojamento, candidatas_alojamento$tipo_elemento)

base_alojamento$TIPO_UNIDADE_INDICADOR <- recodificar_tipo_unidade_40(coalesce_colunas_40(base_alojamento, candidatas_alojamento$tipo_unidade))
base_alojamento$TIPO_CONSTRUCAO_FAMILIAR_INDICADOR <- recodificar_tipo_construcao_familiar_40(coalesce_colunas_40(base_alojamento, candidatas_alojamento$tipo_construcao_familiar))
base_alojamento$CONDICAO_OCUPACAO_FAMILIAR_INDICADOR <- recodificar_condicao_ocupacao_40(coalesce_colunas_40(base_alojamento, candidatas_alojamento$condicao_ocupacao_familiar))
base_alojamento$CONSENTIMENTO_INDICADOR <- recodificar_consentimento_40(coalesce_colunas_40(base_alojamento, candidatas_alojamento$consentimento))
base_alojamento$DIVISOES_DORMIR_INDICADOR <- como_numero_40(coalesce_colunas_40(base_alojamento, candidatas_alojamento$divisoes_dormir))
base_alojamento$ESTATUTO_OCUPACAO_INDICADOR <- recodificar_estatuto_ocupacao_40(coalesce_colunas_40(base_alojamento, candidatas_alojamento$estatuto_ocupacao))
base_alojamento$ESTATUTO_OCUPACAO_OUTRO_INDICADOR <- padronizar_texto_40(coalesce_colunas_40(base_alojamento, candidatas_alojamento$estatuto_ocupacao_outro))
base_alojamento$MATERIAL_PAVIMENTO_INDICADOR <- recodificar_material_pavimento_40(coalesce_colunas_40(base_alojamento, candidatas_alojamento$material_pavimento))
base_alojamento$MATERIAL_PAVIMENTO_OUTRO_INDICADOR <- padronizar_texto_40(coalesce_colunas_40(base_alojamento, candidatas_alojamento$material_pavimento_outro))
base_alojamento$MATERIAL_PAREDE_INDICADOR <- recodificar_material_parede_40(coalesce_colunas_40(base_alojamento, candidatas_alojamento$material_parede))
base_alojamento$MATERIAL_PAREDE_OUTRO_INDICADOR <- padronizar_texto_40(coalesce_colunas_40(base_alojamento, candidatas_alojamento$material_parede_outro))
base_alojamento$MATERIAL_COBERTURA_INDICADOR <- recodificar_material_cobertura_40(coalesce_colunas_40(base_alojamento, candidatas_alojamento$material_cobertura))
base_alojamento$MATERIAL_COBERTURA_OUTRO_INDICADOR <- padronizar_texto_40(coalesce_colunas_40(base_alojamento, candidatas_alojamento$material_cobertura_outro))
base_alojamento$FONTE_AGUA_ALOJAMENTO_INDICADOR <- recodificar_fonte_agua_alojamento_40(coalesce_colunas_40(base_alojamento, candidatas_alojamento$fonte_agua_alojamento))
base_alojamento$FONTE_AGUA_ALOJAMENTO_OUTRO_INDICADOR <- padronizar_texto_40(coalesce_colunas_40(base_alojamento, candidatas_alojamento$fonte_agua_alojamento_outro))
base_alojamento$FONTE_AGUA_BEBER_INDICADOR <- recodificar_fonte_agua_beber_40(coalesce_colunas_40(base_alojamento, candidatas_alojamento$fonte_agua_beber))
base_alojamento$FONTE_AGUA_BEBER_OUTRO_INDICADOR <- padronizar_texto_40(coalesce_colunas_40(base_alojamento, candidatas_alojamento$fonte_agua_beber_outro))
base_alojamento$INSTALACAO_SANITARIA_INDICADOR <- recodificar_instalacao_sanitaria_40(coalesce_colunas_40(base_alojamento, candidatas_alojamento$instalacao_sanitaria))
base_alojamento$INSTALACAO_SANITARIA_OUTRO_INDICADOR <- padronizar_texto_40(coalesce_colunas_40(base_alojamento, candidatas_alojamento$instalacao_sanitaria_outro))
base_alojamento$USO_SANITARIO_INDICADOR <- recodificar_uso_sanitario_40(coalesce_colunas_40(base_alojamento, candidatas_alojamento$uso_sanitario))
base_alojamento$DESTINO_LIXO_INDICADOR <- recodificar_destino_lixo_40(coalesce_colunas_40(base_alojamento, candidatas_alojamento$destino_lixo))
base_alojamento$DESTINO_LIXO_OUTRO_INDICADOR <- padronizar_texto_40(coalesce_colunas_40(base_alojamento, candidatas_alojamento$destino_lixo_outro))
base_alojamento$COMBUSTIVEL_COZINHAR_INDICADOR <- recodificar_combustivel_40(coalesce_colunas_40(base_alojamento, candidatas_alojamento$combustivel_cozinhar))
base_alojamento$COMBUSTIVEL_COZINHAR_OUTRO_INDICADOR <- padronizar_texto_40(coalesce_colunas_40(base_alojamento, candidatas_alojamento$combustivel_cozinhar_outro))
base_alojamento$FONTE_ILUMINACAO_INDICADOR <- recodificar_iluminacao_40(coalesce_colunas_40(base_alojamento, candidatas_alojamento$fonte_iluminacao))
base_alojamento$FONTE_ILUMINACAO_OUTRO_INDICADOR <- padronizar_texto_40(coalesce_colunas_40(base_alojamento, candidatas_alojamento$fonte_iluminacao_outro))

base_alojamento$FILTRO_AGUA_INDICADOR <- recodificar_sim_nao_40(coalesce_colunas_40(base_alojamento, candidatas_alojamento$filtro_agua))
base_alojamento$ARCA_FRIGORIFICO_INDICADOR <- recodificar_sim_nao_40(coalesce_colunas_40(base_alojamento, candidatas_alojamento$arca_frigorifico))
base_alojamento$RADIO_INDICADOR <- recodificar_sim_nao_40(coalesce_colunas_40(base_alojamento, candidatas_alojamento$radio))
base_alojamento$TELEVISOR_INDICADOR <- recodificar_sim_nao_40(coalesce_colunas_40(base_alojamento, candidatas_alojamento$televisor))
base_alojamento$TV_CABO_PARABOLICA_INDICADOR <- recodificar_sim_nao_40(coalesce_colunas_40(base_alojamento, candidatas_alojamento$tv_cabo_parabolica))
base_alojamento$GERADOR_ELETRICO_INDICADOR <- recodificar_sim_nao_40(coalesce_colunas_40(base_alojamento, candidatas_alojamento$gerador_eletrico))
base_alojamento$FOGAO_GAS_INDICADOR <- recodificar_sim_nao_40(coalesce_colunas_40(base_alojamento, candidatas_alojamento$fogao_gas))
base_alojamento$VENTOINHA_INDICADOR <- recodificar_sim_nao_40(coalesce_colunas_40(base_alojamento, candidatas_alojamento$ventoinha))
base_alojamento$AR_CONDICIONADO_INDICADOR <- recodificar_sim_nao_40(coalesce_colunas_40(base_alojamento, candidatas_alojamento$ar_condicionado))
base_alojamento$MAQUINA_COSTURA_INDICADOR <- recodificar_sim_nao_40(coalesce_colunas_40(base_alojamento, candidatas_alojamento$maquina_costura))
base_alojamento$TELEMOVEL_INDICADOR <- recodificar_sim_nao_40(coalesce_colunas_40(base_alojamento, candidatas_alojamento$telemovel))
base_alojamento$TELEFONE_FIXO_INDICADOR <- recodificar_sim_nao_40(coalesce_colunas_40(base_alojamento, candidatas_alojamento$telefone_fixo))
base_alojamento$COMPUTADOR_TABLET_INDICADOR <- recodificar_sim_nao_40(coalesce_colunas_40(base_alojamento, candidatas_alojamento$computador_tablet))
base_alojamento$BICICLETA_INDICADOR <- recodificar_sim_nao_40(coalesce_colunas_40(base_alojamento, candidatas_alojamento$bicicleta))
base_alojamento$MOTORIZADA_MOTA_INDICADOR <- recodificar_sim_nao_40(coalesce_colunas_40(base_alojamento, candidatas_alojamento$motorizada_mota))
base_alojamento$AUTOMOVEL_INDICADOR <- recodificar_sim_nao_40(coalesce_colunas_40(base_alojamento, candidatas_alojamento$automovel))
base_alojamento$CANOA_MOTOR_PIROGA_INDICADOR <- recodificar_sim_nao_40(coalesce_colunas_40(base_alojamento, candidatas_alojamento$canoa_motor_piroga))
base_alojamento$MAQUINA_LAVAR_ROUPA_INDICADOR <- recodificar_sim_nao_40(coalesce_colunas_40(base_alojamento, candidatas_alojamento$maquina_lavar))
base_alojamento$MICROONDA_INDICADOR <- recodificar_sim_nao_40(coalesce_colunas_40(base_alojamento, candidatas_alojamento$microonda))

base_alojamento$QTD_AGREGADOS_ALOJAMENTO_INDICADOR <- como_numero_40(coalesce_colunas_40(base_alojamento, candidatas_alojamento$qtd_agregados_alojamento))
base_alojamento$CONDICAO_OCUPACAO_COLETIVO_INDICADOR <- recodificar_condicao_ocupacao_40(coalesce_colunas_40(base_alojamento, candidatas_alojamento$condicao_ocupacao_coletivo))
base_alojamento$TIPO_ALOJAMENTO_COLETIVO_INDICADOR <- recodificar_tipo_coletivo_40(coalesce_colunas_40(base_alojamento, candidatas_alojamento$tipo_alojamento_coletivo))
base_alojamento$NOME_ALOJAMENTO_COLETIVO_INDICADOR <- padronizar_texto_40(coalesce_colunas_40(base_alojamento, candidatas_alojamento$nome_alojamento_coletivo))
base_alojamento$TOTAL_PESSOAS_COLETIVO_INDICADOR <- como_numero_40(coalesce_colunas_40(base_alojamento, candidatas_alojamento$total_pessoas_coletivo))

cols_bens_conforto <- c(
  "FILTRO_AGUA_INDICADOR", "ARCA_FRIGORIFICO_INDICADOR", "RADIO_INDICADOR",
  "TELEVISOR_INDICADOR", "TV_CABO_PARABOLICA_INDICADOR", "GERADOR_ELETRICO_INDICADOR",
  "FOGAO_GAS_INDICADOR", "VENTOINHA_INDICADOR", "AR_CONDICIONADO_INDICADOR",
  "MAQUINA_COSTURA_INDICADOR", "TELEMOVEL_INDICADOR", "TELEFONE_FIXO_INDICADOR",
  "COMPUTADOR_TABLET_INDICADOR", "BICICLETA_INDICADOR", "MOTORIZADA_MOTA_INDICADOR",
  "AUTOMOVEL_INDICADOR", "CANOA_MOTOR_PIROGA_INDICADOR", "MAQUINA_LAVAR_ROUPA_INDICADOR",
  "MICROONDA_INDICADOR"
)

base_alojamento$FLAG_HABITACAO <- base_alojamento$TIPO_UNIDADE_INDICADOR == "Habitação"
base_alojamento$FLAG_INFRA_ORDINARIA <- base_alojamento$TIPO_UNIDADE_INDICADOR == "Infraestrutura ordinária"
base_alojamento$FLAG_INFRA_COLETIVA <- base_alojamento$TIPO_UNIDADE_INDICADOR == "Infraestrutura coletiva"
base_alojamento$FLAG_FAMILIAR_OCUPADO <- base_alojamento$FLAG_HABITACAO & base_alojamento$CONDICAO_OCUPACAO_FAMILIAR_INDICADOR == "Ocupado"
base_alojamento$FLAG_FAMILIAR_NAO_OCUPADO <- base_alojamento$FLAG_HABITACAO & base_alojamento$CONDICAO_OCUPACAO_FAMILIAR_INDICADOR == "Não ocupado"
base_alojamento$FLAG_FAMILIAR_RESPONDIDO <- base_alojamento$FLAG_FAMILIAR_OCUPADO & base_alojamento$CONSENTIMENTO_INDICADOR == "Aceitar"
base_alojamento$FLAG_COLETIVO <- base_alojamento$FLAG_INFRA_COLETIVA | !base_alojamento$TIPO_ALOJAMENTO_COLETIVO_INDICADOR %in% c("Não informado")
base_alojamento$FLAG_COLETIVO_OCUPADO <- base_alojamento$FLAG_COLETIVO & base_alojamento$CONDICAO_OCUPACAO_COLETIVO_INDICADOR == "Ocupado"
base_alojamento$FLAG_CONSTRUCAO_PRECARIA <- base_alojamento$TIPO_CONSTRUCAO_FAMILIAR_INDICADOR == "Construção precária"
base_alojamento$FLAG_DIVISOES_DORMIR_VALIDA <- !is.na(base_alojamento$DIVISOES_DORMIR_INDICADOR) & base_alojamento$DIVISOES_DORMIR_INDICADOR >= 0 & base_alojamento$DIVISOES_DORMIR_INDICADOR <= 30
base_alojamento$FLAG_QTD_AGREGADOS_VALIDA <- !is.na(base_alojamento$QTD_AGREGADOS_ALOJAMENTO_INDICADOR) & base_alojamento$QTD_AGREGADOS_ALOJAMENTO_INDICADOR >= 0 & base_alojamento$QTD_AGREGADOS_ALOJAMENTO_INDICADOR <= 99
base_alojamento$FLAG_COLETIVO_TOTAL_PESSOAS_VALIDO <- !is.na(base_alojamento$TOTAL_PESSOAS_COLETIVO_INDICADOR) & base_alojamento$TOTAL_PESSOAS_COLETIVO_INDICADOR >= 0 & base_alojamento$TOTAL_PESSOAS_COLETIVO_INDICADOR <= 9999

# Classificações sintéticas preliminares para sala de veille.
base_alojamento$FLAG_AGUA_BEBER_MELHORADA_PRELIMINAR <- base_alojamento$FONTE_AGUA_BEBER_INDICADOR %in% c(
  "No interior da casa", "No quintal/jardim/parcela", "Na casa do vizinho", "Fontenário público",
  "Furo", "Poço protegido", "Nascente protegida", "Camião cisterna", "Carreta com pequena cisterna",
  "Água engarrafada", "Água empacotada"
)
base_alojamento$FLAG_SANEAMENTO_MELHORADO_PRELIMINAR <- base_alojamento$INSTALACAO_SANITARIA_INDICADOR %in% c(
  "Conectada ao sistema de esgoto", "Conectada a fossa séptica",
  "Latrina melhorada com tampa/fossa/ventilada", "Latrina melhorada coberta", "Retrete", "Latrina a compostagem"
)
base_alojamento$FLAG_SEM_SANITARIO <- base_alojamento$INSTALACAO_SANITARIA_INDICADOR == "Não tem casa de banho/mato/natureza"
base_alojamento$FLAG_COMBUSTIVEL_LIMPO_PRELIMINAR <- base_alojamento$COMBUSTIVEL_COZINHAR_INDICADOR %in% c("Gás", "Eletricidade")
base_alojamento$FLAG_ELETRICIDADE_ILUMINACAO_PRELIMINAR <- base_alojamento$FONTE_ILUMINACAO_INDICADOR %in% c(
  "Rede pública", "Rede privada", "Gerador particular no domicílio", "Gerador do vizinho", "Gerador de empresa ou serviço", "Painel solar"
)
base_alojamento$FLAG_POSSE_TELEMOVEL <- base_alojamento$TELEMOVEL_INDICADOR == "Sim"
base_alojamento$FLAG_POSSE_COMPUTADOR_TABLET <- base_alojamento$COMPUTADOR_TABLET_INDICADOR == "Sim"
base_alojamento$FLAG_POSSE_AUTOMOVEL <- base_alojamento$AUTOMOVEL_INDICADOR == "Sim"
base_alojamento$NUM_BENS_CONFORTO <- rowSums(base_alojamento[, cols_bens_conforto, drop = FALSE] == "Sim", na.rm = TRUE)

base_alojamento$GRUPO_DIVISOES_DORMIR <- dplyr::case_when(
  base_alojamento$FLAG_DIVISOES_DORMIR_VALIDA & base_alojamento$DIVISOES_DORMIR_INDICADOR == 0 ~ "0 divisão",
  base_alojamento$FLAG_DIVISOES_DORMIR_VALIDA & base_alojamento$DIVISOES_DORMIR_INDICADOR == 1 ~ "1 divisão",
  base_alojamento$FLAG_DIVISOES_DORMIR_VALIDA & base_alojamento$DIVISOES_DORMIR_INDICADOR == 2 ~ "2 divisões",
  base_alojamento$FLAG_DIVISOES_DORMIR_VALIDA & base_alojamento$DIVISOES_DORMIR_INDICADOR == 3 ~ "3 divisões",
  base_alojamento$FLAG_DIVISOES_DORMIR_VALIDA & base_alojamento$DIVISOES_DORMIR_INDICADOR >= 4 ~ "4 divisões ou mais",
  TRUE ~ "Não informado/inválido"
)

base_alojamento$GRUPO_BENS_CONFORTO <- dplyr::case_when(
  base_alojamento$NUM_BENS_CONFORTO == 0 ~ "0 bens",
  base_alojamento$NUM_BENS_CONFORTO >= 1 & base_alojamento$NUM_BENS_CONFORTO <= 3 ~ "1-3 bens",
  base_alojamento$NUM_BENS_CONFORTO >= 4 & base_alojamento$NUM_BENS_CONFORTO <= 6 ~ "4-6 bens",
  base_alojamento$NUM_BENS_CONFORTO >= 7 & base_alojamento$NUM_BENS_CONFORTO <= 10 ~ "7-10 bens",
  base_alojamento$NUM_BENS_CONFORTO >= 11 ~ "11 bens ou mais",
  TRUE ~ "Não informado"
)

# ============================================================
# 7. Diagnóstico de variáveis detectadas
# ============================================================

variaveis_alojamento_detectadas <- data.frame(
  bloco = names(candidatas_alojamento),
  variaveis_encontradas = vapply(candidatas_alojamento, function(v) {
    enc <- v[v %in% names(base_alojamento)]
    if (length(enc) == 0) "Nenhuma" else paste(enc, collapse = "; ")
  }, character(1)),
  primeira_usada = vapply(candidatas_alojamento, function(v) {
    enc <- v[v %in% names(base_alojamento)]
    if (length(enc) == 0) NA_character_ else enc[1]
  }, character(1)),
  stringsAsFactors = FALSE
)

# ============================================================
# 8. Funções de cálculo dos indicadores de alojamento
# ============================================================

calcular_metricas_alojamento <- function(df, grupo_cols = NULL, nivel = "País") {
  grupo_cols <- if (is.null(grupo_cols)) character() else grupo_cols[grupo_cols %in% names(df)]

  resumir <- function(data) {
    data |>
      dplyr::summarise(
        unidades_alojamento = dplyr::n(),
        habitacoes = sum(.data$FLAG_HABITACAO, na.rm = TRUE),
        infraestruturas_ordinarias = sum(.data$FLAG_INFRA_ORDINARIA, na.rm = TRUE),
        infraestruturas_coletivas = sum(.data$FLAG_INFRA_COLETIVA, na.rm = TRUE),
        habitacoes_ocupadas = sum(.data$FLAG_FAMILIAR_OCUPADO, na.rm = TRUE),
        habitacoes_nao_ocupadas = sum(.data$FLAG_FAMILIAR_NAO_OCUPADO, na.rm = TRUE),
        habitacoes_respondidas = sum(.data$FLAG_FAMILIAR_RESPONDIDO, na.rm = TRUE),
        habitacoes_construcao_precaria = sum(.data$FLAG_FAMILIAR_RESPONDIDO & .data$FLAG_CONSTRUCAO_PRECARIA, na.rm = TRUE),
        habitacoes_com_divisoes_validas = sum(.data$FLAG_FAMILIAR_RESPONDIDO & .data$FLAG_DIVISOES_DORMIR_VALIDA, na.rm = TRUE),
        divisoes_dormir_total = sum(.data$DIVISOES_DORMIR_INDICADOR[.data$FLAG_FAMILIAR_RESPONDIDO & .data$FLAG_DIVISOES_DORMIR_VALIDA], na.rm = TRUE),
        divisoes_dormir_media = mean(.data$DIVISOES_DORMIR_INDICADOR[.data$FLAG_FAMILIAR_RESPONDIDO & .data$FLAG_DIVISOES_DORMIR_VALIDA], na.rm = TRUE),
        habitacoes_agua_beber_melhorada = sum(.data$FLAG_FAMILIAR_RESPONDIDO & .data$FLAG_AGUA_BEBER_MELHORADA_PRELIMINAR, na.rm = TRUE),
        habitacoes_saneamento_melhorado = sum(.data$FLAG_FAMILIAR_RESPONDIDO & .data$FLAG_SANEAMENTO_MELHORADO_PRELIMINAR, na.rm = TRUE),
        habitacoes_sem_sanitario = sum(.data$FLAG_FAMILIAR_RESPONDIDO & .data$FLAG_SEM_SANITARIO, na.rm = TRUE),
        habitacoes_combustivel_limpo = sum(.data$FLAG_FAMILIAR_RESPONDIDO & .data$FLAG_COMBUSTIVEL_LIMPO_PRELIMINAR, na.rm = TRUE),
        habitacoes_eletricidade_iluminacao = sum(.data$FLAG_FAMILIAR_RESPONDIDO & .data$FLAG_ELETRICIDADE_ILUMINACAO_PRELIMINAR, na.rm = TRUE),
        habitacoes_com_telemovel = sum(.data$FLAG_FAMILIAR_RESPONDIDO & .data$FLAG_POSSE_TELEMOVEL, na.rm = TRUE),
        habitacoes_com_computador_tablet = sum(.data$FLAG_FAMILIAR_RESPONDIDO & .data$FLAG_POSSE_COMPUTADOR_TABLET, na.rm = TRUE),
        habitacoes_com_automovel = sum(.data$FLAG_FAMILIAR_RESPONDIDO & .data$FLAG_POSSE_AUTOMOVEL, na.rm = TRUE),
        bens_conforto_media = mean(.data$NUM_BENS_CONFORTO[.data$FLAG_FAMILIAR_RESPONDIDO], na.rm = TRUE),
        alojamentos_coletivos = sum(.data$FLAG_COLETIVO, na.rm = TRUE),
        alojamentos_coletivos_ocupados = sum(.data$FLAG_COLETIVO_OCUPADO, na.rm = TRUE),
        pessoas_em_coletivos = sum(.data$TOTAL_PESSOAS_COLETIVO_INDICADOR[.data$FLAG_COLETIVO_TOTAL_PESSOAS_VALIDO], na.rm = TRUE),
        alojamentos_com_qtd_agregados_valida = sum(.data$FLAG_FAMILIAR_RESPONDIDO & .data$FLAG_QTD_AGREGADOS_VALIDA, na.rm = TRUE),
        qtd_agregados_no_alojamento_total = sum(.data$QTD_AGREGADOS_ALOJAMENTO_INDICADOR[.data$FLAG_FAMILIAR_RESPONDIDO & .data$FLAG_QTD_AGREGADOS_VALIDA], na.rm = TRUE),
        qtd_agregados_no_alojamento_media = mean(.data$QTD_AGREGADOS_ALOJAMENTO_INDICADOR[.data$FLAG_FAMILIAR_RESPONDIDO & .data$FLAG_QTD_AGREGADOS_VALIDA], na.rm = TRUE),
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
      prop_habitacoes = safe_div(.data$habitacoes, .data$unidades_alojamento, 100),
      prop_habitacoes_ocupadas = safe_div(.data$habitacoes_ocupadas, .data$habitacoes, 100),
      prop_habitacoes_nao_ocupadas = safe_div(.data$habitacoes_nao_ocupadas, .data$habitacoes, 100),
      prop_habitacoes_respondidas = safe_div(.data$habitacoes_respondidas, .data$habitacoes_ocupadas, 100),
      prop_construcao_precaria = safe_div(.data$habitacoes_construcao_precaria, .data$habitacoes_respondidas, 100),
      prop_agua_beber_melhorada = safe_div(.data$habitacoes_agua_beber_melhorada, .data$habitacoes_respondidas, 100),
      prop_saneamento_melhorado = safe_div(.data$habitacoes_saneamento_melhorado, .data$habitacoes_respondidas, 100),
      prop_sem_sanitario = safe_div(.data$habitacoes_sem_sanitario, .data$habitacoes_respondidas, 100),
      prop_combustivel_limpo = safe_div(.data$habitacoes_combustivel_limpo, .data$habitacoes_respondidas, 100),
      prop_eletricidade_iluminacao = safe_div(.data$habitacoes_eletricidade_iluminacao, .data$habitacoes_respondidas, 100),
      prop_com_telemovel = safe_div(.data$habitacoes_com_telemovel, .data$habitacoes_respondidas, 100),
      prop_com_computador_tablet = safe_div(.data$habitacoes_com_computador_tablet, .data$habitacoes_respondidas, 100),
      prop_com_automovel = safe_div(.data$habitacoes_com_automovel, .data$habitacoes_respondidas, 100),
      prop_coletivos_ocupados = safe_div(.data$alojamentos_coletivos_ocupados, .data$alojamentos_coletivos, 100),
      tipo_resultado = "Preliminar - não oficial"
    ) |>
    corrigir_inf_nan_40()
}

calcular_distribuicao_alojamento <- function(df, grupo_cols = NULL, var, nivel, filtro_logico = NULL, top_n = Inf) {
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

calcular_bens_conforto <- function(df, grupo_cols = NULL, nivel = "País") {
  mapa <- data.frame(
    variavel = cols_bens_conforto,
    bem = c(
      "Filtro de água", "Arca/frigorífico", "Rádio", "Televisor", "TV por cabo/parabólica",
      "Gerador elétrico", "Fogão a gás", "Ventoinha", "Ar condicionado", "Máquina de costura",
      "Telemóvel", "Telefone fixo", "Computador/portátil/tablet", "Bicicleta",
      "Motorizada/mota", "Automóvel", "Canoa a motor/piroga", "Máquina de lavar roupa", "Microonda"
    ),
    stringsAsFactors = FALSE
  )

  df_uni <- df |> dplyr::filter(.data$FLAG_FAMILIAR_RESPONDIDO)
  grupo_cols <- if (is.null(grupo_cols)) character() else grupo_cols[grupo_cols %in% names(df_uni)]

  if (length(grupo_cols) == 0) {
    out <- lapply(seq_len(nrow(mapa)), function(i) {
      data.frame(
        nivel_agregacao = nivel,
        bem = mapa$bem[i],
        habitacoes_respondidas = nrow(df_uni),
        habitacoes_com_bem = sum(df_uni[[mapa$variavel[i]]] == "Sim", na.rm = TRUE),
        stringsAsFactors = FALSE
      )
    }) |>
      dplyr::bind_rows()
  } else {
    out <- lapply(seq_len(nrow(mapa)), function(i) {
      df_uni |>
        dplyr::group_by(dplyr::across(dplyr::all_of(grupo_cols))) |>
        dplyr::summarise(
          habitacoes_respondidas = dplyr::n(),
          habitacoes_com_bem = sum(.data[[mapa$variavel[i]]] == "Sim", na.rm = TRUE),
          .groups = "drop"
        ) |>
        dplyr::mutate(nivel_agregacao = nivel, bem = mapa$bem[i], .before = 1)
    }) |>
      dplyr::bind_rows()
  }

  out |>
    dplyr::mutate(
      percentual = safe_div(.data$habitacoes_com_bem, .data$habitacoes_respondidas, 100),
      tipo_resultado = "Preliminar - não oficial"
    ) |>
    corrigir_inf_nan_40()
}

# ============================================================
# 9. Calcular produtos
# ============================================================

indicadores_alojamento_pais <- calcular_metricas_alojamento(base_alojamento, NULL, "País")
indicadores_alojamento_regiao <- calcular_metricas_alojamento(base_alojamento, c("COD_REGIAO_INDICADOR"), "Região")
indicadores_alojamento_setor <- calcular_metricas_alojamento(base_alojamento, c("COD_REGIAO_INDICADOR", "COD_SETOR_INDICADOR"), "Setor")
indicadores_alojamento_dr <- calcular_metricas_alojamento(base_alojamento, c("COD_REGIAO_INDICADOR", "COD_SETOR_INDICADOR", "COD_DR_INDICADOR"), "DR")
indicadores_alojamento_meio <- calcular_metricas_alojamento(base_alojamento, c("MEIO_INDICADOR"), "Meio urbano/rural")
indicadores_alojamento_regiao_meio <- calcular_metricas_alojamento(base_alojamento, c("COD_REGIAO_INDICADOR", "MEIO_INDICADOR"), "Região x meio")

indicadores_alojamento_consolidados <- dplyr::bind_rows(
  indicadores_alojamento_pais,
  indicadores_alojamento_regiao,
  indicadores_alojamento_setor,
  indicadores_alojamento_dr,
  indicadores_alojamento_meio,
  indicadores_alojamento_regiao_meio
)

dist_tipo_unidade <- calcular_distribuicao_alojamento(base_alojamento, NULL, "TIPO_UNIDADE_INDICADOR", "País")
dist_condicao_ocupacao_familiar <- calcular_distribuicao_alojamento(base_alojamento, NULL, "CONDICAO_OCUPACAO_FAMILIAR_INDICADOR", "Habitações", function(d) d$FLAG_HABITACAO)
dist_consentimento <- calcular_distribuicao_alojamento(base_alojamento, NULL, "CONSENTIMENTO_INDICADOR", "Habitações ocupadas", function(d) d$FLAG_FAMILIAR_OCUPADO)
dist_tipo_construcao <- calcular_distribuicao_alojamento(base_alojamento, NULL, "TIPO_CONSTRUCAO_FAMILIAR_INDICADOR", "Habitações respondidas", function(d) d$FLAG_FAMILIAR_RESPONDIDO)
dist_divisoes_dormir <- calcular_distribuicao_alojamento(base_alojamento, NULL, "GRUPO_DIVISOES_DORMIR", "Habitações respondidas", function(d) d$FLAG_FAMILIAR_RESPONDIDO)
dist_estatuto_ocupacao <- calcular_distribuicao_alojamento(base_alojamento, NULL, "ESTATUTO_OCUPACAO_INDICADOR", "Habitações respondidas", function(d) d$FLAG_FAMILIAR_RESPONDIDO)
dist_material_pavimento <- calcular_distribuicao_alojamento(base_alojamento, NULL, "MATERIAL_PAVIMENTO_INDICADOR", "Habitações respondidas", function(d) d$FLAG_FAMILIAR_RESPONDIDO)
dist_material_parede <- calcular_distribuicao_alojamento(base_alojamento, NULL, "MATERIAL_PAREDE_INDICADOR", "Habitações respondidas", function(d) d$FLAG_FAMILIAR_RESPONDIDO)
dist_material_cobertura <- calcular_distribuicao_alojamento(base_alojamento, NULL, "MATERIAL_COBERTURA_INDICADOR", "Habitações respondidas", function(d) d$FLAG_FAMILIAR_RESPONDIDO)
dist_fonte_agua_alojamento <- calcular_distribuicao_alojamento(base_alojamento, NULL, "FONTE_AGUA_ALOJAMENTO_INDICADOR", "Habitações respondidas", function(d) d$FLAG_FAMILIAR_RESPONDIDO)
dist_fonte_agua_beber <- calcular_distribuicao_alojamento(base_alojamento, NULL, "FONTE_AGUA_BEBER_INDICADOR", "Habitações respondidas", function(d) d$FLAG_FAMILIAR_RESPONDIDO)
dist_instalacao_sanitaria <- calcular_distribuicao_alojamento(base_alojamento, NULL, "INSTALACAO_SANITARIA_INDICADOR", "Habitações respondidas", function(d) d$FLAG_FAMILIAR_RESPONDIDO)
dist_uso_sanitario <- calcular_distribuicao_alojamento(base_alojamento, NULL, "USO_SANITARIO_INDICADOR", "Habitações respondidas", function(d) d$FLAG_FAMILIAR_RESPONDIDO)
dist_destino_lixo <- calcular_distribuicao_alojamento(base_alojamento, NULL, "DESTINO_LIXO_INDICADOR", "Habitações respondidas", function(d) d$FLAG_FAMILIAR_RESPONDIDO)
dist_combustivel_cozinhar <- calcular_distribuicao_alojamento(base_alojamento, NULL, "COMBUSTIVEL_COZINHAR_INDICADOR", "Habitações respondidas", function(d) d$FLAG_FAMILIAR_RESPONDIDO)
dist_fonte_iluminacao <- calcular_distribuicao_alojamento(base_alojamento, NULL, "FONTE_ILUMINACAO_INDICADOR", "Habitações respondidas", function(d) d$FLAG_FAMILIAR_RESPONDIDO)
dist_grupo_bens_conforto <- calcular_distribuicao_alojamento(base_alojamento, NULL, "GRUPO_BENS_CONFORTO", "Habitações respondidas", function(d) d$FLAG_FAMILIAR_RESPONDIDO)
dist_tipo_alojamento_coletivo <- calcular_distribuicao_alojamento(base_alojamento, NULL, "TIPO_ALOJAMENTO_COLETIVO_INDICADOR", "Alojamentos coletivos", function(d) d$FLAG_COLETIVO)
dist_condicao_coletivo <- calcular_distribuicao_alojamento(base_alojamento, NULL, "CONDICAO_OCUPACAO_COLETIVO_INDICADOR", "Alojamentos coletivos", function(d) d$FLAG_COLETIVO)

bens_conforto_pais <- calcular_bens_conforto(base_alojamento, NULL, "País")
bens_conforto_regiao <- calcular_bens_conforto(base_alojamento, c("COD_REGIAO_INDICADOR"), "Região")
bens_conforto_meio <- calcular_bens_conforto(base_alojamento, c("MEIO_INDICADOR"), "Meio urbano/rural")

alojamentos_coletivos_lista <- base_alojamento |>
  dplyr::filter(.data$FLAG_COLETIVO) |>
  dplyr::select(
    dplyr::any_of(c(
      "COD_REGIAO_INDICADOR", "COD_SETOR_INDICADOR", "COD_DR_INDICADOR", "COD_LOC_INDICADOR",
      "ID_ALOJAMENTO_INDICADOR", "NOME_ALOJAMENTO_COLETIVO_INDICADOR", "TIPO_ALOJAMENTO_COLETIVO_INDICADOR",
      "CONDICAO_OCUPACAO_COLETIVO_INDICADOR", "TOTAL_PESSOAS_COLETIVO_INDICADOR"
    ))
  )

anomalias_alojamento <- base_alojamento |>
  dplyr::filter(
    (.data$FLAG_FAMILIAR_OCUPADO & .data$CONSENTIMENTO_INDICADOR %in% c("Ausente", "Recusa")) |
      (.data$FLAG_FAMILIAR_RESPONDIDO & !.data$FLAG_DIVISOES_DORMIR_VALIDA) |
      (.data$FLAG_FAMILIAR_RESPONDIDO & !.data$FLAG_QTD_AGREGADOS_VALIDA) |
      (.data$FLAG_COLETIVO_OCUPADO & !.data$FLAG_COLETIVO_TOTAL_PESSOAS_VALIDO)
  ) |>
  dplyr::select(
    dplyr::any_of(c(
      "COD_REGIAO_INDICADOR", "COD_SETOR_INDICADOR", "COD_DR_INDICADOR", "ID_ALOJAMENTO_INDICADOR",
      "TIPO_UNIDADE_INDICADOR", "CONDICAO_OCUPACAO_FAMILIAR_INDICADOR", "CONSENTIMENTO_INDICADOR",
      "DIVISOES_DORMIR_INDICADOR", "QTD_AGREGADOS_ALOJAMENTO_INDICADOR", "TIPO_ALOJAMENTO_COLETIVO_INDICADOR",
      "CONDICAO_OCUPACAO_COLETIVO_INDICADOR", "TOTAL_PESSOAS_COLETIVO_INDICADOR"
    ))
  )

diagnostico_base_alojamento <- data.frame(
  indicador = c(
    "Registros na base de alojamento",
    "Registros com id de alojamento informado",
    "Habitações",
    "Habitações ocupadas",
    "Habitações não ocupadas",
    "Habitações ocupadas com consentimento aceito",
    "Habitações respondidas com número de divisões para dormir válido",
    "Habitações respondidas com água para beber melhorada - preliminar",
    "Habitações respondidas com saneamento melhorado - preliminar",
    "Habitações respondidas sem sanitário",
    "Habitações respondidas com combustível limpo para cozinhar - preliminar",
    "Habitações respondidas com eletricidade/gerador/solar para iluminação - preliminar",
    "Alojamentos coletivos",
    "Alojamentos coletivos ocupados",
    "Pessoas declaradas em alojamentos coletivos",
    "Registros em lista de anomalias"
  ),
  valor = c(
    nrow(base_alojamento),
    sum(!valor_vazio_40(base_alojamento$ID_ALOJAMENTO_INDICADOR), na.rm = TRUE),
    sum(base_alojamento$FLAG_HABITACAO, na.rm = TRUE),
    sum(base_alojamento$FLAG_FAMILIAR_OCUPADO, na.rm = TRUE),
    sum(base_alojamento$FLAG_FAMILIAR_NAO_OCUPADO, na.rm = TRUE),
    sum(base_alojamento$FLAG_FAMILIAR_RESPONDIDO, na.rm = TRUE),
    sum(base_alojamento$FLAG_FAMILIAR_RESPONDIDO & base_alojamento$FLAG_DIVISOES_DORMIR_VALIDA, na.rm = TRUE),
    sum(base_alojamento$FLAG_FAMILIAR_RESPONDIDO & base_alojamento$FLAG_AGUA_BEBER_MELHORADA_PRELIMINAR, na.rm = TRUE),
    sum(base_alojamento$FLAG_FAMILIAR_RESPONDIDO & base_alojamento$FLAG_SANEAMENTO_MELHORADO_PRELIMINAR, na.rm = TRUE),
    sum(base_alojamento$FLAG_FAMILIAR_RESPONDIDO & base_alojamento$FLAG_SEM_SANITARIO, na.rm = TRUE),
    sum(base_alojamento$FLAG_FAMILIAR_RESPONDIDO & base_alojamento$FLAG_COMBUSTIVEL_LIMPO_PRELIMINAR, na.rm = TRUE),
    sum(base_alojamento$FLAG_FAMILIAR_RESPONDIDO & base_alojamento$FLAG_ELETRICIDADE_ILUMINACAO_PRELIMINAR, na.rm = TRUE),
    sum(base_alojamento$FLAG_COLETIVO, na.rm = TRUE),
    sum(base_alojamento$FLAG_COLETIVO_OCUPADO, na.rm = TRUE),
    sum(base_alojamento$TOTAL_PESSOAS_COLETIVO_INDICADOR[base_alojamento$FLAG_COLETIVO_TOTAL_PESSOAS_VALIDO], na.rm = TRUE),
    nrow(anomalias_alojamento)
  ),
  stringsAsFactors = FALSE
) |>
  dplyr::mutate(
    percentual_sobre_base = safe_div(.data$valor, nrow(base_alojamento), 100),
    tipo_resultado = "Diagnóstico preliminar"
  ) |>
  corrigir_inf_nan_40()

# ============================================================
# 10. Salvar produtos
# ============================================================

pasta_ind_alojamento <- if (exists("pastas_indicadores", inherits = TRUE) && "indicadores_alojamento" %in% names(pastas_indicadores)) {
  criar_pasta(pastas_indicadores$indicadores_alojamento)
} else {
  criar_pasta(file.path(pasta_raiz, "output_indicadores_preliminares_rgph4", "indicadores_alojamento"))
}

pasta_graficos <- criar_pasta(pastas_indicadores$graficos)

produtos_alojamento <- list(
  base_alojamento = base_alojamento,
  variaveis_alojamento_detectadas = variaveis_alojamento_detectadas,
  diagnostico_base_alojamento = diagnostico_base_alojamento,
  indicadores_alojamento_pais = indicadores_alojamento_pais,
  indicadores_alojamento_regiao = indicadores_alojamento_regiao,
  indicadores_alojamento_setor = indicadores_alojamento_setor,
  indicadores_alojamento_dr = indicadores_alojamento_dr,
  indicadores_alojamento_meio = indicadores_alojamento_meio,
  indicadores_alojamento_regiao_meio = indicadores_alojamento_regiao_meio,
  indicadores_alojamento_consolidados = indicadores_alojamento_consolidados,
  dist_tipo_unidade = dist_tipo_unidade,
  dist_condicao_ocupacao_familiar = dist_condicao_ocupacao_familiar,
  dist_consentimento = dist_consentimento,
  dist_tipo_construcao = dist_tipo_construcao,
  dist_divisoes_dormir = dist_divisoes_dormir,
  dist_estatuto_ocupacao = dist_estatuto_ocupacao,
  dist_material_pavimento = dist_material_pavimento,
  dist_material_parede = dist_material_parede,
  dist_material_cobertura = dist_material_cobertura,
  dist_fonte_agua_alojamento = dist_fonte_agua_alojamento,
  dist_fonte_agua_beber = dist_fonte_agua_beber,
  dist_instalacao_sanitaria = dist_instalacao_sanitaria,
  dist_uso_sanitario = dist_uso_sanitario,
  dist_destino_lixo = dist_destino_lixo,
  dist_combustivel_cozinhar = dist_combustivel_cozinhar,
  dist_fonte_iluminacao = dist_fonte_iluminacao,
  dist_grupo_bens_conforto = dist_grupo_bens_conforto,
  dist_tipo_alojamento_coletivo = dist_tipo_alojamento_coletivo,
  dist_condicao_coletivo = dist_condicao_coletivo,
  bens_conforto_pais = bens_conforto_pais,
  bens_conforto_regiao = bens_conforto_regiao,
  bens_conforto_meio = bens_conforto_meio,
  alojamentos_coletivos_lista = alojamentos_coletivos_lista,
  anomalias_alojamento = anomalias_alojamento
)

arquivo_produtos_40_rds <- file.path(pasta_ind_alojamento, paste0("produtos_indicadores_alojamento_", id_execucao_indicadores, ".rds"))
arquivo_produtos_40_atual_rds <- file.path(pasta_ind_alojamento, "produtos_indicadores_alojamento_atual.rds")
arquivo_base_40_rds <- file.path(pasta_ind_alojamento, paste0("base_alojamento_", id_execucao_indicadores, ".rds"))
arquivo_base_40_atual_rds <- file.path(pasta_ind_alojamento, "base_alojamento_atual.rds")

salvar_rds_seguro(produtos_alojamento, arquivo_produtos_40_rds)
salvar_rds_seguro(produtos_alojamento, arquivo_produtos_40_atual_rds)
salvar_rds_seguro(base_alojamento, arquivo_base_40_rds)
salvar_rds_seguro(base_alojamento, arquivo_base_40_atual_rds)

tabelas_csv <- list(
  variaveis_alojamento_detectadas = variaveis_alojamento_detectadas,
  diagnostico_base_alojamento = diagnostico_base_alojamento,
  indicadores_alojamento_pais = indicadores_alojamento_pais,
  indicadores_alojamento_regiao = indicadores_alojamento_regiao,
  indicadores_alojamento_setor = indicadores_alojamento_setor,
  indicadores_alojamento_dr = indicadores_alojamento_dr,
  indicadores_alojamento_meio = indicadores_alojamento_meio,
  indicadores_alojamento_regiao_meio = indicadores_alojamento_regiao_meio,
  indicadores_alojamento_consolidados = indicadores_alojamento_consolidados,
  dist_tipo_unidade = dist_tipo_unidade,
  dist_condicao_ocupacao_familiar = dist_condicao_ocupacao_familiar,
  dist_consentimento = dist_consentimento,
  dist_tipo_construcao = dist_tipo_construcao,
  dist_divisoes_dormir = dist_divisoes_dormir,
  dist_estatuto_ocupacao = dist_estatuto_ocupacao,
  dist_material_pavimento = dist_material_pavimento,
  dist_material_parede = dist_material_parede,
  dist_material_cobertura = dist_material_cobertura,
  dist_fonte_agua_alojamento = dist_fonte_agua_alojamento,
  dist_fonte_agua_beber = dist_fonte_agua_beber,
  dist_instalacao_sanitaria = dist_instalacao_sanitaria,
  dist_uso_sanitario = dist_uso_sanitario,
  dist_destino_lixo = dist_destino_lixo,
  dist_combustivel_cozinhar = dist_combustivel_cozinhar,
  dist_fonte_iluminacao = dist_fonte_iluminacao,
  dist_grupo_bens_conforto = dist_grupo_bens_conforto,
  dist_tipo_alojamento_coletivo = dist_tipo_alojamento_coletivo,
  dist_condicao_coletivo = dist_condicao_coletivo,
  bens_conforto_pais = bens_conforto_pais,
  bens_conforto_regiao = bens_conforto_regiao,
  bens_conforto_meio = bens_conforto_meio,
  alojamentos_coletivos_lista = alojamentos_coletivos_lista,
  anomalias_alojamento = anomalias_alojamento
)

arquivos_csv_gerados <- list()
for (nm in names(tabelas_csv)) {
  arq <- file.path(pasta_ind_alojamento, paste0(nm, "_", id_execucao_indicadores, ".csv"))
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
  grafico_agua_regiao <- file.path(pasta_graficos, paste0("grafico_agua_beber_melhorada_regiao_", id_execucao_indicadores, ".png"))
  tryCatch({
    dados <- indicadores_alojamento_regiao |>
      dplyr::filter(!is.na(.data$prop_agua_beber_melhorada)) |>
      dplyr::mutate(COD_REGIAO_PLOT = stats::reorder(as.character(.data$COD_REGIAO_INDICADOR), .data$prop_agua_beber_melhorada))

    if (nrow(dados) > 0) {
      p <- ggplot2::ggplot(dados, ggplot2::aes(x = .data$COD_REGIAO_PLOT, y = .data$prop_agua_beber_melhorada)) +
        ggplot2::geom_col() +
        ggplot2::coord_flip() +
        ggplot2::labs(title = "Habitações com água para beber melhorada por região - preliminar", x = "Região", y = "Percentual (%)") +
        ggplot2::theme_minimal()
      ggplot2::ggsave(grafico_agua_regiao, p, width = 9, height = 5, dpi = 120)
      arquivos_graficos <- dplyr::bind_rows(arquivos_graficos, registrar_grafico("Água para beber melhorada por região", grafico_agua_regiao, "gerado"))
    } else {
      arquivos_graficos <- dplyr::bind_rows(arquivos_graficos, registrar_grafico("Água para beber melhorada por região", grafico_agua_regiao, "não gerado: tabela vazia"))
    }
  }, error = function(e) {
    arquivos_graficos <<- dplyr::bind_rows(arquivos_graficos, registrar_grafico("Água para beber melhorada por região", grafico_agua_regiao, paste("erro:", conditionMessage(e))))
  })

  grafico_saneamento_regiao <- file.path(pasta_graficos, paste0("grafico_saneamento_melhorado_regiao_", id_execucao_indicadores, ".png"))
  tryCatch({
    dados <- indicadores_alojamento_regiao |>
      dplyr::filter(!is.na(.data$prop_saneamento_melhorado)) |>
      dplyr::mutate(COD_REGIAO_PLOT = stats::reorder(as.character(.data$COD_REGIAO_INDICADOR), .data$prop_saneamento_melhorado))

    if (nrow(dados) > 0) {
      p <- ggplot2::ggplot(dados, ggplot2::aes(x = .data$COD_REGIAO_PLOT, y = .data$prop_saneamento_melhorado)) +
        ggplot2::geom_col() +
        ggplot2::coord_flip() +
        ggplot2::labs(title = "Habitações com saneamento melhorado por região - preliminar", x = "Região", y = "Percentual (%)") +
        ggplot2::theme_minimal()
      ggplot2::ggsave(grafico_saneamento_regiao, p, width = 9, height = 5, dpi = 120)
      arquivos_graficos <- dplyr::bind_rows(arquivos_graficos, registrar_grafico("Saneamento melhorado por região", grafico_saneamento_regiao, "gerado"))
    } else {
      arquivos_graficos <- dplyr::bind_rows(arquivos_graficos, registrar_grafico("Saneamento melhorado por região", grafico_saneamento_regiao, "não gerado: tabela vazia"))
    }
  }, error = function(e) {
    arquivos_graficos <<- dplyr::bind_rows(arquivos_graficos, registrar_grafico("Saneamento melhorado por região", grafico_saneamento_regiao, paste("erro:", conditionMessage(e))))
  })

  grafico_combustivel <- file.path(pasta_graficos, paste0("grafico_combustivel_cozinhar_", id_execucao_indicadores, ".png"))
  tryCatch({
    dados <- dist_combustivel_cozinhar |>
      dplyr::filter(!is.na(.data$CATEGORIA), .data$CATEGORIA != "Não informado") |>
      dplyr::mutate(CATEGORIA_PLOT = stats::reorder(as.character(.data$CATEGORIA), .data$frequencia))

    if (nrow(dados) > 0) {
      p <- ggplot2::ggplot(dados, ggplot2::aes(x = .data$CATEGORIA_PLOT, y = .data$frequencia)) +
        ggplot2::geom_col() +
        ggplot2::coord_flip() +
        ggplot2::labs(title = "Combustível mais usado para cozinhar - preliminar", x = NULL, y = "Habitações") +
        ggplot2::theme_minimal()
      ggplot2::ggsave(grafico_combustivel, p, width = 9, height = 5, dpi = 120)
      arquivos_graficos <- dplyr::bind_rows(arquivos_graficos, registrar_grafico("Combustível para cozinhar", grafico_combustivel, "gerado"))
    } else {
      arquivos_graficos <- dplyr::bind_rows(arquivos_graficos, registrar_grafico("Combustível para cozinhar", grafico_combustivel, "não gerado: tabela vazia"))
    }
  }, error = function(e) {
    arquivos_graficos <<- dplyr::bind_rows(arquivos_graficos, registrar_grafico("Combustível para cozinhar", grafico_combustivel, paste("erro:", conditionMessage(e))))
  })

  grafico_bens <- file.path(pasta_graficos, paste0("grafico_bens_conforto_", id_execucao_indicadores, ".png"))
  tryCatch({
    dados <- bens_conforto_pais |>
      dplyr::filter(!is.na(.data$percentual)) |>
      dplyr::mutate(BEM_PLOT = stats::reorder(as.character(.data$bem), .data$percentual))

    if (nrow(dados) > 0) {
      p <- ggplot2::ggplot(dados, ggplot2::aes(x = .data$BEM_PLOT, y = .data$percentual)) +
        ggplot2::geom_col() +
        ggplot2::coord_flip() +
        ggplot2::labs(title = "Bens/meios de conforto nas habitações respondidas - preliminar", x = NULL, y = "Percentual (%)") +
        ggplot2::theme_minimal()
      ggplot2::ggsave(grafico_bens, p, width = 9, height = 7, dpi = 120)
      arquivos_graficos <- dplyr::bind_rows(arquivos_graficos, registrar_grafico("Bens/meios de conforto", grafico_bens, "gerado"))
    } else {
      arquivos_graficos <- dplyr::bind_rows(arquivos_graficos, registrar_grafico("Bens/meios de conforto", grafico_bens, "não gerado: tabela vazia"))
    }
  }, error = function(e) {
    arquivos_graficos <<- dplyr::bind_rows(arquivos_graficos, registrar_grafico("Bens/meios de conforto", grafico_bens, paste("erro:", conditionMessage(e))))
  })
} else {
  arquivos_graficos <- data.frame(
    grafico = c("Água para beber melhorada por região", "Saneamento melhorado por região", "Combustível para cozinhar", "Bens/meios de conforto"),
    arquivo = NA_character_,
    status = "não gerado: pacote ggplot2 ausente",
    stringsAsFactors = FALSE
  )
}

salvar_csv_seguro(
  arquivos_graficos,
  file.path(pasta_ind_alojamento, paste0("graficos_indicadores_alojamento_", id_execucao_indicadores, ".csv"))
)

# ============================================================
# 12. Relatório HTML
# ============================================================

formatar_indicadores_chave_40 <- function(df_pais) {
  campos <- c(
    "unidades_alojamento",
    "habitacoes",
    "habitacoes_ocupadas",
    "prop_habitacoes_ocupadas",
    "habitacoes_respondidas",
    "prop_habitacoes_respondidas",
    "prop_construcao_precaria",
    "divisoes_dormir_media",
    "prop_agua_beber_melhorada",
    "prop_saneamento_melhorado",
    "prop_sem_sanitario",
    "prop_combustivel_limpo",
    "prop_eletricidade_iluminacao",
    "prop_com_telemovel",
    "prop_com_computador_tablet",
    "prop_com_automovel",
    "bens_conforto_media",
    "alojamentos_coletivos",
    "pessoas_em_coletivos"
  )

  rotulos <- c(
    "Unidades de alojamento",
    "Habitações",
    "Habitações ocupadas",
    "Habitações ocupadas (%)",
    "Habitações ocupadas com consentimento aceito",
    "Habitações ocupadas com consentimento aceito (%)",
    "Habitações respondidas em construção precária (%)",
    "Número médio de divisões para dormir",
    "Habitações com água para beber melhorada - preliminar (%)",
    "Habitações com saneamento melhorado - preliminar (%)",
    "Habitações sem sanitário (%)",
    "Habitações com combustível limpo para cozinhar - preliminar (%)",
    "Habitações com rede/gerador/solar para iluminação - preliminar (%)",
    "Habitações com telemóvel (%)",
    "Habitações com computador/portátil/tablet (%)",
    "Habitações com automóvel (%)",
    "Número médio de bens/meios de conforto",
    "Alojamentos coletivos",
    "Pessoas declaradas em alojamentos coletivos"
  )

  valores <- vapply(campos, function(campo) {
    if (campo %in% names(df_pais)) as.numeric(df_pais[[campo]][1]) else NA_real_
  }, numeric(1))

  data.frame(indicador = rotulos, valor = round(valores, 3), stringsAsFactors = FALSE)
}

indicadores_chave_40 <- formatar_indicadores_chave_40(indicadores_alojamento_pais)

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

corpo_relatorio_40 <- paste0(
  "<h1>RGPH4 - Indicadores preliminares de alojamento</h1>",
  "<p><strong>ID da execução:</strong> <span class='mono'>", esc_html(id_execucao_indicadores), "</span></p>",
  "<p><strong>Data/hora:</strong> ", esc_html(format(Sys.time(), "%Y-%m-%d %H:%M:%S")), "</p>",
  "<div class='nota'><strong>Aviso metodológico:</strong> Indicadores preliminares, internos e não oficiais. As classificações de água, saneamento, combustível limpo e iluminação são sintéticas e preliminares para controle operacional, devendo ser revistas para a produção oficial.</div>",
  "<h2>1. Indicadores-chave - país</h2>", criar_tabela_html(indicadores_chave_40),
  "<h2>2. Diagnóstico da base de alojamento</h2>", criar_tabela_html(diagnostico_base_alojamento),
  "<h2>3. Variáveis de alojamento detectadas</h2>", criar_tabela_html(variaveis_alojamento_detectadas),
  "<h2>4. Indicadores por região</h2>", criar_tabela_html(indicadores_alojamento_regiao),
  "<h2>5. Indicadores por meio urbano/rural</h2>", criar_tabela_html(indicadores_alojamento_meio),
  "<h2>6. Tipo de unidade e ocupação</h2>", criar_tabela_html(dplyr::bind_rows(dist_tipo_unidade, dist_condicao_ocupacao_familiar, dist_consentimento)),
  "<h2>7. Características físicas da habitação</h2>", criar_tabela_html(dplyr::bind_rows(dist_tipo_construcao, dist_divisoes_dormir, dist_material_pavimento, dist_material_parede, dist_material_cobertura)),
  "<h2>8. Água, saneamento, lixo, combustível e iluminação</h2>", criar_tabela_html(dplyr::bind_rows(dist_fonte_agua_beber, dist_instalacao_sanitaria, dist_uso_sanitario, dist_destino_lixo, dist_combustivel_cozinhar, dist_fonte_iluminacao)),
  "<h2>9. Bens e meios de conforto</h2>", criar_tabela_html(bens_conforto_pais),
  "<h2>10. Alojamentos coletivos</h2>", criar_tabela_html(dplyr::bind_rows(dist_tipo_alojamento_coletivo, dist_condicao_coletivo)),
  "<h2>11. Lista preliminar de alojamentos coletivos</h2>", criar_tabela_html(utils::head(alojamentos_coletivos_lista, 200)),
  "<h2>12. Lista preliminar de anomalias</h2>", criar_tabela_html(utils::head(anomalias_alojamento, 200)),
  "<h2>13. Gráficos exploratórios</h2>", html_graficos,
  "<h2>14. Arquivos gerados</h2>", criar_tabela_html(dplyr::bind_rows(
    data.frame(produto = "produtos_indicadores_alojamento_rds", tipo = "rds", arquivo = arquivo_produtos_40_rds, linhas = NA_integer_, colunas = NA_integer_, stringsAsFactors = FALSE),
    arquivos_csv_gerados,
    data.frame(produto = arquivos_graficos$grafico, tipo = "png", arquivo = arquivos_graficos$arquivo, linhas = NA_integer_, colunas = NA_integer_, stringsAsFactors = FALSE)
  )),
  "<div class='rodape'>Relatório gerado automaticamente pelo script 40_calcular_indicadores_alojamento.R.</div>"
)

arquivo_relatorio_40 <- file.path(pasta_ind_alojamento, paste0("relatorio_indicadores_alojamento_", id_execucao_indicadores, ".html"))
gerar_html_simples("RGPH4 - Indicadores preliminares de alojamento", corpo_relatorio_40, arquivo_relatorio_40)

arquivo_relatorio_40_relatorios <- file.path(pastas_indicadores$relatorios, paste0("relatorio_indicadores_alojamento_", id_execucao_indicadores, ".html"))
gerar_html_simples("RGPH4 - Indicadores preliminares de alojamento", corpo_relatorio_40, arquivo_relatorio_40_relatorios)

# ============================================================
# 13. Resumo final
# ============================================================

fim_script_40 <- Sys.time()
duracao_script_40 <- difftime(fim_script_40, inicio_script_40, units = "secs")

resumo_execucao_script_40 <- data.frame(
  id_execucao_indicadores = id_execucao_indicadores,
  script = "40_calcular_indicadores_alojamento.R",
  inicio = format(inicio_script_40, "%Y-%m-%d %H:%M:%S"),
  fim = format(fim_script_40, "%Y-%m-%d %H:%M:%S"),
  duracao_segundos = as.numeric(duracao_script_40),
  registros_alojamento = nrow(base_alojamento),
  habitacoes = indicadores_alojamento_pais$habitacoes[1],
  habitacoes_ocupadas = indicadores_alojamento_pais$habitacoes_ocupadas[1],
  habitacoes_respondidas = indicadores_alojamento_pais$habitacoes_respondidas[1],
  prop_agua_beber_melhorada = indicadores_alojamento_pais$prop_agua_beber_melhorada[1],
  prop_saneamento_melhorado = indicadores_alojamento_pais$prop_saneamento_melhorado[1],
  alojamentos_coletivos = indicadores_alojamento_pais$alojamentos_coletivos[1],
  arquivo_produtos_rds = arquivo_produtos_40_rds,
  relatorio_html = arquivo_relatorio_40,
  stringsAsFactors = FALSE
)

salvar_csv_seguro(resumo_execucao_script_40, file.path(pasta_ind_alojamento, paste0("resumo_execucao_script_40_", id_execucao_indicadores, ".csv")))
salvar_rds_seguro(resumo_execucao_script_40, file.path(pasta_ind_alojamento, paste0("resumo_execucao_script_40_", id_execucao_indicadores, ".rds")))

cat("\nIndicadores preliminares de alojamento calculados.\n")
cat("Registros na base de alojamento:", nrow(base_alojamento), "\n")
cat("Habitações:", indicadores_alojamento_pais$habitacoes[1], "\n")
cat("Habitações ocupadas:", indicadores_alojamento_pais$habitacoes_ocupadas[1], "\n")
cat("Habitações respondidas:", indicadores_alojamento_pais$habitacoes_respondidas[1], "\n")
cat("Água para beber melhorada - preliminar (%):", round(indicadores_alojamento_pais$prop_agua_beber_melhorada[1], 2), "\n")
cat("Saneamento melhorado - preliminar (%):", round(indicadores_alojamento_pais$prop_saneamento_melhorado[1], 2), "\n")
cat("Alojamentos coletivos:", indicadores_alojamento_pais$alojamentos_coletivos[1], "\n")
cat("Produtos RDS:", arquivo_produtos_40_rds, "\n")
cat("Relatório HTML:", arquivo_relatorio_40, "\n")
cat("Duração:", round(as.numeric(duracao_script_40), 2), "segundos\n")
cat("============================================================\n")
