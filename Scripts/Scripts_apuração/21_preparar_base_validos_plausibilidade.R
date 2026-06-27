# ============================================================================
# Script: 21_preparar_base_validos_plausibilidade.R
# Projeto: RGPH4 - Validação de fluxo, valores válidos e plausibilidade
# Objetivo:
#   Aplicar, nas bases de validação, as regras de universo/preenchimento
#   preparadas pelo script 20d e recodificar SOMENTE os casos de não resposta.
#
# Fontes:
#   - regras_codificacao_plausibilidade.rds
#   - dicionario_plausibilidade.rds
#   - bases de validação em output_validacao_rgph4/bases_validacao
#
# Regras de recodificação implementadas:
#   Variáveis N:
#     - não resposta = -9, -99, -999, -9999 conforme tamanho no dicionário;
#     - não se aplica = mantém valor original;
#     - inválidos = mantém valor original.
#
#   Variáveis A:
#     - alfanuméricas categóricas: valores válidos recebem zeros à esquerda;
#     - textos abertos/não categóricos: mantém texto original;
#     - tamanho mínimo de plausibilidade = 2;
#     - não resposta = 99, 999, 9999 conforme tamanho de plausibilidade;
#     - se houver colisão com categoria válida, aumenta o tamanho em 1 posição;
#     - não se aplica = mantém valor original;
#     - inválidos = mantém valor original.
#
# Segurança:
#   - tipo e tamanho são consultados sempre no dicionario_plausibilidade.rds;
#   - regras que não puderem ser avaliadas de forma segura não são aplicadas;
#   - nunca grava textos como "NÃO SE APLICA" ou "NÃO RESPOSTA" no valor da variável.
# ============================================================================

suppressPackageStartupMessages({
  library(dplyr)
  library(stringr)
  library(readr)
  library(openxlsx)
  library(tidyr)
  library(purrr)
})

# ----------------------------------------------------------------------------
# 1. Parâmetros gerais
# ----------------------------------------------------------------------------

pasta_regras <- "C:\\Users\\AI-TIC--03\\Documents\\Guine Buissau\\Análise de dados\\output_plausibilidade_rgph4\\01_regras_e_dicionarios"
pasta_bases_entrada <- "C:\\Users\\AI-TIC--03\\Documents\\Guine Buissau\\Análise de dados\\output_validacao_rgph4\\bases_validacao"
pasta_saida <- "C:\\Users\\AI-TIC--03\\Documents\\Guine Buissau\\Análise de dados\\output_plausibilidade_rgph4\\02_bases_plausibilidade"

if (!dir.exists(pasta_saida)) dir.create(pasta_saida, recursive = TRUE, showWarnings = FALSE)

pasta_bases_recodificadas <- file.path(pasta_saida, "bases_recodificadas")
if (!dir.exists(pasta_bases_recodificadas)) dir.create(pasta_bases_recodificadas, recursive = TRUE, showWarnings = FALSE)

arquivo_regras_codificacao <- file.path(pasta_regras, "regras_codificacao_plausibilidade.rds")
arquivo_dicionario_plausibilidade <- file.path(pasta_regras, "dicionario_plausibilidade.rds")

saida_rds <- file.path(pasta_saida, "base_validos_plausibilidade.rds")
saida_csv <- file.path(pasta_saida, "base_validos_plausibilidade.csv")
saida_xlsx <- file.path(pasta_saida, "base_validos_plausibilidade.xlsx")
saida_relatorio <- file.path(pasta_saida, "relatorio_preparacao_base_validos_plausibilidade.xlsx")

# ----------------------------------------------------------------------------
# 2. Funções auxiliares gerais
# ----------------------------------------------------------------------------

normalizar_texto <- function(x) {
  x <- as.character(x)
  x <- stringr::str_squish(x)
  x[x %in% c("", "NA", "NaN", "NULL", "null")] <- NA_character_
  x
}

normalizar_status <- function(x) {
  x <- normalizar_texto(x)
  x <- dplyr::if_else(is.na(x), "Valor inválido", x)
  x <- dplyr::if_else(stringr::str_to_lower(x) == "indefinido", "Valor inválido", x)
  x
}

normalizar_tipo <- function(x) {
  x <- stringr::str_to_upper(normalizar_texto(x))
  dplyr::case_when(
    x %in% c("N", "NUM", "NUMERICO", "NUMÉRICO", "NUMBER", "INTEGER", "DOUBLE") ~ "N",
    x %in% c("A", "ALFA", "ALFANUMERICO", "ALFANUMÉRICO", "CHAR", "CHARACTER", "TEXT") ~ "A",
    TRUE ~ x
  )
}

normalizar_tamanho <- function(x) {
  x <- normalizar_texto(x)
  suppressWarnings(as.integer(stringr::str_extract(x, "\\d+")))
}

padronizar_nomes_colunas <- function(df) {
  names(df) <- names(df) %>%
    stringr::str_replace_all("\\s+", "_") %>%
    stringr::str_replace_all("[^A-Za-z0-9_]", "_") %>%
    stringr::str_to_lower()
  df
}

converter_vazio_para_na <- function(df) {
  df %>% mutate(across(where(is.character), ~ na_if(str_squish(.x), "")))
}

coluna_ou_na <- function(df, possibilidades) {
  nomes <- names(df)
  achou <- possibilidades[possibilidades %in% nomes]
  if (length(achou) == 0) return(rep(NA_character_, nrow(df)))
  df[[achou[1]]]
}

padronizar_expressao_r <- function(x) {
  x <- normalizar_texto(x)
  stringr::str_replace_all(
    x,
    "\\bIDADE_INDIVIDUO_EM_ANOS\\b",
    "IDADE_INDIVIDUO_EM_ANOS_SERVIDOR"
  )
}

decodificar_entidades_html <- function(x) {
  x <- as.character(x)
  x <- stringr::str_replace_all(x, "&quot;", '"')
  x <- stringr::str_replace_all(x, "&quot", '"')
  x <- stringr::str_replace_all(x, "&#34;", '"')
  x <- stringr::str_replace_all(x, "&apos;", "'")
  x <- stringr::str_replace_all(x, "&#39;", "'")
  x <- stringr::str_replace_all(x, "&lt;", "<")
  x <- stringr::str_replace_all(x, "&gt;", ">")
  x <- stringr::str_replace_all(x, "&amp;", "&")
  x
}

preparar_saida_csv <- function(df) {
  df %>% mutate(across(where(is.character), decodificar_entidades_html))
}

write_csv_limpo <- function(df, arquivo, na = "") {
  readr::write_excel_csv2(preparar_saida_csv(df), arquivo, na = na)
}

PL_NUM <- function(x) {
  if (is.factor(x)) x <- as.character(x)
  x <- as.character(x)
  x <- stringr::str_replace_all(x, ",", ".")
  suppressWarnings(as.numeric(x))
}

PL_TXT <- function(x) {
  if (is.factor(x)) x <- as.character(x)
  as.character(x)
}

PL_VAZIO <- function(x) {
  x <- as.character(x)
  is.na(x) | stringr::str_squish(x) == ""
}

# ----------------------------------------------------------------------------
# 3. Leitura das regras do 20d
# ----------------------------------------------------------------------------

if (!file.exists(arquivo_regras_codificacao)) {
  stop(
    "Arquivo de regras preparado pelo 20d não encontrado: ",
    arquivo_regras_codificacao,
    "\nExecute antes o script 20d_preparar_regras_codificacao_plausibilidade.R.",
    call. = FALSE
  )
}

base_validos <- readRDS(arquivo_regras_codificacao)

if (!inherits(base_validos, "data.frame")) {
  stop("regras_codificacao_plausibilidade.rds não contém data.frame/tibble.", call. = FALSE)
}

base_validos <- base_validos %>%
  as_tibble() %>%
  padronizar_nomes_colunas() %>%
  converter_vazio_para_na() %>%
  mutate(
    modulo = normalizar_texto(coluna_ou_na(cur_data(), c("modulo"))),
    variavel = normalizar_texto(coluna_ou_na(cur_data(), c("variavel"))),
    ordem_xml = suppressWarnings(as.integer(coluna_ou_na(cur_data(), c("ordem_xml", "ordem", "order")))),
    regra_codificacao_r = padronizar_expressao_r(coluna_ou_na(cur_data(), c("regra_codificacao_r", "regra_preenchimento_r"))),
    regra_preenchimento_r = regra_codificacao_r,
    regra_preenchimento_base_plausibilidade = regra_codificacao_r,
    tem_regra_preenchimento = !is.na(regra_preenchimento_r) &
      regra_preenchimento_r != "TRUE ou regra não identificada automaticamente",
    tem_regra_base_plausibilidade = tem_regra_preenchimento,
    status_preparacao = normalizar_status(coluna_ou_na(cur_data(), c("status_preparacao", "status_regra", "status"))),
    problema_preparacao = normalizar_texto(coluna_ou_na(cur_data(), c("problema_preparacao"))),
    arquivo_origem = normalizar_texto(coluna_ou_na(cur_data(), c("arquivo_origem"))),
    question = normalizar_texto(coluna_ou_na(cur_data(), c("question"))),
    descricao = normalizar_texto(coluna_ou_na(cur_data(), c("descricao", "descricao_variavel"))),
    tipo = normalizar_tipo(coluna_ou_na(cur_data(), c("tipo", "tipo_xml"))),
    tamanho = normalizar_tamanho(coluna_ou_na(cur_data(), c("tamanho", "tamanho_xml"))),
    status_regra = normalizar_status(coluna_ou_na(cur_data(), c("status_regra", "status"))),
    observacao_varredura = normalizar_texto(coluna_ou_na(cur_data(), c("observacao_varredura", "observacao")))
  )

# ----------------------------------------------------------------------------
# 4. Leitura do dicionário de plausibilidade
# ----------------------------------------------------------------------------

if (!file.exists(arquivo_dicionario_plausibilidade)) {
  stop("Dicionário de plausibilidade não encontrado: ", arquivo_dicionario_plausibilidade, call. = FALSE)
}

dicionario_plausibilidade <- readRDS(arquivo_dicionario_plausibilidade)

if (!inherits(dicionario_plausibilidade, "data.frame")) {
  stop("dicionario_plausibilidade.rds não contém data.frame/tibble.", call. = FALSE)
}

dicionario_plausibilidade <- dicionario_plausibilidade %>%
  as_tibble() %>%
  padronizar_nomes_colunas() %>%
  converter_vazio_para_na() %>%
  mutate(
    modulo = normalizar_texto(coluna_ou_na(cur_data(), c("modulo", "modulo_rgph"))),
    variavel = normalizar_texto(coluna_ou_na(cur_data(), c("variavel", "variable", "nome_variavel"))),
    tipo = normalizar_tipo(coluna_ou_na(cur_data(), c("tipo", "tipo_xml"))),
    tamanho = normalizar_tamanho(coluna_ou_na(cur_data(), c("tamanho", "tamanho_xml"))),
    valor = normalizar_texto(coluna_ou_na(cur_data(), c("valor", "codigo", "código", "code"))),
    designacao = normalizar_texto(coluna_ou_na(cur_data(), c("designacao", "designação", "descricao_valor", "label_valor")))
  )

texto_codigo_especial <- function(x) {
  x <- stringr::str_to_lower(normalizar_texto(x))
  x <- iconv(x, from = "UTF-8", to = "ASCII//TRANSLIT")
  dplyr::coalesce(x, "")
}

eh_designacao_nao_resposta <- function(x) {
  stringr::str_detect(texto_codigo_especial(x), "nao resposta|nao responde|sem resposta|recusa|\\bnr\\b")
}

eh_designacao_nao_se_aplica <- function(x) {
  stringr::str_detect(texto_codigo_especial(x), "nao se aplica|nao aplicavel|fora do universo|\\bna\\b")
}

eh_designacao_especial <- function(x) {
  eh_designacao_nao_resposta(x) | eh_designacao_nao_se_aplica(x)
}

filtrar_dicionario_variavel <- function(modulo, variavel) {
  x <- dicionario_plausibilidade %>%
    filter(.data$variavel == !!variavel)

  if (!is.na(modulo) && "modulo" %in% names(x)) {
    x_modulo <- x %>% filter(is.na(.data$modulo) | .data$modulo == !!modulo)
    if (nrow(x_modulo) > 0) x <- x_modulo
  }

  x
}

buscar_metadados_variavel <- function(modulo, variavel) {
  x <- filtrar_dicionario_variavel(modulo, variavel)

  if (nrow(x) == 0) {
    return(tibble(tipo = NA_character_, tamanho = NA_integer_))
  }

  tipo_x <- x$tipo[!is.na(x$tipo)]
  tamanho_x <- x$tamanho[!is.na(x$tamanho)]

  tibble(
    tipo = if (length(tipo_x) == 0) NA_character_ else normalizar_tipo(tipo_x[1]),
    tamanho = if (length(tamanho_x) == 0) NA_integer_ else normalizar_tamanho(tamanho_x[1])
  )
}

valores_validos_variavel <- function(modulo, variavel) {
  filtrar_dicionario_variavel(modulo, variavel) %>%
    filter(!is.na(.data$valor)) %>%
    filter(!eh_designacao_especial(.data$designacao)) %>%
    pull(.data$valor) %>%
    normalizar_texto() %>%
    unique()
}

variavel_alfanumerica_categorica <- function(modulo, variavel, tipo_variavel) {
  tipo_variavel <- normalizar_tipo(tipo_variavel)
  if (!identical(tipo_variavel, "A")) return(FALSE)
  length(valores_validos_variavel(modulo, variavel)) > 0
}

calcular_tamanho_plausibilidade_a <- function(modulo, variavel, tamanho_variavel) {
  tamanho <- suppressWarnings(as.integer(tamanho_variavel))
  if (is.na(tamanho) || tamanho < 2) tamanho <- 2

  validos <- valores_validos_variavel(modulo, variavel)
  validos <- validos[!is.na(validos)]

  repeat {
    codigo_nr <- paste(rep("9", tamanho), collapse = "")
    validos_pad <- stringr::str_pad(validos, width = tamanho, side = "left", pad = "0")

    if (!(codigo_nr %in% validos_pad)) return(tamanho)
    tamanho <- tamanho + 1
  }
}

codigo_nao_resposta_padrao <- function(tipo_variavel, tamanho_variavel, modulo, variavel) {
  tipo_variavel <- normalizar_tipo(tipo_variavel)

  if (identical(tipo_variavel, "N")) {
    tamanho <- suppressWarnings(as.integer(tamanho_variavel))
    if (is.na(tamanho) || tamanho <= 0) return(NA_real_)
    return(-1 * as.numeric(paste(rep("9", tamanho), collapse = "")))
  }

  if (identical(tipo_variavel, "A")) {
    tamanho <- calcular_tamanho_plausibilidade_a(modulo, variavel, tamanho_variavel)
    return(paste(rep("9", tamanho), collapse = ""))
  }

  NA
}

formatar_valor_a_categorico <- function(valor, tamanho_plausibilidade) {
  valor <- normalizar_texto(valor)
  ifelse(
    is.na(valor),
    NA_character_,
    stringr::str_pad(valor, width = tamanho_plausibilidade, side = "left", pad = "0")
  )
}

recodificar_variavel <- function(valor_original,
                                 sem_preenchimento,
                                 codigo_nao_resposta,
                                 tipo_variavel,
                                 tamanho_variavel,
                                 modulo,
                                 variavel) {
  tipo_variavel <- normalizar_tipo(tipo_variavel)

  # Regra central: NÃO SE APLICA e inválidos mantêm valor original.
  # Apenas os casos sem preenchimento dentro do universo recebem código de não resposta.

  if (identical(tipo_variavel, "N")) {
    valor_recodificado <- suppressWarnings(as.numeric(valor_original))
    valor_recodificado[sem_preenchimento] <- suppressWarnings(as.numeric(codigo_nao_resposta))
    return(valor_recodificado)
  }

  if (identical(tipo_variavel, "A")) {
    valor_chr <- as.character(valor_original)

    if (variavel_alfanumerica_categorica(modulo, variavel, tipo_variavel)) {
      tamanho_plausibilidade <- calcular_tamanho_plausibilidade_a(modulo, variavel, tamanho_variavel)
      valor_recodificado <- formatar_valor_a_categorico(valor_chr, tamanho_plausibilidade)
      valor_recodificado[sem_preenchimento] <- as.character(codigo_nao_resposta)
      return(valor_recodificado)
    }

    valor_recodificado <- valor_chr
    valor_recodificado[sem_preenchimento] <- as.character(codigo_nao_resposta)
    return(valor_recodificado)
  }

  # Se o tipo não estiver seguro, mantém tudo original.
  valor_original
}

# ----------------------------------------------------------------------------
# 5. Leitura das bases e avaliação segura das regras
# ----------------------------------------------------------------------------

inferir_modulo_base <- function(arquivo) {
  nome <- basename(arquivo) %>%
    stringr::str_remove("\\.rds$") %>%
    stringr::str_remove("\\.csv$") %>%
    stringr::str_remove("\\.txt$") %>%
    stringr::str_to_lower()

  case_when(
    str_detect(nome, "individ") ~ "individuo",
    str_detect(nome, "emigr") ~ "emigracao_internacional",
    str_detect(nome, "mortal") ~ "mortalidade",
    str_detect(nome, "agregado") ~ "agregado",
    str_detect(nome, "alojamento") ~ "alojamento",
    str_detect(nome, "edificio|edifício") ~ "edificio",
    TRUE ~ NA_character_
  )
}

ler_base_validacao <- function(arquivo) {
  if (str_detect(str_to_lower(arquivo), "\\.rds$")) {
    obj <- readRDS(arquivo)
    if (!inherits(obj, "data.frame")) {
      stop("A base de entrada não é data.frame/tibble: ", arquivo, call. = FALSE)
    }
    return(as_tibble(obj))
  }

  if (str_detect(str_to_lower(arquivo), "\\.csv$")) {
    return(read_csv2(arquivo, show_col_types = FALSE, locale = locale(encoding = "UTF-8")) %>% as_tibble())
  }

  stop("Formato de base não suportado: ", arquivo, call. = FALSE)
}

avaliar_regra_universo <- function(expr, dados) {
  expr <- normalizar_texto(expr)

  if (is.na(expr) || expr == "TRUE ou regra não identificada automaticamente") {
    return(list(ok = FALSE, resultado = rep(NA, nrow(dados)), erro = "Regra ausente ou não identificada"))
  }

  if (str_to_upper(expr) == "TRUE") {
    return(list(ok = TRUE, resultado = rep(TRUE, nrow(dados)), erro = NA_character_))
  }

  ambiente <- list2env(as.list(dados), parent = parent.frame())
  ambiente$PL_NUM <- PL_NUM
  ambiente$PL_TXT <- PL_TXT
  ambiente$PL_VAZIO <- PL_VAZIO

  resultado <- tryCatch(
    eval(parse(text = expr), envir = ambiente),
    error = function(e) e
  )

  if (inherits(resultado, "error")) {
    return(list(ok = FALSE, resultado = rep(NA, nrow(dados)), erro = conditionMessage(resultado)))
  }

  if (length(resultado) == 1) resultado <- rep(resultado, nrow(dados))

  if (length(resultado) != nrow(dados)) {
    return(list(ok = FALSE, resultado = rep(NA, nrow(dados)), erro = "Regra com tamanho incompatível"))
  }

  resultado <- suppressWarnings(as.logical(resultado))

  if (any(is.na(resultado))) {
    return(list(ok = FALSE, resultado = rep(NA, nrow(dados)), erro = "Regra gerou NA; não aplicada por segurança"))
  }

  list(ok = TRUE, resultado = resultado, erro = NA_character_)
}

aplicar_regras_modulo <- function(arquivo_base) {
  modulo_base <- inferir_modulo_base(arquivo_base)
  dados <- ler_base_validacao(arquivo_base)

  regras_modulo <- base_validos %>%
    filter(modulo == modulo_base, tem_regra_preenchimento, status_preparacao == "OK") %>%
    filter(!is.na(variavel), variavel %in% names(dados)) %>%
    arrange(ordem_xml, variavel)

  if (is.na(modulo_base) || nrow(regras_modulo) == 0) {
    return(list(
      arquivo_base = basename(arquivo_base),
      modulo = modulo_base,
      dados_recodificados = dados,
      resumo = tibble(
        arquivo_base = basename(arquivo_base),
        modulo = modulo_base,
        variavel = NA_character_,
        regra_aplicada = NA_character_,
        registros = nrow(dados),
        dentro_universo = NA_integer_,
        fora_universo = NA_integer_,
        nao_resposta = NA_integer_,
        valor_preenchido = NA_integer_,
        tipo_variavel = NA_character_,
        tamanho_variavel = NA_integer_,
        codigo_nao_resposta = NA_character_,
        aplicou_regra = FALSE,
        observacao = "Nenhuma regra aplicável encontrada para esta base."
      )
    ))
  }

  resumo_lista <- list()

  for (i in seq_len(nrow(regras_modulo))) {
    regra <- regras_modulo[i, ]
    var <- regra$variavel
    expr <- regra$regra_preenchimento_r

    metadados_variavel <- buscar_metadados_variavel(modulo_base, var)
    tipo_variavel <- metadados_variavel$tipo[1]
    tamanho_variavel <- metadados_variavel$tamanho[1]

    coluna_original <- paste0(var, "__original_plausibilidade")
    coluna_status <- paste0(var, "__status_plausibilidade")

    if (!coluna_original %in% names(dados)) {
      dados[[coluna_original]] <- as.character(dados[[var]])
    }

    # Tipo/tamanho precisam vir do dicionário. Se não vierem, não aplica a regra.
    if (is.na(tipo_variavel) || is.na(tamanho_variavel)) {
      dados[[coluna_status]] <- "REGRA_NAO_IMPLEMENTADA_METADADO_INSEGURO"

      resumo_lista[[length(resumo_lista) + 1]] <- tibble(
        arquivo_base = basename(arquivo_base),
        modulo = modulo_base,
        variavel = var,
        regra_aplicada = expr,
        registros = nrow(dados),
        dentro_universo = NA_integer_,
        fora_universo = NA_integer_,
        nao_resposta = NA_integer_,
        valor_preenchido = NA_integer_,
        tipo_variavel = as.character(tipo_variavel),
        tamanho_variavel = suppressWarnings(as.integer(tamanho_variavel)),
        codigo_nao_resposta = NA_character_,
        aplicou_regra = FALSE,
        observacao = "Regra não aplicada: tipo/tamanho ausentes no dicionario_plausibilidade.rds."
      )
      next
    }

    avaliacao <- avaliar_regra_universo(expr, dados)

    if (!isTRUE(avaliacao$ok)) {
      dados[[coluna_status]] <- "REGRA_NAO_AVALIADA"

      resumo_lista[[length(resumo_lista) + 1]] <- tibble(
        arquivo_base = basename(arquivo_base),
        modulo = modulo_base,
        variavel = var,
        regra_aplicada = expr,
        registros = nrow(dados),
        dentro_universo = NA_integer_,
        fora_universo = NA_integer_,
        nao_resposta = NA_integer_,
        valor_preenchido = NA_integer_,
        tipo_variavel = as.character(tipo_variavel),
        tamanho_variavel = suppressWarnings(as.integer(tamanho_variavel)),
        codigo_nao_resposta = NA_character_,
        aplicou_regra = FALSE,
        observacao = paste0("Regra não aplicada: ", avaliacao$erro)
      )
      next
    }

    dentro_universo <- avaliacao$resultado
    fora_universo <- !dentro_universo
    dentro_universo_ok <- dentro_universo

    valor_original <- dados[[var]]
    valor_chr <- as.character(valor_original)
    sem_preenchimento <- dentro_universo_ok & PL_VAZIO(valor_chr)
    preenchido <- dentro_universo_ok & !PL_VAZIO(valor_chr)

    codigo_nao_resposta <- codigo_nao_resposta_padrao(
      tipo_variavel = tipo_variavel,
      tamanho_variavel = tamanho_variavel,
      modulo = modulo_base,
      variavel = var
    )

    if (is.na(codigo_nao_resposta)) {
      dados[[coluna_status]] <- "REGRA_NAO_IMPLEMENTADA_CODIGO_NR_INSEGURO"

      resumo_lista[[length(resumo_lista) + 1]] <- tibble(
        arquivo_base = basename(arquivo_base),
        modulo = modulo_base,
        variavel = var,
        regra_aplicada = expr,
        registros = nrow(dados),
        dentro_universo = sum(dentro_universo_ok, na.rm = TRUE),
        fora_universo = sum(fora_universo, na.rm = TRUE),
        nao_resposta = sum(sem_preenchimento, na.rm = TRUE),
        valor_preenchido = sum(preenchido, na.rm = TRUE),
        tipo_variavel = as.character(tipo_variavel),
        tamanho_variavel = suppressWarnings(as.integer(tamanho_variavel)),
        codigo_nao_resposta = NA_character_,
        aplicou_regra = FALSE,
        observacao = "Regra não aplicada: código de não resposta inseguro."
      )
      next
    }

    dados[[coluna_status]] <- case_when(
      fora_universo ~ "NAO_SE_APLICA_VALOR_ORIGINAL_MANTIDO",
      sem_preenchimento ~ "NAO_RESPOSTA_RECODIFICADA",
      preenchido ~ "VALOR_PREENCHIDO_ORIGINAL_MANTIDO",
      TRUE ~ "REGRA_NAO_AVALIADA"
    )

    dados[[var]] <- recodificar_variavel(
      valor_original = valor_original,
      sem_preenchimento = sem_preenchimento,
      codigo_nao_resposta = codigo_nao_resposta,
      tipo_variavel = tipo_variavel,
      tamanho_variavel = tamanho_variavel,
      modulo = modulo_base,
      variavel = var
    )

    resumo_lista[[length(resumo_lista) + 1]] <- tibble(
      arquivo_base = basename(arquivo_base),
      modulo = modulo_base,
      variavel = var,
      regra_aplicada = expr,
      registros = nrow(dados),
      dentro_universo = sum(dentro_universo_ok, na.rm = TRUE),
      fora_universo = sum(fora_universo, na.rm = TRUE),
      nao_resposta = sum(sem_preenchimento, na.rm = TRUE),
      valor_preenchido = sum(preenchido, na.rm = TRUE),
      tipo_variavel = as.character(tipo_variavel),
      tamanho_variavel = suppressWarnings(as.integer(tamanho_variavel)),
      codigo_nao_resposta = as.character(codigo_nao_resposta),
      aplicou_regra = TRUE,
      observacao = NA_character_
    )
  }

  resumo_final <- purrr::map(resumo_lista, function(x) {
    x %>% mutate(
      codigo_nao_resposta = as.character(codigo_nao_resposta),
      tipo_variavel = as.character(tipo_variavel),
      observacao = as.character(observacao)
    )
  }) %>% bind_rows()

  list(
    arquivo_base = basename(arquivo_base),
    modulo = modulo_base,
    dados_recodificados = dados,
    resumo = resumo_final
  )
}

# ----------------------------------------------------------------------------
# 6. Execução da aplicação das regras
# ----------------------------------------------------------------------------

if (!dir.exists(pasta_bases_entrada)) {
  stop("Pasta de bases de entrada não encontrada: ", pasta_bases_entrada, call. = FALSE)
}

arquivos_bases_entrada <- file.path(
  pasta_bases_entrada,
  c(
    "agregado_validacao.rds",
    "individuo_validacao.rds",
    "agregado_mortalidade_validacao.rds",
    "agregado_emigracao_validacao.rds",
    "edificio_validacao.rds",
    "alojamento_validacao.rds"
  )
)

arquivos_bases_entrada <- arquivos_bases_entrada[file.exists(arquivos_bases_entrada)]

if (length(arquivos_bases_entrada) == 0) {
  stop("Nenhuma das bases esperadas foi encontrada em: ", pasta_bases_entrada, call. = FALSE)
}

resultados_aplicacao <- purrr::map(arquivos_bases_entrada, aplicar_regras_modulo)
resumo_aplicacao_regras <- purrr::map_dfr(resultados_aplicacao, "resumo")

indice_bases_recodificadas <- purrr::map_dfr(resultados_aplicacao, function(res) {
  nome_base <- tools::file_path_sans_ext(res$arquivo_base)
  modulo_base <- ifelse(is.na(res$modulo), "modulo_nao_identificado", res$modulo)

  arquivo_saida_base_rds <- file.path(
    pasta_bases_recodificadas,
    paste0(nome_base, "_recodificada_plausibilidade.rds")
  )

  arquivo_saida_base_csv <- file.path(
    pasta_bases_recodificadas,
    paste0(nome_base, "_recodificada_plausibilidade.csv")
  )

  saveRDS(res$dados_recodificados, arquivo_saida_base_rds)
  write_csv_limpo(res$dados_recodificados, arquivo_saida_base_csv, na = "")

  tibble(
    arquivo_entrada = res$arquivo_base,
    modulo = modulo_base,
    registros = nrow(res$dados_recodificados),
    arquivo_saida_rds = arquivo_saida_base_rds,
    arquivo_saida_csv = arquivo_saida_base_csv
  )
})

# ----------------------------------------------------------------------------
# 7. Diagnósticos
# ----------------------------------------------------------------------------

problemas_preparacao <- base_validos %>%
  filter(status_preparacao == "REVISAR" | !is.na(problema_preparacao)) %>%
  arrange(modulo, ordem_xml, variavel)

variaveis_sem_regra_preenchimento <- base_validos %>%
  filter(!tem_regra_preenchimento) %>%
  arrange(modulo, ordem_xml, variavel)

resumo_por_modulo <- base_validos %>%
  group_by(modulo) %>%
  summarise(
    variaveis = n_distinct(variavel, na.rm = TRUE),
    linhas_regras = n(),
    com_regra_preenchimento = sum(tem_regra_preenchimento, na.rm = TRUE),
    sem_regra_preenchimento = sum(!tem_regra_preenchimento, na.rm = TRUE),
    com_regra_base_plausibilidade = sum(tem_regra_base_plausibilidade, na.rm = TRUE),
    revisar = sum(status_preparacao == "REVISAR", na.rm = TRUE),
    .groups = "drop"
  ) %>%
  arrange(modulo)

diagnostico_geral <- tibble(
  arquivo_regras_lido = basename(arquivo_regras_codificacao),
  linhas_base_regras = nrow(base_validos),
  variaveis_distintas = n_distinct(base_validos$variavel, na.rm = TRUE),
  variaveis_com_regra_preenchimento = sum(base_validos$tem_regra_preenchimento, na.rm = TRUE),
  variaveis_sem_regra_preenchimento = sum(!base_validos$tem_regra_preenchimento, na.rm = TRUE),
  linhas_revisar = sum(base_validos$status_preparacao == "REVISAR", na.rm = TRUE),
  regras_aplicadas = sum(resumo_aplicacao_regras$aplicou_regra, na.rm = TRUE),
  regras_nao_aplicadas = sum(!resumo_aplicacao_regras$aplicou_regra, na.rm = TRUE)
)

# ----------------------------------------------------------------------------
# 8. Salvamento dos produtos
# ----------------------------------------------------------------------------

saveRDS(base_validos, saida_rds)
write_csv_limpo(base_validos, saida_csv, na = "")

wb_base <- createWorkbook()
addWorksheet(wb_base, "base_validos_plausibilidade")
writeData(wb_base, "base_validos_plausibilidade", base_validos)
freezePane(wb_base, "base_validos_plausibilidade", firstRow = TRUE)
addFilter(wb_base, "base_validos_plausibilidade", row = 1, cols = seq_len(ncol(base_validos)))
setColWidths(wb_base, "base_validos_plausibilidade", cols = 1:ncol(base_validos), widths = "auto")
saveWorkbook(wb_base, saida_xlsx, overwrite = TRUE)

wb_rel <- createWorkbook()

addWorksheet(wb_rel, "diagnostico_geral")
writeData(wb_rel, "diagnostico_geral", diagnostico_geral)
setColWidths(wb_rel, "diagnostico_geral", cols = 1:ncol(diagnostico_geral), widths = "auto")

addWorksheet(wb_rel, "resumo_por_modulo")
writeData(wb_rel, "resumo_por_modulo", resumo_por_modulo)
setColWidths(wb_rel, "resumo_por_modulo", cols = 1:ncol(resumo_por_modulo), widths = "auto")

addWorksheet(wb_rel, "problemas_preparacao")
writeData(wb_rel, "problemas_preparacao", problemas_preparacao)
freezePane(wb_rel, "problemas_preparacao", firstRow = TRUE)
if (ncol(problemas_preparacao) > 0) {
  addFilter(wb_rel, "problemas_preparacao", row = 1, cols = seq_len(ncol(problemas_preparacao)))
  setColWidths(wb_rel, "problemas_preparacao", cols = 1:ncol(problemas_preparacao), widths = "auto")
}

addWorksheet(wb_rel, "sem_regra_preenchimento")
writeData(wb_rel, "sem_regra_preenchimento", variaveis_sem_regra_preenchimento)
freezePane(wb_rel, "sem_regra_preenchimento", firstRow = TRUE)
if (ncol(variaveis_sem_regra_preenchimento) > 0) {
  addFilter(wb_rel, "sem_regra_preenchimento", row = 1, cols = seq_len(ncol(variaveis_sem_regra_preenchimento)))
  setColWidths(wb_rel, "sem_regra_preenchimento", cols = 1:ncol(variaveis_sem_regra_preenchimento), widths = "auto")
}

addWorksheet(wb_rel, "bases_recodificadas")
writeData(wb_rel, "bases_recodificadas", indice_bases_recodificadas)
setColWidths(wb_rel, "bases_recodificadas", cols = 1:ncol(indice_bases_recodificadas), widths = "auto")

addWorksheet(wb_rel, "resumo_aplicacao_regras")
writeData(wb_rel, "resumo_aplicacao_regras", resumo_aplicacao_regras)
freezePane(wb_rel, "resumo_aplicacao_regras", firstRow = TRUE)
if (ncol(resumo_aplicacao_regras) > 0) {
  addFilter(wb_rel, "resumo_aplicacao_regras", row = 1, cols = seq_len(ncol(resumo_aplicacao_regras)))
  setColWidths(wb_rel, "resumo_aplicacao_regras", cols = 1:ncol(resumo_aplicacao_regras), widths = "auto")
}

saveWorkbook(wb_rel, saida_relatorio, overwrite = TRUE)

# ----------------------------------------------------------------------------
# 9. Mensagens finais
# ----------------------------------------------------------------------------

message("------------------------------------------------------------")
message("Script 21 concluído com sucesso.")
message("Fonte usada: regras preparadas pelo script 20d em:")
message(arquivo_regras_codificacao)
message("Dicionário usado para tipos/tamanhos: ", arquivo_dicionario_plausibilidade)
message("Base RDS: ", saida_rds)
message("Base CSV: ", saida_csv)
message("Base XLSX: ", saida_xlsx)
message("Bases recodificadas: ", pasta_bases_recodificadas)
message("Relatório: ", saida_relatorio)
message("------------------------------------------------------------")

print(diagnostico_geral)
print(indice_bases_recodificadas)
