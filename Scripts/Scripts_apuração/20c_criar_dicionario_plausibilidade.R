# ============================================================
# 20c_criar_dicionario_plausibilidade.R
# RGPH4 - Criação do dicionário e metadados de plausibilidade
# ============================================================
# Objetivo:
# - Criar o dicionário de plausibilidade a partir do dicionário/metadados
#   da validação e das regras de universo extraídas dos XMLs pelo script 20b.
# - Definir, para cada variável, como representar:
#     * valores válidos;
#     * não resposta;
#     * não se aplica.
# - Manter valores inválidos observados fora da recodificação. Ou seja,
#   valores inválidos devem ser preservados na base de plausibilidade para
#   análise posterior.
#
# Premissas metodológicas:
# - RDS não tem histórico com data/hora: grava apenas a versão corrente.
# - HTML não tem histórico com data/hora: grava apenas a última posição.
# - CSV pode ter histórico com data/hora/ID de execução.
# - Variáveis N:
#     não resposta = -9, -99, -999, -9999, conforme tamanho;
#     não se aplica = NA;
#     inválido = manter valor original.
# - Variáveis A:
#     valores válidos são gravados como texto, com zeros à esquerda;
#     tamanho de plausibilidade mínimo = 2;
#     não resposta = 99, 999, 9999, conforme tamanho de plausibilidade;
#     se o código de não resposta colidir com categoria válida, aumenta-se
#       o tamanho de plausibilidade em 1;
#     não se aplica = NA/branco;
#     inválido = manter valor original.
#
# Deve ser executado após:
#   source("20_configuracao_plausibilidade.R")
#   source("20b_criar_regras_universo_xml.R")
# ============================================================

options(stringsAsFactors = FALSE)
options(scipen = 999)

# ------------------------------------------------------------
# 1. Carregar configuração, se necessário
# ------------------------------------------------------------

if (!exists("pasta_output_plausibilidade")) {
  if (file.exists("20_configuracao_plausibilidade.R")) {
    source("20_configuracao_plausibilidade.R", encoding = "UTF-8")
  }
}

if (!exists("pasta_raiz")) {
  pasta_raiz <- "C:/Users/AI-TIC--03/Documents/Guine Buissau/Análise de dados"
}
pasta_raiz <- normalizePath(pasta_raiz, winslash = "/", mustWork = FALSE)

if (!exists("pasta_output_plausibilidade")) {
  pasta_output_plausibilidade <- file.path(pasta_raiz, "output_plausibilidade_rgph4")
}

if (!exists("id_execucao_plausibilidade")) {
  id_execucao_plausibilidade <- format(Sys.time(), "%Y%m%d_%H%M%S")
}

if (!exists("data_hora_execucao_plausibilidade")) {
  data_hora_execucao_plausibilidade <- Sys.time()
}

# ------------------------------------------------------------
# 2. Pastas e arquivos de entrada/saída
# ------------------------------------------------------------

pasta_regras_e_dicionarios <- file.path(
  pasta_output_plausibilidade,
  "01_regras_e_dicionarios"
)

pasta_diagnosticos_recodificacao <- file.path(
  pasta_output_plausibilidade,
  "03_diagnosticos_recodificacao"
)

pasta_dicionarios_validacao <- file.path(
  pasta_raiz,
  "output_validacao_rgph4",
  "dicionarios_validacao"
)

for (p in c(pasta_output_plausibilidade, pasta_regras_e_dicionarios, pasta_diagnosticos_recodificacao)) {
  if (!dir.exists(p)) dir.create(p, recursive = TRUE, showWarnings = FALSE)
}

arquivo_metadados_validacao <- file.path(
  pasta_dicionarios_validacao,
  "metadados_variaveis_validacao.rds"
)

arquivo_metadados_validacao_atual <- file.path(
  pasta_dicionarios_validacao,
  "metadados_variaveis_validacao_atual.rds"
)

arquivo_dicionario_validacao_expandido <- file.path(
  pasta_dicionarios_validacao,
  "dicionario_validacao_expandido.rds"
)

arquivo_dicionario_validacao_expandido_atual <- file.path(
  pasta_dicionarios_validacao,
  "dicionario_validacao_expandido_atual.rds"
)

arquivo_regras_universo_variaveis <- file.path(
  pasta_regras_e_dicionarios,
  "regras_universo_variaveis.rds"
)

# Compatibilidade com versões anteriores da estrutura de pastas.
arquivo_regras_universo_variaveis_antigo <- file.path(
  pasta_output_plausibilidade,
  "regras_recodificacao",
  "regras_universo_variaveis.rds"
)

arquivo_metadados_plausibilidade_rds <- file.path(
  pasta_regras_e_dicionarios,
  "metadados_variaveis_plausibilidade.rds"
)

arquivo_metadados_plausibilidade_csv <- file.path(
  pasta_regras_e_dicionarios,
  "metadados_variaveis_plausibilidade.csv"
)

arquivo_metadados_plausibilidade_csv_hist <- file.path(
  pasta_regras_e_dicionarios,
  paste0("metadados_variaveis_plausibilidade.csv")
)

arquivo_dicionario_plausibilidade_rds <- file.path(
  pasta_regras_e_dicionarios,
  "dicionario_plausibilidade.rds"
)

arquivo_dicionario_plausibilidade_csv <- file.path(
  pasta_regras_e_dicionarios,
  "dicionario_plausibilidade.csv"
)

arquivo_dicionario_plausibilidade_csv_hist <- file.path(
  pasta_regras_e_dicionarios,
  paste0("dicionario_plausibilidade.csv")
)

arquivo_diagnostico_colisoes_csv <- file.path(
  pasta_diagnosticos_recodificacao,
  paste0("variaveis_com_colisao_codigo_nao_resposta.csv")
)

arquivo_diagnostico_sem_metadado_csv <- file.path(
  pasta_diagnosticos_recodificacao,
  paste0("variaveis_sem_tipo_ou_tamanho_plausibilidade.csv")
)

arquivo_relatorio_html <- file.path(
  pasta_regras_e_dicionarios,
  "relatorio_dicionario_plausibilidade.html"
)

arquivo_index_pasta <- file.path(
  pasta_regras_e_dicionarios,
  "index.html"
)

# ------------------------------------------------------------
# 3. Funções auxiliares
# ------------------------------------------------------------

ler_rds_primeiro_existente <- function(caminhos) {
  for (caminho in caminhos) {
    if (!is.na(caminho) && file.exists(caminho)) {
      return(readRDS(caminho))
    }
  }
  NULL
}


ler_regras_candidatas_20b_rds <- function(pasta) {
  arquivos <- list.files(
    pasta,
    pattern = "^varredura_.*_regras_candidatas_universo\\.rds$",
    full.names = TRUE
  )

  if (length(arquivos) == 0) {
    return(NULL)
  }

  lista <- lapply(arquivos, function(arquivo) {
    x <- readRDS(arquivo)

    if (!is.data.frame(x)) {
      warning("Arquivo RDS ignorado porque não é data.frame: ", arquivo)
      return(NULL)
    }

    modulo_arquivo <- basename(arquivo)
    modulo_arquivo <- sub("^varredura_", "", modulo_arquivo)
    modulo_arquivo <- sub("_regras_candidatas_universo\\.rds$", "", modulo_arquivo)

    if (!"modulo" %in% names(x)) {
      x$modulo <- modulo_arquivo
    } else {
      x$modulo <- as.character(x$modulo)
      x$modulo[is.na(x$modulo) | trimws(x$modulo) == ""] <- modulo_arquivo
    }

    x$arquivo_origem_20b <- basename(arquivo)
    x
  })

  lista <- lista[!vapply(lista, is.null, logical(1))]

  if (length(lista) == 0) {
    return(NULL)
  }

  dplyr::bind_rows(lista)
}

coluna_existente <- function(df, candidatos) {
  if (is.null(df) || !is.data.frame(df)) return(NA_character_)
  nomes <- names(df)
  nomes_low <- tolower(nomes)
  cand_low <- tolower(candidatos)
  idx <- match(cand_low, nomes_low)
  idx <- idx[!is.na(idx)]
  if (length(idx) == 0) return(NA_character_)
  nomes[idx[1]]
}

normalizar_texto <- function(x) {
  x <- as.character(x)
  x <- trimws(x)
  x[x %in% c("", "NA", "NaN", "NULL", "null")] <- NA_character_
  x
}

valor_para_texto <- function(x) {
  y <- as.character(x)
  y <- trimws(y)
  y[y %in% c("", "NA", "NaN", "NULL", "null")] <- NA_character_
  # Remove .0 quando a categoria veio de Excel como 1.0, 2.0 etc.
  y <- ifelse(!is.na(y) & grepl("^[0-9]+\\.0+$", y), sub("\\.0+$", "", y), y)
  y
}

valor_numerico_inteiro_texto <- function(x) {
  y <- valor_para_texto(x)
  suppressWarnings(num <- as.numeric(y))
  inteiro <- !is.na(num) & abs(num - round(num)) < 0.0000001
  y[inteiro] <- as.character(as.integer(round(num[inteiro])))
  y
}

padronizar_valor_alfanumerico <- function(valor, tamanho_plausibilidade) {
  y <- valor_numerico_inteiro_texto(valor)
  t <- suppressWarnings(as.integer(tamanho_plausibilidade))
  if (is.na(t) || t <= 0) return(y)
  resultado <- y
  eh_num_int <- !is.na(y) & grepl("^[0-9]+$", y)
  resultado[eh_num_int] <- sprintf(paste0("%0", t, "d"), as.integer(y[eh_num_int]))
  resultado
}

codigo_nao_resposta_numerica <- function(tamanho) {
  t <- suppressWarnings(as.integer(tamanho))
  if (is.na(t) || t <= 0) return(NA_character_)
  paste0("-", paste(rep("9", t), collapse = ""))
}

codigo_nao_resposta_alfanumerica <- function(tamanho_plausibilidade) {
  t <- suppressWarnings(as.integer(tamanho_plausibilidade))
  if (is.na(t) || t <= 0) return(NA_character_)
  paste(rep("9", t), collapse = "")
}

html_escape <- function(x) {
  x <- as.character(x)
  x[is.na(x)] <- ""
  x <- gsub("&", "&amp;", x, fixed = TRUE)
  x <- gsub("<", "&lt;", x, fixed = TRUE)
  x <- gsub(">", "&gt;", x, fixed = TRUE)
  x <- gsub('"', "&quot;", x, fixed = TRUE)
  x
}

write_csv_ponto_virgula <- function(df, arquivo) {
  write.table(
    df,
    file = arquivo,
    sep = ";",
    dec = ",",
    row.names = FALSE,
    col.names = TRUE,
    na = "",
    qmethod = "double",
    fileEncoding = "UTF-8"
  )
}

pegar_valores_validos_variavel <- function(dic, modulo, variavel) {
  if (is.null(dic) || !is.data.frame(dic) || nrow(dic) == 0) return(character(0))

  col_mod <- coluna_existente(dic, c("modulo", "módulo", "module"))
  col_var <- coluna_existente(dic, c("variavel", "variável", "variable"))
  col_val <- coluna_existente(dic, c("valor", "value", "codigo", "código"))
  col_classe <- coluna_existente(dic, c("classe_valor", "classe", "tipo_valor"))

  if (is.na(col_var) || is.na(col_val)) return(character(0))

  d <- dic
  if (!is.na(col_mod) && !is.na(modulo)) {
    d <- d[tolower(as.character(d[[col_mod]])) == tolower(as.character(modulo)), , drop = FALSE]
  }
  d <- d[as.character(d[[col_var]]) == as.character(variavel), , drop = FALSE]

  if (!is.na(col_classe)) {
    classe <- toupper(as.character(d[[col_classe]]))
    d <- d[is.na(classe) | classe %in% c("VALIDO", "VÁLIDO", "ORIGINAL", "VALOR_VALIDO", "VALOR VÁLIDO"), , drop = FALSE]
  }

  valores <- valor_para_texto(d[[col_val]])
  unique(valores[!is.na(valores)])
}

pegar_designacoes_variavel <- function(dic, modulo, variavel) {
  if (is.null(dic) || !is.data.frame(dic) || nrow(dic) == 0) return(data.frame())

  col_mod <- coluna_existente(dic, c("modulo", "módulo", "module"))
  col_var <- coluna_existente(dic, c("variavel", "variável", "variable"))
  col_val <- coluna_existente(dic, c("valor", "value", "codigo", "código"))
  col_des <- coluna_existente(dic, c("designacao", "designação", "label", "descricao_valor", "descrição_valor"))
  col_classe <- coluna_existente(dic, c("classe_valor", "classe", "tipo_valor"))

  if (is.na(col_var) || is.na(col_val)) return(data.frame())

  d <- dic
  if (!is.na(col_mod) && !is.na(modulo)) {
    d <- d[tolower(as.character(d[[col_mod]])) == tolower(as.character(modulo)), , drop = FALSE]
  }
  d <- d[as.character(d[[col_var]]) == as.character(variavel), , drop = FALSE]

  if (!is.na(col_classe)) {
    classe <- toupper(as.character(d[[col_classe]]))
    d <- d[is.na(classe) | classe %in% c("VALIDO", "VÁLIDO", "ORIGINAL", "VALOR_VALIDO", "VALOR VÁLIDO"), , drop = FALSE]
  }

  valor <- valor_para_texto(d[[col_val]])
  designacao <- if (!is.na(col_des)) as.character(d[[col_des]]) else valor

  out <- data.frame(
    valor_original = valor,
    designacao = designacao,
    stringsAsFactors = FALSE
  )
  out <- out[!is.na(out$valor_original), , drop = FALSE]
  out <- out[!duplicated(out$valor_original), , drop = FALSE]
  out
}

juntar_unicos <- function(x) {
  x <- unique(x[!is.na(x) & x != ""])
  paste(x, collapse = ";")
}

# ------------------------------------------------------------
# 4. Ler insumos
# ------------------------------------------------------------

metadados_validacao <- ler_rds_primeiro_existente(c(
  arquivo_metadados_validacao,
  arquivo_metadados_validacao_atual
))

if (is.null(metadados_validacao)) {
  stop(paste0(
    "Metadados da validação não encontrados. Execute antes o script 02_ler_dicionario.R.\n",
    "Arquivos procurados:\n",
    arquivo_metadados_validacao, "\n",
    arquivo_metadados_validacao_atual
  ))
}

if (!is.data.frame(metadados_validacao) || nrow(metadados_validacao) == 0) {
  stop("metadados_variaveis_validacao.rds está vazio ou não é data.frame.")
}

dicionario_validacao_expandido <- ler_rds_primeiro_existente(c(
  arquivo_dicionario_validacao_expandido,
  arquivo_dicionario_validacao_expandido_atual
))

if (is.null(dicionario_validacao_expandido)) {
  warning("Dicionário de validação expandido não encontrado. O 20c criará metadados, mas o dicionário de plausibilidade terá apenas categorias especiais.")
  dicionario_validacao_expandido <- data.frame(stringsAsFactors = FALSE)
}

# A partir desta versão, o 20c prioriza os RDSs gerados pelos scripts 20b
# para cada módulo:
#   varredura_<modulo>_regras_candidatas_universo.rds
# Mantém-se compatibilidade com o antigo regras_universo_variaveis.rds.
regras_universo_variaveis <- ler_regras_candidatas_20b_rds(pasta_regras_e_dicionarios)

if (is.null(regras_universo_variaveis)) {
  regras_universo_variaveis <- ler_rds_primeiro_existente(c(
    arquivo_regras_universo_variaveis,
    arquivo_regras_universo_variaveis_antigo
  ))
}

if (is.null(regras_universo_variaveis)) {
  warning("Nenhum RDS de regras de universo encontrado. Execute os scripts 20b para criar varredura_<modulo>_regras_candidatas_universo.rds. O 20c continuará apenas com o dicionário/metadados.")
  regras_universo_variaveis <- data.frame(stringsAsFactors = FALSE)
}

# ------------------------------------------------------------
# 5. Padronizar metadados da validação
# ------------------------------------------------------------

col_mod_meta <- coluna_existente(metadados_validacao, c("modulo", "módulo", "module"))
col_var_meta <- coluna_existente(metadados_validacao, c("variavel", "variável", "variable"))
col_desc_meta <- coluna_existente(metadados_validacao, c("descricao", "descrição", "descricao_variavel", "label", "pergunta"))
col_tipo_meta <- coluna_existente(metadados_validacao, c("tipo", "type", "tipo_variavel"))
col_tam_meta <- coluna_existente(metadados_validacao, c("tamanho", "size", "length", "tam"))

if (is.na(col_var_meta)) {
  stop("Não foi encontrada coluna de nome da variável nos metadados da validação.")
}

metadados_base <- data.frame(
  modulo = if (!is.na(col_mod_meta)) as.character(metadados_validacao[[col_mod_meta]]) else NA_character_,
  variavel = as.character(metadados_validacao[[col_var_meta]]),
  descricao_variavel = if (!is.na(col_desc_meta)) as.character(metadados_validacao[[col_desc_meta]]) else NA_character_,
  tipo_original = if (!is.na(col_tipo_meta)) toupper(trimws(as.character(metadados_validacao[[col_tipo_meta]]))) else NA_character_,
  tamanho_original = if (!is.na(col_tam_meta)) suppressWarnings(as.integer(metadados_validacao[[col_tam_meta]])) else NA_integer_,
  stringsAsFactors = FALSE
)

metadados_base$variavel <- trimws(metadados_base$variavel)
metadados_base <- metadados_base[!is.na(metadados_base$variavel) & metadados_base$variavel != "", , drop = FALSE]
metadados_base <- metadados_base[!duplicated(paste(metadados_base$modulo, metadados_base$variavel, sep = "|")), , drop = FALSE]

# Normaliza tipos esperados.
metadados_base$tipo_original[metadados_base$tipo_original %in% c("ALFA", "ALFANUMERICA", "ALFANUMÉRICA", "CHAR", "CHARACTER", "TEXTO")] <- "A"
metadados_base$tipo_original[metadados_base$tipo_original %in% c("NUM", "NUMERICA", "NUMÉRICA", "NUMERIC", "INTEGER", "DOUBLE")] <- "N"

# ------------------------------------------------------------
# 6. Criar metadados de plausibilidade
# ------------------------------------------------------------

lista_meta <- vector("list", nrow(metadados_base))
lista_dict <- list()
idx_dict <- 0L

for (i in seq_len(nrow(metadados_base))) {
  modulo_i <- metadados_base$modulo[i]
  variavel_i <- metadados_base$variavel[i]
  tipo_i <- metadados_base$tipo_original[i]
  tamanho_i <- metadados_base$tamanho_original[i]

  valores_validos_originais <- pegar_valores_validos_variavel(
    dicionario_validacao_expandido,
    modulo_i,
    variavel_i
  )

  detalhes_valores <- pegar_designacoes_variavel(
    dicionario_validacao_expandido,
    modulo_i,
    variavel_i
  )

  tamanho_plaus <- tamanho_i
  codigo_nr <- NA_character_
  houve_expansao <- FALSE
  motivo_expansao <- NA_character_
  colisao_nr <- FALSE
  valores_validos_plaus <- valores_validos_originais

  if (identical(tipo_i, "N")) {
    codigo_nr <- codigo_nao_resposta_numerica(tamanho_i)
    tamanho_plaus <- tamanho_i
    valores_validos_plaus <- valores_validos_originais
  } else if (identical(tipo_i, "A")) {
    # Tamanho mínimo 2 para permitir 99 como não resposta nas variáveis de 1 dígito.
    tamanho_plaus <- suppressWarnings(as.integer(tamanho_i))
    if (is.na(tamanho_plaus) || tamanho_plaus <= 0) tamanho_plaus <- 2L
    tamanho_plaus <- max(2L, tamanho_plaus)

    repetir <- TRUE
    contador <- 0L
    while (isTRUE(repetir) && contador < 10L) {
      contador <- contador + 1L
      codigo_tentativo <- codigo_nao_resposta_alfanumerica(tamanho_plaus)
      valores_tentativos <- padronizar_valor_alfanumerico(valores_validos_originais, tamanho_plaus)
      colisao <- codigo_tentativo %in% valores_tentativos
      if (isTRUE(colisao)) {
        colisao_nr <- TRUE
        houve_expansao <- TRUE
        tamanho_plaus <- tamanho_plaus + 1L
      } else {
        repetir <- FALSE
        codigo_nr <- codigo_tentativo
        valores_validos_plaus <- valores_tentativos
      }
    }

    if (isTRUE(houve_expansao)) {
      motivo_expansao <- paste0(
        "Colisão entre código de não resposta e valor válido; tamanho de plausibilidade aumentado para ",
        tamanho_plaus,
        "."
      )
    }
  }

  status_metadado <- "OK"
  observacao <- NA_character_
  if (is.na(tipo_i) || !(tipo_i %in% c("A", "N"))) {
    status_metadado <- "REVISAR_TIPO"
    observacao <- "Tipo da variável ausente ou diferente de A/N."
  } else if (is.na(tamanho_i) || tamanho_i <= 0) {
    status_metadado <- "REVISAR_TAMANHO"
    observacao <- "Tamanho da variável ausente ou inválido."
  }

  lista_meta[[i]] <- data.frame(
    modulo = modulo_i,
    variavel = variavel_i,
    descricao_variavel = metadados_base$descricao_variavel[i],
    tipo_original = tipo_i,
    tamanho_original = tamanho_i,
    tipo_plausibilidade = tipo_i,
    tamanho_plausibilidade = tamanho_plaus,
    codigo_nao_resposta = codigo_nr,
    codigo_nao_se_aplica = NA_character_,
    tratamento_invalido = "MANTER_VALOR_ORIGINAL",
    valores_validos_originais = juntar_unicos(valores_validos_originais),
    valores_validos_plausibilidade = juntar_unicos(valores_validos_plaus),
    houve_colisao_codigo_nao_resposta = colisao_nr,
    houve_expansao_tamanho = houve_expansao,
    motivo_expansao = motivo_expansao,
    status_metadado_plausibilidade = status_metadado,
    observacao = observacao,
    data_hora_criacao = as.character(data_hora_execucao_plausibilidade),
    stringsAsFactors = FALSE
  )

  # Linhas do dicionário de plausibilidade para valores válidos.
  if (nrow(detalhes_valores) > 0) {
    if (identical(tipo_i, "A")) {
      detalhes_valores$valor_plausibilidade <- padronizar_valor_alfanumerico(
        detalhes_valores$valor_original,
        tamanho_plaus
      )
    } else {
      detalhes_valores$valor_plausibilidade <- valor_para_texto(detalhes_valores$valor_original)
    }

    for (j in seq_len(nrow(detalhes_valores))) {
      idx_dict <- idx_dict + 1L
      lista_dict[[idx_dict]] <- data.frame(
        modulo = modulo_i,
        variavel = variavel_i,
        descricao_variavel = metadados_base$descricao_variavel[i],
        tipo_original = tipo_i,
        tamanho_original = tamanho_i,
        tipo_plausibilidade = tipo_i,
        tamanho_plausibilidade = tamanho_plaus,
        valor_original = detalhes_valores$valor_original[j],
        valor_plausibilidade = detalhes_valores$valor_plausibilidade[j],
        designacao = detalhes_valores$designacao[j],
        classe_valor = "VALIDO",
        eh_categoria_especial = FALSE,
        regra_atribuicao = "Valor observado dentro do universo e pertencente ao domínio válido.",
        tratamento_invalido = "MANTER_VALOR_ORIGINAL",
        stringsAsFactors = FALSE
      )
    }
  }

  # Linha especial: não resposta.
  idx_dict <- idx_dict + 1L
  lista_dict[[idx_dict]] <- data.frame(
    modulo = modulo_i,
    variavel = variavel_i,
    descricao_variavel = metadados_base$descricao_variavel[i],
    tipo_original = tipo_i,
    tamanho_original = tamanho_i,
    tipo_plausibilidade = tipo_i,
    tamanho_plausibilidade = tamanho_plaus,
    valor_original = NA_character_,
    valor_plausibilidade = codigo_nr,
    designacao = "Não resposta",
    classe_valor = "NAO_RESPOSTA",
    eh_categoria_especial = TRUE,
    regra_atribuicao = "Variável dentro do universo de preenchimento e vazia na base de validação.",
    tratamento_invalido = "MANTER_VALOR_ORIGINAL",
    stringsAsFactors = FALSE
  )

  # Linha especial: não se aplica.
  idx_dict <- idx_dict + 1L
  lista_dict[[idx_dict]] <- data.frame(
    modulo = modulo_i,
    variavel = variavel_i,
    descricao_variavel = metadados_base$descricao_variavel[i],
    tipo_original = tipo_i,
    tamanho_original = tamanho_i,
    tipo_plausibilidade = tipo_i,
    tamanho_plausibilidade = tamanho_plaus,
    valor_original = NA_character_,
    valor_plausibilidade = NA_character_,
    designacao = "Não se aplica",
    classe_valor = "NAO_SE_APLICA",
    eh_categoria_especial = TRUE,
    regra_atribuicao = "Variável fora do universo de preenchimento e vazia na base de validação.",
    tratamento_invalido = "MANTER_VALOR_ORIGINAL",
    stringsAsFactors = FALSE
  )
}

metadados_variaveis_plausibilidade <- do.call(rbind, lista_meta)
dicionario_plausibilidade <- do.call(rbind, lista_dict)

# ------------------------------------------------------------
# 7. Cruzamento básico com regras de universo do 20b
# ------------------------------------------------------------

if (is.data.frame(regras_universo_variaveis) && nrow(regras_universo_variaveis) > 0) {
  col_var_regra <- coluna_existente(regras_universo_variaveis, c("variavel", "variável", "variable"))
  col_mod_regra <- coluna_existente(regras_universo_variaveis, c("modulo", "módulo", "module"))
  col_status_regra <- coluna_existente(regras_universo_variaveis, c("status_regra", "status", "situacao_regra"))

  if (!is.na(col_var_regra)) {
    regras_aux <- data.frame(
      modulo = if (!is.na(col_mod_regra)) as.character(regras_universo_variaveis[[col_mod_regra]]) else NA_character_,
      variavel = as.character(regras_universo_variaveis[[col_var_regra]]),
      status_regra_universo = if (!is.na(col_status_regra)) as.character(regras_universo_variaveis[[col_status_regra]]) else NA_character_,
      stringsAsFactors = FALSE
    )
    regras_aux <- regras_aux[!is.na(regras_aux$variavel) & regras_aux$variavel != "", , drop = FALSE]
    regras_aux <- regras_aux[!duplicated(paste(regras_aux$modulo, regras_aux$variavel, sep = "|")), , drop = FALSE]

    metadados_variaveis_plausibilidade <- merge(
      metadados_variaveis_plausibilidade,
      regras_aux,
      by = c("modulo", "variavel"),
      all.x = TRUE,
      sort = FALSE
    )
  } else {
    metadados_variaveis_plausibilidade$status_regra_universo <- NA_character_
  }
} else {
  metadados_variaveis_plausibilidade$status_regra_universo <- NA_character_
}

# ------------------------------------------------------------
# 8. Diagnósticos
# ------------------------------------------------------------

diagnostico_colisoes <- metadados_variaveis_plausibilidade[
  isTRUE(FALSE) | metadados_variaveis_plausibilidade$houve_colisao_codigo_nao_resposta,
  , drop = FALSE
]

diagnostico_sem_metadado <- metadados_variaveis_plausibilidade[
  metadados_variaveis_plausibilidade$status_metadado_plausibilidade != "OK",
  , drop = FALSE
]

# ------------------------------------------------------------
# 9. Gravar produtos
# ------------------------------------------------------------

saveRDS(metadados_variaveis_plausibilidade, arquivo_metadados_plausibilidade_rds)
saveRDS(dicionario_plausibilidade, arquivo_dicionario_plausibilidade_rds)

write_csv_ponto_virgula(metadados_variaveis_plausibilidade, arquivo_metadados_plausibilidade_csv)
write_csv_ponto_virgula(metadados_variaveis_plausibilidade, arquivo_metadados_plausibilidade_csv_hist)

write_csv_ponto_virgula(dicionario_plausibilidade, arquivo_dicionario_plausibilidade_csv)
write_csv_ponto_virgula(dicionario_plausibilidade, arquivo_dicionario_plausibilidade_csv_hist)

write_csv_ponto_virgula(diagnostico_colisoes, arquivo_diagnostico_colisoes_csv)
write_csv_ponto_virgula(diagnostico_sem_metadado, arquivo_diagnostico_sem_metadado_csv)

# ------------------------------------------------------------
# 10. Relatório HTML fixo
# ------------------------------------------------------------

qtd_variaveis <- nrow(metadados_variaveis_plausibilidade)
qtd_variaveis_a <- sum(metadados_variaveis_plausibilidade$tipo_original == "A", na.rm = TRUE)
qtd_variaveis_n <- sum(metadados_variaveis_plausibilidade$tipo_original == "N", na.rm = TRUE)
qtd_expandidas <- sum(metadados_variaveis_plausibilidade$houve_expansao_tamanho, na.rm = TRUE)
qtd_revisar <- sum(metadados_variaveis_plausibilidade$status_metadado_plausibilidade != "OK", na.rm = TRUE)
qtd_linhas_dic <- nrow(dicionario_plausibilidade)

amostra_expandidas <- head(diagnostico_colisoes[, intersect(
  c("modulo", "variavel", "tipo_original", "tamanho_original", "tamanho_plausibilidade", "codigo_nao_resposta", "motivo_expansao"),
  names(diagnostico_colisoes)
), drop = FALSE], 20)

linhas_expandidas <- ""
if (nrow(amostra_expandidas) > 0) {
  linhas_expandidas <- paste0(
    apply(amostra_expandidas, 1, function(x) {
      paste0("<tr>", paste0("<td>", html_escape(x), "</td>", collapse = ""), "</tr>")
    }),
    collapse = "\n"
  )
} else {
  linhas_expandidas <- "<tr><td colspan='7'>Nenhuma colisão detectada.</td></tr>"
}

html <- paste0(
"<!DOCTYPE html>
<html lang='pt'>
<head>
<meta charset='UTF-8'>
<title>RGPH4 - Dicionário de plausibilidade</title>
<style>
body { font-family: Arial, sans-serif; margin: 28px; background: #f5f7fa; color: #222; }
h1 { color: #12355b; }
h2 { color: #1f4e79; margin-top: 28px; }
.card { background: #fff; border-left: 5px solid #12355b; padding: 12px 16px; margin: 12px 0; }
table { border-collapse: collapse; width: 100%; background: #fff; margin-top: 10px; }
th, td { border: 1px solid #d0d7de; padding: 8px; font-size: 13px; text-align: left; vertical-align: top; }
th { background: #12355b; color: #fff; }
tr:nth-child(even) { background: #f0f3f7; }
.kpi { display: inline-block; background: #fff; border: 1px solid #d0d7de; border-radius: 6px; padding: 10px 14px; margin: 6px; min-width: 160px; }
.kpi strong { display: block; font-size: 22px; color: #12355b; }
a { color: #0b5cad; font-weight: bold; text-decoration: none; }
a:hover { text-decoration: underline; }
.footer { margin-top: 28px; color: #666; font-size: 12px; }
</style>
</head>
<body>
<h1>RGPH4 - Dicionário de plausibilidade</h1>

<div class='card'>
<p><strong>Objetivo:</strong> documentar a codificação usada na etapa de plausibilidade para não resposta e não se aplica.</p>
<p><strong>Atualizado em:</strong> ", html_escape(as.character(Sys.time())), "</p>
<p><strong>ID da execução:</strong> ", html_escape(id_execucao_plausibilidade), "</p>
</div>

<h2>Síntese</h2>
<div class='kpi'><strong>", qtd_variaveis, "</strong>Variáveis</div>
<div class='kpi'><strong>", qtd_variaveis_a, "</strong>Alfanuméricas</div>
<div class='kpi'><strong>", qtd_variaveis_n, "</strong>Numéricas</div>
<div class='kpi'><strong>", qtd_expandidas, "</strong>Com expansão de tamanho</div>
<div class='kpi'><strong>", qtd_revisar, "</strong>Para revisar metadados</div>
<div class='kpi'><strong>", qtd_linhas_dic, "</strong>Linhas no dicionário</div>

<h2>Regras metodológicas</h2>
<ul>
<li>Variáveis numéricas: não resposta recebe o menor negativo conforme o tamanho: -9, -99, -999, -9999.</li>
<li>Variáveis alfanuméricas: valores válidos recebem zeros à esquerda e não resposta recebe 99, 999, 9999 conforme o tamanho de plausibilidade.</li>
<li>Quando o código de não resposta colide com categoria válida, o tamanho de plausibilidade aumenta em 1.</li>
<li>Não se aplica permanece como NA/branco.</li>
<li>Valores inválidos observados não são recodificados nesta etapa; permanecem preservados para análise.</li>
</ul>

<h2>Arquivos gerados</h2>
<table>
<tr><th>Arquivo</th><th>Descrição</th></tr>
<tr><td><a href='metadados_variaveis_plausibilidade.rds'>metadados_variaveis_plausibilidade.rds</a></td><td>Metadados correntes de plausibilidade.</td></tr>
<tr><td><a href='metadados_variaveis_plausibilidade.csv'>metadados_variaveis_plausibilidade.csv</a></td><td>Versão CSV corrente dos metadados.</td></tr>
<tr><td><a href='dicionario_plausibilidade.rds'>dicionario_plausibilidade.rds</a></td><td>Dicionário corrente de categorias de plausibilidade.</td></tr>
<tr><td><a href='dicionario_plausibilidade.csv'>dicionario_plausibilidade.csv</a></td><td>Versão CSV corrente do dicionário.</td></tr>
</table>

<h2>Variáveis com expansão de tamanho por colisão</h2>
<table>
<tr><th>Módulo</th><th>Variável</th><th>Tipo</th><th>Tamanho original</th><th>Tamanho plausibilidade</th><th>Código não resposta</th><th>Motivo</th></tr>
", linhas_expandidas, "
</table>

<div class='footer'>RGPH4 - Etapa de plausibilidade</div>
</body>
</html>"
)

writeLines(html, con = arquivo_relatorio_html, useBytes = TRUE)

# ------------------------------------------------------------
# 11. Index da pasta 01_regras_e_dicionarios
# ------------------------------------------------------------

html_index <- paste0(
"<!DOCTYPE html>
<html lang='pt'>
<head>
<meta charset='UTF-8'>
<title>RGPH4 - Regras e dicionários da plausibilidade</title>
<style>
body { font-family: Arial, sans-serif; margin: 28px; background: #f5f7fa; color: #222; }
h1 { color: #12355b; }
table { border-collapse: collapse; width: 100%; background: #fff; }
th, td { border: 1px solid #d0d7de; padding: 8px; font-size: 13px; text-align: left; }
th { background: #12355b; color: #fff; }
a { color: #0b5cad; font-weight: bold; text-decoration: none; }
a:hover { text-decoration: underline; }
</style>
</head>
<body>
<h1>RGPH4 - Regras e dicionários da plausibilidade</h1>
<p>Esta pasta contém regras de universo extraídas dos XMLs e o dicionário/metadados de plausibilidade.</p>
<table>
<tr><th>Arquivo</th><th>Descrição</th></tr>
<tr><td><a href='regras_universo_variaveis.rds'>regras_universo_variaveis.rds</a></td><td>Regras de universo criadas pelo 20b.</td></tr>
<tr><td><a href='regras_universo_variaveis.csv'>regras_universo_variaveis.csv</a></td><td>Versão CSV das regras de universo.</td></tr>
<tr><td><a href='relatorio_regras_universo_xml.html'>relatorio_regras_universo_xml.html</a></td><td>Relatório HTML das regras extraídas dos XMLs.</td></tr>
<tr><td><a href='metadados_variaveis_plausibilidade.rds'>metadados_variaveis_plausibilidade.rds</a></td><td>Metadados de plausibilidade criados pelo 20c.</td></tr>
<tr><td><a href='dicionario_plausibilidade.rds'>dicionario_plausibilidade.rds</a></td><td>Dicionário de plausibilidade criado pelo 20c.</td></tr>
<tr><td><a href='relatorio_dicionario_plausibilidade.html'>relatorio_dicionario_plausibilidade.html</a></td><td>Relatório HTML do dicionário de plausibilidade.</td></tr>
</table>
</body>
</html>"
)

writeLines(html_index, con = arquivo_index_pasta, useBytes = TRUE)

# ------------------------------------------------------------
# 12. Mensagem final
# ------------------------------------------------------------

cat("============================================================\n")
cat("20c - Dicionário de plausibilidade concluído\n")
cat("Variáveis processadas:", nrow(metadados_variaveis_plausibilidade), "\n")
cat("Linhas no dicionário:", nrow(dicionario_plausibilidade), "\n")
cat("Variáveis com expansão de tamanho:", nrow(diagnostico_colisoes), "\n")
cat("Variáveis com tipo/tamanho a revisar:", nrow(diagnostico_sem_metadado), "\n")
cat("Metadados RDS:", arquivo_metadados_plausibilidade_rds, "\n")
cat("Dicionário RDS:", arquivo_dicionario_plausibilidade_rds, "\n")
cat("Relatório HTML:", arquivo_relatorio_html, "\n")
cat("============================================================\n")
