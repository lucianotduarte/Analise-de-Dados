# Observação: os nomes dos arquivos de saída e gráficos são fixos.
# O id_execucao_plausibilidade pode continuar como metadado interno,
# mas não deve ser usado nos nomes dos outputs.

# ============================================================
# 24_detectar_atipicos_univariados.R
# RGPH4 - Detecção de casos atípicos univariados
# ============================================================
# Objetivo:
# - Identificar valores válidos, porém extremos ou raros, analisando uma
#   variável de cada vez;
# - Gerar alertas de plausibilidade, sem classificar automaticamente como erro;
# - Usar limiares fixos e/ou limiares calculados por percentis e cercas IQR;
# - Produzir CSV, RDS e relatório HTML no padrão visual da etapa de validação.
#
# Esta etapa é diferente da validação formal XML/CAPI:
# - Não procura valores fora do domínio;
# - Não procura quebra de salto;
# - Não substitui revisão técnica;
# - Apenas identifica casos válidos que merecem atenção.
#
# Deve ser executado depois de:
#   20_configuracao_plausibilidade.R
#   21_preparar_base_validos_plausibilidade.R
#   22_criar_variaveis_derivadas_plausibilidade.R
#   22b_criar_indicador_idade_presumida.R  # recomendado
#   23_analisar_nao_declarados_elegiveis.R # recomendado, mas não obrigatório
# ============================================================


# ------------------------------------------------------------
# 1. Pacotes necessários
# ------------------------------------------------------------

library(dplyr)
library(readr)
library(stringr)
library(ggplot2)


# ------------------------------------------------------------
# 2. Verificações iniciais
# ------------------------------------------------------------

if (!exists("id_execucao_plausibilidade")) {
  stop("Objeto 'id_execucao_plausibilidade' não existe. Execute antes o script 20_configuracao_plausibilidade.R.")
}

if (!exists("pasta_variaveis_derivadas")) {
  stop("Objeto 'pasta_variaveis_derivadas' não existe. Execute antes o script 20_configuracao_plausibilidade.R.")
}

if (!exists("pasta_atipicos_univariados")) {
  stop("Objeto 'pasta_atipicos_univariados' não existe. Execute antes o script 20_configuracao_plausibilidade.R.")
}

if (!exists("data_hora_execucao_plausibilidade")) {
  data_hora_execucao_plausibilidade <- Sys.time()
}

if (!exists("idade_maxima_erro")) {
  idade_maxima_erro <- 140
}

if (!dir.exists(pasta_atipicos_univariados)) {
  dir.create(pasta_atipicos_univariados, recursive = TRUE, showWarnings = FALSE)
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
# 3. Parâmetros gerais de atípicos
# ------------------------------------------------------------
# Estes parâmetros são intencionalmente configuráveis. A equipe técnica pode
# ajustá-los depois de observar a distribuição real dos dados.

if (!exists("parametros_atipicos_univariados")) {
  parametros_atipicos_univariados <- list(
    percentil_alto = 0.995,
    percentil_baixo = 0.005,
    multiplicador_iqr = 3,
    minimo_casos_validos_para_limiar = 30,
    idade_alerta_100_mais = 100,
    idade_alerta_120_mais = 120,
    tamanho_agregado_alerta = 15,
    filhos_nascidos_vivos_alerta = 12,
    filhos_sobreviventes_alerta = 12,
    nascimentos_12m_alerta = 4,
    obitos_agregado_alerta = 3,
    emigrantes_agregado_alerta = 5,
    idade_falecido_alerta = 100,
    idade_partida_emigrante_alerta = 70,
    idade_por_data_alerta_100_mais = 100,
    idade_presumida_anos_alerta_100 = 100,
    idade_meses_invalida_alerta = 12
  )
}


# ------------------------------------------------------------
# 4. Funções auxiliares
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
    celulas <- paste0("<td>", escapar_html_local(linha), "</td>", collapse = "")
    paste0("<tr>", celulas, "</tr>")
  })
  
  paste(linhas, collapse = "\n")
}

criar_nome_arquivo_local <- function(pasta, prefixo, extensao = "csv") {
  file.path(
    pasta,
    paste0(prefixo, ".", extensao)
  )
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


# ------------------------------------------------------------
# Funções auxiliares para distribuições de variáveis numéricas
# ------------------------------------------------------------

limpar_nome_arquivo_local <- function(x) {
  x <- as.character(x)
  x <- stringr::str_replace_all(x, "[^A-Za-z0-9_\\-]+", "_")
  x <- stringr::str_replace_all(x, "_+", "_")
  x <- stringr::str_replace_all(x, "^_+|_+$", "")
  x
}

remover_codigos_especiais_numericos <- function(x) {
  # Códigos especiais combinados na etapa de recodificação:
  # -9, -99, -999, -9999, etc. representam não resposta em variáveis numéricas.
  codigos_especiais <- c(-9, -99, -999, -9999, -99999, -999999, -9999999, -99999999)
  x[!(x %in% codigos_especiais)]
}


obter_descricao_variavel_numerica <- function(variavel) {
  v <- stringr::str_to_upper(stringr::str_squish(as.character(variavel)))

  # Função local para normalizar nomes de colunas do dicionário.
  normalizar_coluna_desc_local <- function(x) {
    x <- iconv(x, from = "", to = "ASCII//TRANSLIT")
    x <- stringr::str_to_lower(x)
    x <- stringr::str_replace_all(x, "[^a-z0-9]+", "_")
    x <- stringr::str_replace_all(x, "^_+|_+$", "")
    x
  }

  # Carrega o dicionário diretamente do RDS, caso ainda não esteja na sessão.
  if (!exists("dicionario_plausibilidade")) {
    if (exists("arquivo_dicionario_plausibilidade") && file.exists(arquivo_dicionario_plausibilidade)) {
      dicionario_plausibilidade <<- readRDS(arquivo_dicionario_plausibilidade)
    }
  }

  # Usa var_labels_tbl se existir e tiver as colunas certas.
  if (exists("var_labels_tbl")) {
    vl <- get("var_labels_tbl")
    if (inherits(vl, "data.frame")) {
      nomes_vl <- names(vl)
      nomes_norm <- normalizar_coluna_desc_local(nomes_vl)

      col_var <- nomes_vl[nomes_norm %in% c("variavel", "variable", "var", "nome_variavel", "campo")][1]
      col_desc <- nomes_vl[nomes_norm %in% c(
        "descricao", "descricao_variavel", "descricao_pergunta",
        "descr", "label", "rotulo", "titulo", "title",
        "pergunta", "pergunta_titulo", "question_title",
        "description"
      )][1]

      if (!is.na(col_var) && !is.na(col_desc)) {
        out <- vl |>
          dplyr::mutate(.var_tmp = stringr::str_to_upper(stringr::str_squish(as.character(.data[[col_var]])))) |>
          dplyr::filter(.data$.var_tmp == v) |>
          dplyr::pull(.data[[col_desc]])

        out <- out[!is.na(out) & stringr::str_squish(as.character(out)) != ""]
        out <- out[stringr::str_to_upper(stringr::str_squish(as.character(out))) != v]

        if (length(out) > 0) return(as.character(out[1]))
      }
    }
  }

  # Usa dicionario_plausibilidade.rds.
  if (exists("dicionario_plausibilidade")) {
    dp <- get("dicionario_plausibilidade")

    if (is.list(dp) && !inherits(dp, "data.frame")) {
      partes_dp <- dp[vapply(dp, inherits, logical(1), what = "data.frame")]
      if (length(partes_dp) > 0) {
        dp <- dplyr::bind_rows(lapply(partes_dp, tibble::as_tibble))
      }
    }

    if (inherits(dp, "data.frame")) {
      nomes_dp <- names(dp)
      nomes_norm <- normalizar_coluna_desc_local(nomes_dp)

      col_var <- nomes_dp[nomes_norm %in% c(
        "variavel", "variable", "var", "nome_variavel", "campo"
      )][1]

      # Prioriza colunas de descrição da variável, evitando colunas de categoria.
      candidatas_desc <- c(
        "descricao_variavel", "descricao_pergunta", "descricao_questionario",
        "descricao", "description", "label_variavel", "rotulo_variavel",
        "titulo_variavel", "titulo", "title", "pergunta", "pergunta_titulo",
        "question_title"
      )

      col_desc <- nomes_dp[nomes_norm %in% candidatas_desc][1]

      if (!is.na(col_var) && !is.na(col_desc)) {
        out <- dp |>
          dplyr::mutate(.var_tmp = stringr::str_to_upper(stringr::str_squish(as.character(.data[[col_var]])))) |>
          dplyr::filter(.data$.var_tmp == v) |>
          dplyr::pull(.data[[col_desc]])

        out <- out[!is.na(out) & stringr::str_squish(as.character(out)) != ""]
        out <- unique(as.character(out))

        # Remove casos em que a "descrição" é só o próprio nome da variável.
        out <- out[stringr::str_to_upper(stringr::str_squish(out)) != v]

        if (length(out) > 0) return(out[1])
      }
    }
  }

  # Se não encontrar descrição, deixa vazio para evidenciar que não houve match.
  NA_character_
}

eh_identificador_ou_auxiliar_local <- function(nome_variavel) {
  v <- stringr::str_to_upper(nome_variavel)

  grepl("^COD_", v) |
    grepl("(^|_)ID($|_)", v) |
    grepl("IDENT", v) |
    grepl("UUID|GUID|TOKEN|HASH|CHAVE|KEY", v) |
    grepl("TABLET|IMEI|DEVICE|AGENTE|USER|USERNAME|LOGIN", v) |
    grepl("__STATUS", v) |
    grepl("_STATUS_", v) |
    grepl("_PLAUS$", v) |
    grepl("_NUM_PLAUS$", v) |
    grepl("_CALC_PLAUS$", v) |
    grepl("^QTD_", v) |
    grepl("^TEMP_", v) |
    grepl("^[A-Z]{3}000$", v)
}

identificar_variaveis_quantitativas_modulo <- function(df, modulo,
                                                       min_validos = 5L,
                                                       min_distintos = 5L,
                                                       proporcao_numerica_min = 0.90) {
  if (is.null(df) || nrow(df) == 0) {
    return(data.frame(
      modulo = character(), variavel = character(), descricao = character(), classe_original = character(),
      n_total = integer(), n_preenchidos = integer(), n_validos_numericos = integer(),
      n_distintos = integer(), minimo = numeric(), q1 = numeric(), mediana = numeric(),
      media = numeric(), q3 = numeric(), maximo = numeric(), desvio_padrao = numeric(),
      proporcao_numerica = numeric(), status = character(), observacao = character(),
      stringsAsFactors = FALSE
    ))
  }

  nomes <- names(df)

  # Restringe a etapa de histogramas e box plots à lista fechada definida acima.
  if (exists("variaveis_numericas_para_graficos")) {
    nomes <- intersect(stringr::str_to_upper(nomes), variaveis_numericas_para_graficos)
    nomes <- names(df)[stringr::str_to_upper(names(df)) %in% nomes]
  }

  saida <- vector("list", length(nomes))

  for (i in seq_along(nomes)) {
    v <- nomes[i]

    if (eh_identificador_ou_auxiliar_local(v)) {
      next
    }

    original <- df[[v]]
    original_chr <- trimws(as.character(original))
    preenchido <- !campo_vazio(original_chr)

    n_preenchidos <- sum(preenchido, na.rm = TRUE)

    if (n_preenchidos == 0) {
      next
    }

    x_num <- converter_numero_local(original)
    x_num <- x_num[preenchido]
    x_num <- remover_codigos_especiais_numericos(x_num)
    x_num <- x_num[!is.na(x_num)]

    n_validos <- length(x_num)
    n_distintos <- length(unique(x_num))
    proporcao_numerica <- n_validos / n_preenchidos

    classe_original <- paste(class(original), collapse = "|")

    # Critério conservador:
    # - precisa ser efetivamente numérica ou quase totalmente conversível para numérico;
    # - precisa ter pelo menos alguns valores distintos para ser tratada como quantitativa,
    #   evitando variáveis categóricas codificadas como 1/2/3.
    eh_numerica <- is.numeric(original) || proporcao_numerica >= proporcao_numerica_min
    eh_quantitativa <- eh_numerica &&
      n_validos >= min_validos &&
      n_distintos >= min_distintos

    if (!eh_quantitativa) {
      next
    }

    saida[[i]] <- data.frame(
      modulo = modulo,
      variavel = v,
      descricao = obter_descricao_variavel_numerica(v),
      classe_original = classe_original,
      n_total = nrow(df),
      n_preenchidos = n_preenchidos,
      n_validos_numericos = n_validos,
      n_distintos = n_distintos,
      minimo = min(x_num, na.rm = TRUE),
      q1 = as.numeric(stats::quantile(x_num, 0.25, na.rm = TRUE, names = FALSE)),
      mediana = stats::median(x_num, na.rm = TRUE),
      media = mean(x_num, na.rm = TRUE),
      q3 = as.numeric(stats::quantile(x_num, 0.75, na.rm = TRUE, names = FALSE)),
      maximo = max(x_num, na.rm = TRUE),
      desvio_padrao = stats::sd(x_num, na.rm = TRUE),
      proporcao_numerica = proporcao_numerica,
      status = "Selecionada",
      observacao = "Variável identificada automaticamente como quantitativa.",
      stringsAsFactors = FALSE
    )
  }

  dplyr::bind_rows(saida)
}


gerar_piramide_etaria_individuo <- function(individuo_df, pasta_saida_distribuicoes) {
  if (is.null(individuo_df) || nrow(individuo_df) == 0) {
    return(NULL)
  }

  df <- as.data.frame(individuo_df, stringsAsFactors = FALSE)
  names(df) <- stringr::str_to_upper(names(df))

  var_idade <- "IDADE_INDIVIDUO_EM_ANOS"

  if (!(var_idade %in% names(df))) {
    warning("Variável IDADE_INDIVIDUO_EM_ANOS não encontrada na base de indivíduo. Pirâmide etária não gerada.")
    return(NULL)
  }

  # Variável de sexo mais provável no módulo indivíduo.
  candidatos_sexo <- c("IND0030", "SEXO", "SEXO_INDIVIDUO", "SEXO_BIOLOGICO")
  var_sexo <- candidatos_sexo[candidatos_sexo %in% names(df)][1]

  idade <- converter_numero_local(df[[var_idade]])
  idade <- idade[!is.na(idade) & idade >= 0 & idade <= 120]

  if (length(idade) == 0) {
    warning("IDADE_INDIVIDUO_EM_ANOS não possui valores válidos para gerar pirâmide etária.")
    return(NULL)
  }

  # Reconstrói base somente com registros com idade válida.
  base_piramide <- df %>%
    dplyr::mutate(
      idade_piramide = converter_numero_local(.data[[var_idade]])
    ) %>%
    dplyr::filter(!is.na(.data$idade_piramide), .data$idade_piramide >= 0, .data$idade_piramide <= 120)

  if (!is.na(var_sexo)) {
    base_piramide <- base_piramide %>%
      dplyr::mutate(
        sexo_original = as.character(.data[[var_sexo]]),
        sexo_original = stringr::str_squish(sexo_original),
        sexo_codigo = dplyr::case_when(
          sexo_original %in% c("1", "01") ~ "1",
          sexo_original %in% c("2", "02") ~ "2",
          stringr::str_detect(sexo_original, "^0?1(\\D|$)") ~ "1",
          stringr::str_detect(sexo_original, "^0?2(\\D|$)") ~ "2",
          TRUE ~ NA_character_
        )
      ) %>%
      # A pirâmide deve usar somente as categorias 1 e 2.
      # Branco, não declarado, não resposta, não se aplica e demais categorias são excluídos.
      dplyr::filter(.data$sexo_codigo %in% c("1", "2")) %>%
      dplyr::mutate(
        sexo_piramide = dplyr::case_when(
          sexo_codigo == "1" ~ "Homens",
          sexo_codigo == "2" ~ "Mulheres"
        )
      )
  } else {
    warning("Nenhuma variável de sexo encontrada. Pirâmide etária não gerada.")
    return(NULL)
  }

  if (nrow(base_piramide) == 0) {
    warning("Nenhum registro com sexo nas categorias 1 e 2. Pirâmide etária não gerada.")
    return(NULL)
  }

  cortes <- c(seq(0, 80, by = 5), Inf)
  labels_idade <- c(
    "0-4", "5-9", "10-14", "15-19", "20-24", "25-29", "30-34", "35-39",
    "40-44", "45-49", "50-54", "55-59", "60-64", "65-69", "70-74",
    "75-79", "80+"
  )

  tabela_piramide <- base_piramide %>%
    dplyr::mutate(
      grupo_idade = cut(
        idade_piramide,
        breaks = cortes,
        labels = labels_idade,
        right = FALSE,
        include.lowest = TRUE
      )
    ) %>%
    dplyr::filter(!is.na(grupo_idade)) %>%
    dplyr::count(sexo_piramide, grupo_idade, name = "frequencia") %>%
    dplyr::group_by(sexo_piramide) %>%
    dplyr::mutate(total_sexo = sum(frequencia)) %>%
    dplyr::ungroup() %>%
    dplyr::mutate(
      percentual_total = round(100 * frequencia / sum(frequencia), 2),
      valor_plot = dplyr::case_when(
        sexo_piramide %in% c("Homens", "Masculino") ~ -frequencia,
        sexo_piramide %in% c("Mulheres", "Feminino") ~ frequencia,
        TRUE ~ NA_real_
      )
    )

  # Completa grupos etários ausentes para manter o desenho da pirâmide.
  tabela_piramide <- tabela_piramide %>%
    tidyr::complete(
      sexo_piramide,
      grupo_idade = factor(labels_idade, levels = labels_idade),
      fill = list(
        frequencia = 0,
        total_sexo = 0,
        percentual_total = 0,
        valor_plot = 0
      )
    ) %>%
    dplyr::mutate(
      grupo_idade = factor(as.character(grupo_idade), levels = labels_idade)
    )

  arquivo_csv <- file.path(
    pasta_saida_distribuicoes,
    "piramide_etaria_individuo.csv"
  )

  arquivo_png <- file.path(
    pasta_saida_distribuicoes,
    "piramide_etaria_individuo.png"
  )

  tabela_piramide <- tabela_piramide %>%
    dplyr::filter(!is.na(.data$valor_plot))

  readr::write_csv2(tabela_piramide, arquivo_csv)

  grafico_piramide <- ggplot2::ggplot(
    tabela_piramide,
    ggplot2::aes(x = grupo_idade, y = valor_plot, fill = sexo_piramide)
  ) +
    ggplot2::geom_col() +
    ggplot2::coord_flip() +
    ggplot2::scale_y_continuous(labels = function(x) abs(x)) +
    ggplot2::labs(
      title = "Pirâmide etária - Indivíduo",
      subtitle = paste0(
        "Idade: IDADE_INDIVIDUO_EM_ANOS",
        ifelse(!is.na(var_sexo), paste0(" | Sexo: ", var_sexo), "")
      ),
      x = "Grupo etário",
      y = "Frequência absoluta",
      fill = "Sexo"
    ) +
    ggplot2::theme_minimal(base_size = 11)

  ggplot2::ggsave(
    filename = arquivo_png,
    plot = grafico_piramide,
    width = 9,
    height = 6,
    dpi = 120
  )

  # HTML específico da pirâmide.
  arquivo_html <- file.path(
    pasta_saida_distribuicoes,
    "piramide_etaria_individuo.html"
  )

  linhas_html <- apply(tabela_piramide, 1, function(linha) {
    paste0(
      "<tr>",
      "<td>", escapar_html_local(linha[["sexo_piramide"]]), "</td>",
      "<td>", escapar_html_local(linha[["grupo_idade"]]), "</td>",
      "<td style='text-align:right;'>", escapar_html_local(linha[["frequencia"]]), "</td>",
      "<td style='text-align:right;'>", escapar_html_local(linha[["percentual_total"]]), "</td>",
      "</tr>"
    )
  })

  html <- paste0(
    "<!DOCTYPE html>
<html lang='pt'>
<head>
<meta charset='UTF-8'>
<title>Pirâmide etária - RGPH4</title>
<style>
body { font-family: Arial, sans-serif; margin: 24px; background: #f6f7f9; color: #222; }
h1 { color: #1f3b57; }
table { border-collapse: collapse; width: 100%; font-size: 13px; background: white; }
th, td { border: 1px solid #ddd; padding: 7px; }
th { background: #1f3b57; color: white; }
tr:nth-child(even) { background: #f2f4f7; }
img { max-width: 100%; border: 1px solid #ddd; background: white; }
</style>
</head>
<body>
<h1>Pirâmide etária - Indivíduo</h1>
<p><strong>Variável de idade:</strong> IDADE_INDIVIDUO_EM_ANOS</p>
<p><strong>Variável de sexo:</strong> ", escapar_html_local(ifelse(!is.na(var_sexo), var_sexo, "não encontrada")), "</p>
<p><img src='", basename(arquivo_png), "'></p>
<table>
<tr><th>Sexo</th><th>Grupo etário</th><th>Frequência</th><th>% do total</th></tr>
", paste(linhas_html, collapse = "\n"), "
</table>
</body>
</html>"
  )

  writeLines(html, arquivo_html, useBytes = TRUE)

  list(
    arquivo_csv = arquivo_csv,
    arquivo_png = arquivo_png,
    arquivo_html = arquivo_html,
    variavel_idade = var_idade,
    variavel_sexo = var_sexo
  )
}


gerar_graficos_distribuicao_numericas <- function(bases_lista, pasta_saida_distribuicoes) {
  if (!dir.exists(pasta_saida_distribuicoes)) {
    dir.create(pasta_saida_distribuicoes, recursive = TRUE, showWarnings = FALSE)
  }

  pasta_histogramas <- file.path(pasta_saida_distribuicoes, "histogramas")
  pasta_boxplots <- file.path(pasta_saida_distribuicoes, "boxplots")

  dir.create(pasta_histogramas, recursive = TRUE, showWarnings = FALSE)
  dir.create(pasta_boxplots, recursive = TRUE, showWarnings = FALSE)

  if (exists("variaveis_numericas_para_graficos")) {
    readr::write_csv2(
      data.frame(variavel = variaveis_numericas_para_graficos, stringsAsFactors = FALSE),
      file.path(pasta_saida_distribuicoes, "variaveis_numericas_para_graficos_selecionadas.csv")
    )
  }

  indice_variaveis <- list()
  indice_graficos <- list()

  for (modulo in names(bases_lista)) {
    df <- bases_lista[[modulo]]

    if (is.null(df) || nrow(df) == 0) {
      next
    }

    df <- as.data.frame(df, stringsAsFactors = FALSE)

    variaveis_quant <- identificar_variaveis_quantitativas_modulo(df, modulo)

    if (nrow(variaveis_quant) == 0) {
      indice_variaveis[[modulo]] <- data.frame(
        modulo = modulo,
        variavel = NA_character_,
        descricao = NA_character_,
        classe_original = NA_character_,
        n_total = nrow(df),
        n_preenchidos = 0L,
        n_validos_numericos = 0L,
        n_distintos = 0L,
        minimo = NA_real_,
        q1 = NA_real_,
        mediana = NA_real_,
        media = NA_real_,
        q3 = NA_real_,
        maximo = NA_real_,
        desvio_padrao = NA_real_,
        proporcao_numerica = NA_real_,
        status = "Sem variáveis selecionadas",
        observacao = "Nenhuma variável quantitativa identificada pelo critério automático.",
        stringsAsFactors = FALSE
      )
      next
    }

    indice_variaveis[[modulo]] <- variaveis_quant

    for (j in seq_len(nrow(variaveis_quant))) {
      v <- variaveis_quant$variavel[j]

      x <- converter_numero_local(df[[v]])
      x <- remover_codigos_especiais_numericos(x)
      x <- x[!is.na(x)]

      if (length(x) < 2) {
        next
      }

      dados_plot <- data.frame(valor = x)

      nome_base <- paste0(
        limpar_nome_arquivo_local(modulo),
        "__",
        limpar_nome_arquivo_local(v)
      )

      arquivo_hist <- file.path(pasta_histogramas, paste0(nome_base, "_histograma.png"))
      arquivo_box <- file.path(pasta_boxplots, paste0(nome_base, "_boxplot.png"))

      desc_v <- obter_descricao_variavel_numerica(v)
      titulo_base <- ifelse(
        is.na(desc_v) || stringr::str_squish(desc_v) == "",
        paste0(modulo, " - ", v),
        paste0(modulo, " - ", v, " - ", desc_v)
      )

      g_hist <- ggplot2::ggplot(dados_plot, ggplot2::aes(x = valor)) +
        ggplot2::geom_histogram(bins = 30, na.rm = TRUE) +
        ggplot2::labs(
          title = paste0("Histograma - ", titulo_base),
          x = v,
          y = "Frequência"
        ) +
        ggplot2::theme_minimal(base_size = 11)

      ggplot2::ggsave(
        filename = arquivo_hist,
        plot = g_hist,
        width = 9,
        height = 5.5,
        dpi = 120
      )

      g_box <- ggplot2::ggplot(dados_plot, ggplot2::aes(y = valor, x = "")) +
        ggplot2::geom_boxplot(na.rm = TRUE) +
        ggplot2::labs(
          title = paste0("Box plot - ", titulo_base),
          x = NULL,
          y = v
        ) +
        ggplot2::theme_minimal(base_size = 11)

      ggplot2::ggsave(
        filename = arquivo_box,
        plot = g_box,
        width = 6,
        height = 5.5,
        dpi = 120
      )

      indice_graficos[[length(indice_graficos) + 1]] <- data.frame(
        modulo = modulo,
        variavel = v,
        descricao = obter_descricao_variavel_numerica(v),
        n_validos_numericos = length(x),
        n_distintos = length(unique(x)),
        arquivo_histograma = arquivo_hist,
        arquivo_boxplot = arquivo_box,
        stringsAsFactors = FALSE
      )
    }
  }

  variaveis_quantitativas <- dplyr::bind_rows(indice_variaveis)
  graficos_distribuicoes <- dplyr::bind_rows(indice_graficos)

  arquivo_variaveis <- file.path(
    pasta_saida_distribuicoes,
    "variaveis_quantitativas_identificadas.csv"
  )

  arquivo_graficos <- file.path(
    pasta_saida_distribuicoes,
    "indice_graficos_distribuicoes_variaveis_numericas.csv"
  )

  readr::write_csv2(variaveis_quantitativas, arquivo_variaveis)
  readr::write_csv2(graficos_distribuicoes, arquivo_graficos)

  # Índice HTML simples para navegação dos gráficos.
  linhas_html <- ""
  if (nrow(graficos_distribuicoes) > 0) {
    linhas_html <- apply(graficos_distribuicoes, 1, function(linha) {
      hist_rel <- file.path("histogramas", basename(linha[["arquivo_histograma"]]))
      box_rel <- file.path("boxplots", basename(linha[["arquivo_boxplot"]]))

      paste0(
        "<tr>",
        "<td>", escapar_html_local(linha[["modulo"]]), "</td>",
        "<td>", escapar_html_local(linha[["variavel"]]), "</td>",
        "<td>", escapar_html_local(linha[["descricao"]]), "</td>",
        "<td style='text-align:right;'>", escapar_html_local(linha[["n_validos_numericos"]]), "</td>",
        "<td style='text-align:right;'>", escapar_html_local(linha[["n_distintos"]]), "</td>",
        "<td><a href='", escapar_html_local(hist_rel), "'>Histograma</a></td>",
        "<td><a href='", escapar_html_local(box_rel), "'>Box plot</a></td>",
        "</tr>"
      )
    })
    linhas_html <- paste(linhas_html, collapse = "\n")
  } else {
    linhas_html <- "<tr><td colspan='7'>Nenhum gráfico de distribuição foi gerado.</td></tr>"
  }

  html_indice <- paste0(
    "<!DOCTYPE html>
<html lang='pt'>
<head>
<meta charset='UTF-8'>
<title>Distribuições de variáveis numéricas - RGPH4</title>
<style>
body { font-family: Arial, sans-serif; margin: 24px; background: #f6f7f9; color: #222; }
h1 { color: #1f3b57; }
table { border-collapse: collapse; width: 100%; font-size: 13px; background: white; }
th, td { border: 1px solid #ddd; padding: 7px; }
th { background: #1f3b57; color: white; }
tr:nth-child(even) { background: #f2f4f7; }
a { color: #1f3b57; }
.nota { background: #fff3cd; border: 1px solid #ffeeba; padding: 12px; margin: 12px 0; }
</style>
</head>
<body>
<h1>Distribuições de variáveis numéricas - RGPH4</h1>
<div class='nota'>
Foram gerados histogramas e box plots somente para a lista fechada de variáveis quantitativas definida no script.
Variáveis identificadoras, auxiliares, de status e derivadas *_PLAUS foram descartadas. Códigos especiais
numéricos negativos de não resposta também foram removidos dos gráficos.
</div>
<p><strong>Variáveis identificadas:</strong> <a href='", basename(arquivo_variaveis), "'>CSV</a></p>
<p><strong>Índice dos gráficos:</strong> <a href='", basename(arquivo_graficos), "'>CSV</a></p>
<table>
<tr><th>Módulo</th><th>Variável</th><th>Descrição</th><th>N válidos</th><th>N distintos</th><th>Histograma</th><th>Box plot</th></tr>
", linhas_html, "
</table>
</body>
</html>"
  )

  arquivo_html <- file.path(
    pasta_saida_distribuicoes,
    "indice_distribuicoes_variaveis_numericas.html"
  )

  writeLines(html_indice, arquivo_html, useBytes = TRUE)

  list(
    variaveis_quantitativas = variaveis_quantitativas,
    graficos_distribuicoes = graficos_distribuicoes,
    arquivo_variaveis = arquivo_variaveis,
    arquivo_graficos = arquivo_graficos,
    arquivo_html = arquivo_html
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

criar_alertas_vazio_local <- function() {
  colunas <- c(
    "id_execucao", "data_execucao", "equipe_responsavel", "modulo",
    "tipo_alerta", "nome_controle", "variavel_concernida", "valores_observados",
    "unidade_analise", "COD_REGIAO", "COD_SETOR", "COD_ZONA_CONTROLE", "COD_DR",
    "COD_LOC", "EDA000", "ALA000", "AFA000", "INA000", "IND0010",
    "EMA000", "MOA000", "agente", "controlador", "tablet", "versao_app",
    "versao_xml", "data_sincronizacao", "gravidade_plausibilidade", "prioridade",
    "acao_proposta", "status_alerta", "observacao_tecnica",
    "valor_numerico", "limiar_usado", "metodo_limiar"
  )
  
  as.data.frame(
    setNames(replicate(length(colunas), character(0), simplify = FALSE), colunas),
    stringsAsFactors = FALSE
  )
}

alertas_atipicos_univariados <- criar_alertas_vazio_local()

limiares_atipicos_univariados <- data.frame(
  base = character(),
  modulo = character(),
  variavel = character(),
  nome_controle = character(),
  metodo_limiar = character(),
  sentido = character(),
  n_validos = integer(),
  minimo = numeric(),
  q1 = numeric(),
  mediana = numeric(),
  media = numeric(),
  q3 = numeric(),
  maximo = numeric(),
  percentil_usado = numeric(),
  limiar_percentil = numeric(),
  limiar_iqr = numeric(),
  limiar_fixo = numeric(),
  limiar_final = numeric(),
  alertas = integer(),
  status = character(),
  observacao = character(),
  stringsAsFactors = FALSE
)

adicionar_limiar <- function(base, modulo, variavel, nome_controle, metodo_limiar, sentido,
                             x, percentil_usado, limiar_percentil, limiar_iqr,
                             limiar_fixo, limiar_final, alertas, status, observacao) {
  
  x_validos <- x[!is.na(x)]
  
  if (length(x_validos) == 0) {
    linha <- data.frame(
      base = base, modulo = modulo, variavel = variavel, nome_controle = nome_controle,
      metodo_limiar = metodo_limiar, sentido = sentido, n_validos = 0,
      minimo = NA_real_, q1 = NA_real_, mediana = NA_real_, media = NA_real_, q3 = NA_real_, maximo = NA_real_,
      percentil_usado = percentil_usado, limiar_percentil = limiar_percentil,
      limiar_iqr = limiar_iqr, limiar_fixo = limiar_fixo, limiar_final = limiar_final,
      alertas = alertas, status = status, observacao = observacao,
      stringsAsFactors = FALSE
    )
  } else {
    linha <- data.frame(
      base = base, modulo = modulo, variavel = variavel, nome_controle = nome_controle,
      metodo_limiar = metodo_limiar, sentido = sentido, n_validos = length(x_validos),
      minimo = min(x_validos, na.rm = TRUE),
      q1 = as.numeric(quantile(x_validos, 0.25, na.rm = TRUE, names = FALSE)),
      mediana = median(x_validos, na.rm = TRUE),
      media = mean(x_validos, na.rm = TRUE),
      q3 = as.numeric(quantile(x_validos, 0.75, na.rm = TRUE, names = FALSE)),
      maximo = max(x_validos, na.rm = TRUE),
      percentil_usado = percentil_usado,
      limiar_percentil = limiar_percentil,
      limiar_iqr = limiar_iqr,
      limiar_fixo = limiar_fixo,
      limiar_final = limiar_final,
      alertas = alertas,
      status = status,
      observacao = observacao,
      stringsAsFactors = FALSE
    )
  }
  
  limiares_atipicos_univariados <<- bind_rows(limiares_atipicos_univariados, linha)
}

adicionar_alertas_atipicos <- function(df, ids, x, limiar, metodo, modulo, equipe,
                                       unidade_analise, nome_controle, variavel,
                                       variaveis_contexto = character(),
                                       gravidade = "Atenção",
                                       acao = "Revisar centralmente",
                                       observacao = "Valor atípico univariado.") {
  
  ids <- ids[!is.na(ids)]
  if (length(ids) == 0) return(NULL)
  
  variaveis_alerta <- unique(c(variavel, variaveis_contexto))
  
  novas <- data.frame(
    id_execucao = rep(id_execucao_plausibilidade, length(ids)),
    data_execucao = rep(as.character(data_hora_execucao_plausibilidade), length(ids)),
    equipe_responsavel = rep(equipe, length(ids)),
    modulo = rep(modulo, length(ids)),
    tipo_alerta = rep("Atípico univariado", length(ids)),
    nome_controle = rep(nome_controle, length(ids)),
    variavel_concernida = rep(variavel, length(ids)),
    valores_observados = montar_valores_observados(df, ids, variaveis_alerta),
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
    valor_numerico = as.character(x[ids]),
    limiar_usado = as.character(limiar),
    metodo_limiar = rep(metodo, length(ids)),
    stringsAsFactors = FALSE
  )
  
  alertas_atipicos_univariados <<- bind_rows(alertas_atipicos_univariados, novas)
}

calcular_limiar_alto <- function(x, limiar_fixo = NA_real_, percentil = parametros_atipicos_univariados$percentil_alto,
                                 multiplicador_iqr = parametros_atipicos_univariados$multiplicador_iqr,
                                 minimo_casos = parametros_atipicos_univariados$minimo_casos_validos_para_limiar) {
  
  x_validos <- x[!is.na(x)]
  
  if (length(x_validos) == 0) {
    return(list(limiar = NA_real_, limiar_percentil = NA_real_, limiar_iqr = NA_real_, metodo = "sem_valores_validos"))
  }
  
  limiar_percentil <- NA_real_
  limiar_iqr <- NA_real_
  
  if (length(x_validos) >= minimo_casos) {
    limiar_percentil <- as.numeric(quantile(x_validos, percentil, na.rm = TRUE, names = FALSE, type = 7))
    
    q1 <- as.numeric(quantile(x_validos, 0.25, na.rm = TRUE, names = FALSE, type = 7))
    q3 <- as.numeric(quantile(x_validos, 0.75, na.rm = TRUE, names = FALSE, type = 7))
    iqr <- q3 - q1
    
    if (!is.na(iqr) && iqr > 0) {
      limiar_iqr <- q3 + multiplicador_iqr * iqr
    }
  }
  
  candidatos <- c(limiar_fixo, limiar_percentil, limiar_iqr)
  candidatos <- candidatos[!is.na(candidatos)]
  
  if (length(candidatos) == 0) {
    return(list(limiar = NA_real_, limiar_percentil = limiar_percentil, limiar_iqr = limiar_iqr, metodo = "limiar_nao_calculado"))
  }
  
  # Usa o maior limiar disponível para reduzir falsos positivos.
  limiar_final <- max(candidatos, na.rm = TRUE)
  
  metodo <- paste(
    c(
      ifelse(!is.na(limiar_fixo), "fixo", NA_character_),
      ifelse(!is.na(limiar_percentil), paste0("p", percentil), NA_character_),
      ifelse(!is.na(limiar_iqr), "iqr", NA_character_)
    )[!is.na(c(
      ifelse(!is.na(limiar_fixo), "fixo", NA_character_),
      ifelse(!is.na(limiar_percentil), paste0("p", percentil), NA_character_),
      ifelse(!is.na(limiar_iqr), "iqr", NA_character_)
    ))],
    collapse = "+"
  )
  
  list(limiar = limiar_final, limiar_percentil = limiar_percentil, limiar_iqr = limiar_iqr, metodo = metodo)
}

aplicar_atipico_alto <- function(df, variavel, nome_controle, modulo, equipe, unidade_analise,
                                 variaveis_contexto = character(), limiar_fixo = NA_real_,
                                 gravidade = "Atenção", acao = "Revisar centralmente",
                                 observacao = "Valor alto em relação ao conjunto observado.") {
  
  if (is.null(df) || nrow(df) == 0) {
    adicionar_limiar("", modulo, variavel, nome_controle, "não executado", "alto", numeric(0), NA_real_, NA_real_, NA_real_, limiar_fixo, NA_real_, 0L, "Não executada", "Base vazia.")
    return(NULL)
  }
  
  if (!(variavel %in% names(df))) {
    adicionar_limiar("", modulo, variavel, nome_controle, "não executado", "alto", numeric(0), NA_real_, NA_real_, NA_real_, limiar_fixo, NA_real_, 0L, "Não executada", paste0("Variável ", variavel, " ausente."))
    return(NULL)
  }
  
  x <- get_num(df, variavel)
  lim <- calcular_limiar_alto(x, limiar_fixo = limiar_fixo)
  
  if (is.na(lim$limiar)) {
    adicionar_limiar("", modulo, variavel, nome_controle, lim$metodo, "alto", x, parametros_atipicos_univariados$percentil_alto, lim$limiar_percentil, lim$limiar_iqr, limiar_fixo, lim$limiar, 0L, "Não executada", "Limiar não pôde ser calculado.")
    return(NULL)
  }
  
  ids <- which(!is.na(x) & x >= lim$limiar)
  
  adicionar_alertas_atipicos(
    df = df,
    ids = ids,
    x = x,
    limiar = lim$limiar,
    metodo = lim$metodo,
    modulo = modulo,
    equipe = equipe,
    unidade_analise = unidade_analise,
    nome_controle = nome_controle,
    variavel = variavel,
    variaveis_contexto = variaveis_contexto,
    gravidade = gravidade,
    acao = acao,
    observacao = paste0(observacao, " Limiar usado: ", round(lim$limiar, 2), ".")
  )
  
  adicionar_limiar(
    base = unidade_analise,
    modulo = modulo,
    variavel = variavel,
    nome_controle = nome_controle,
    metodo_limiar = lim$metodo,
    sentido = "alto",
    x = x,
    percentil_usado = parametros_atipicos_univariados$percentil_alto,
    limiar_percentil = lim$limiar_percentil,
    limiar_iqr = lim$limiar_iqr,
    limiar_fixo = limiar_fixo,
    limiar_final = lim$limiar,
    alertas = length(ids),
    status = "Executada",
    observacao = observacao
  )
}

aplicar_atipico_fixo_alto <- function(df, variavel, limiar, nome_controle, modulo, equipe, unidade_analise,
                                      variaveis_contexto = character(), gravidade = "Atenção",
                                      acao = "Revisar centralmente", observacao = "Valor acima de limiar fixo.") {
  
  if (is.null(df) || nrow(df) == 0) {
    adicionar_limiar("", modulo, variavel, nome_controle, "fixo", "alto", numeric(0), NA_real_, NA_real_, NA_real_, limiar, limiar, 0L, "Não executada", "Base vazia.")
    return(NULL)
  }
  
  if (!(variavel %in% names(df))) {
    adicionar_limiar("", modulo, variavel, nome_controle, "fixo", "alto", numeric(0), NA_real_, NA_real_, NA_real_, limiar, limiar, 0L, "Não executada", paste0("Variável ", variavel, " ausente."))
    return(NULL)
  }
  
  x <- get_num(df, variavel)
  ids <- which(!is.na(x) & x >= limiar)
  
  adicionar_alertas_atipicos(
    df = df,
    ids = ids,
    x = x,
    limiar = limiar,
    metodo = "fixo",
    modulo = modulo,
    equipe = equipe,
    unidade_analise = unidade_analise,
    nome_controle = nome_controle,
    variavel = variavel,
    variaveis_contexto = variaveis_contexto,
    gravidade = gravidade,
    acao = acao,
    observacao = paste0(observacao, " Limiar usado: ", limiar, ".")
  )
  
  adicionar_limiar(
    base = unidade_analise,
    modulo = modulo,
    variavel = variavel,
    nome_controle = nome_controle,
    metodo_limiar = "fixo",
    sentido = "alto",
    x = x,
    percentil_usado = NA_real_,
    limiar_percentil = NA_real_,
    limiar_iqr = NA_real_,
    limiar_fixo = limiar,
    limiar_final = limiar,
    alertas = length(ids),
    status = "Executada",
    observacao = observacao
  )
}

aplicar_atipico_fixo_baixo <- function(df, variavel, limiar, nome_controle, modulo, equipe, unidade_analise,
                                       variaveis_contexto = character(), gravidade = "Atenção",
                                       acao = "Revisar centralmente", observacao = "Valor abaixo de limiar fixo.") {
  
  if (is.null(df) || nrow(df) == 0) {
    adicionar_limiar("", modulo, variavel, nome_controle, "fixo", "baixo", numeric(0), NA_real_, NA_real_, NA_real_, limiar, limiar, 0L, "Não executada", "Base vazia.")
    return(NULL)
  }
  
  if (!(variavel %in% names(df))) {
    adicionar_limiar("", modulo, variavel, nome_controle, "fixo", "baixo", numeric(0), NA_real_, NA_real_, NA_real_, limiar, limiar, 0L, "Não executada", paste0("Variável ", variavel, " ausente."))
    return(NULL)
  }
  
  x <- get_num(df, variavel)
  ids <- which(!is.na(x) & x < limiar)
  
  adicionar_alertas_atipicos(
    df = df,
    ids = ids,
    x = x,
    limiar = limiar,
    metodo = "fixo_baixo",
    modulo = modulo,
    equipe = equipe,
    unidade_analise = unidade_analise,
    nome_controle = nome_controle,
    variavel = variavel,
    variaveis_contexto = variaveis_contexto,
    gravidade = gravidade,
    acao = acao,
    observacao = paste0(observacao, " Limiar usado: menor que ", limiar, ".")
  )
  
  adicionar_limiar(
    base = unidade_analise,
    modulo = modulo,
    variavel = variavel,
    nome_controle = nome_controle,
    metodo_limiar = "fixo_baixo",
    sentido = "baixo",
    x = x,
    percentil_usado = NA_real_,
    limiar_percentil = NA_real_,
    limiar_iqr = NA_real_,
    limiar_fixo = limiar,
    limiar_final = limiar,
    alertas = length(ids),
    status = "Executada",
    observacao = observacao
  )
}


# ------------------------------------------------------------
# 5. Carregar bases derivadas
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
agregado_df <- if ("agregado" %in% names(bases_derivadas)) as.data.frame(bases_derivadas$agregado, stringsAsFactors = FALSE) else data.frame()
alojamento_df <- if ("alojamento" %in% names(bases_derivadas)) as.data.frame(bases_derivadas$alojamento, stringsAsFactors = FALSE) else data.frame()
edificio_df <- if ("edificio" %in% names(bases_derivadas)) as.data.frame(bases_derivadas$edificio, stringsAsFactors = FALSE) else data.frame()
emigracao_df <- if ("agregado_emigracao" %in% names(bases_derivadas)) as.data.frame(bases_derivadas$agregado_emigracao, stringsAsFactors = FALSE) else data.frame()
mortalidade_df <- if ("agregado_mortalidade" %in% names(bases_derivadas)) as.data.frame(bases_derivadas$agregado_mortalidade, stringsAsFactors = FALSE) else data.frame()


# ------------------------------------------------------------
# 5.1 Gerar histogramas e box plots para variáveis numéricas
# ------------------------------------------------------------

pasta_distribuicoes_variaveis_numericas <- "C:/Users/AI-TIC--03/Documents/Guine Buissau/Análise de dados/output_plausibilidade_rgph4/09_distribuições_variáveis_numericas"

arquivo_dicionario_plausibilidade <- "C:/Users/AI-TIC--03/Documents/Guine Buissau/Análise de dados/output_plausibilidade_rgph4/01_regras_e_dicionarios/dicionario_plausibilidade.rds"

# Lista fechada de variáveis quantitativas para histogramas e box plots.
variaveis_numericas_para_graficos <- c(
  "EDXPT",
  "EDYPT",
  "EDZPT",
  "ED_PRECISAO_PT",
  "ED_NUMSAT_PT",
  "ALB001",
  "ALC001",
  "ALI001",
  "AFC001",
  "AFC002",
  "AFC003",
  "AFF002",
  "AFG002",
  "AFH001",
  "EMA003",
  "EMA004",
  "EMA004A",
  "MOA002",
  "MOA003",
  "MOA004",
  "MOA006",
  "MOA006A",
  "MOA006B",
  "MOA006C",
  "IDADE_INDIVIDUO_EM_ANOS_MOR",
  "IND0070",
  "IND0071",
  "IND0072",
  "IND0073",
  "IND0081",
  "IND0082",
  "IND0151",
  "IND0152",
  "IND0440",
  "IND0490",
  "IND0501",
  "IND0502",
  "IND0511",
  "IND0512",
  "IND0514",
  "IND0515",
  "IND0521",
  "IND052A",
  "IND052B",
  "IND052C",
  "INU006",
  "INU0061",
  "INU0062",
  "INU0063",
  "INU007",
  "IDADE_INDIVIDUO_EM_ANOS"
) |> unique() |> stringr::str_to_upper()


dir.create(pasta_distribuicoes_variaveis_numericas, recursive = TRUE, showWarnings = FALSE)

# Diagnóstico simples do dicionário usado para descrições.
if (file.exists(arquivo_dicionario_plausibilidade)) {
  dicionario_plausibilidade <- readRDS(arquivo_dicionario_plausibilidade)

  if (is.list(dicionario_plausibilidade) && !inherits(dicionario_plausibilidade, "data.frame")) {
    partes_dp_diag <- dicionario_plausibilidade[
      vapply(dicionario_plausibilidade, inherits, logical(1), what = "data.frame")
    ]
    if (length(partes_dp_diag) > 0) {
      dicionario_plausibilidade <- dplyr::bind_rows(lapply(partes_dp_diag, tibble::as_tibble))
    }
  }

  if (inherits(dicionario_plausibilidade, "data.frame")) {
    readr::write_csv2(
      data.frame(
        colunas_dicionario_plausibilidade = names(dicionario_plausibilidade),
        stringsAsFactors = FALSE
      ),
      file.path(pasta_distribuicoes_variaveis_numericas, "diagnostico_colunas_dicionario_plausibilidade.csv")
    )
  }
}

arquivo_dicionario_plausibilidade <- "C:/Users/AI-TIC--03/Documents/Guine Buissau/Análise de dados/output_plausibilidade_rgph4/01_regras_e_dicionarios/dicionario_plausibilidade.rds"

bases_para_distribuicoes_numericas <- list(
  individuo = individuo_df,
  agregado = agregado_df,
  alojamento = alojamento_df,
  edificio = edificio_df,
  agregado_emigracao = emigracao_df,
  agregado_mortalidade = mortalidade_df
)

resultado_distribuicoes_variaveis_numericas <- gerar_graficos_distribuicao_numericas(
  bases_lista = bases_para_distribuicoes_numericas,
  pasta_saida_distribuicoes = pasta_distribuicoes_variaveis_numericas
)

resultado_piramide_etaria_individuo <- gerar_piramide_etaria_individuo(
  individuo_df = individuo_df,
  pasta_saida_distribuicoes = pasta_distribuicoes_variaveis_numericas
)


variaveis_quantitativas_identificadas <- resultado_distribuicoes_variaveis_numericas$variaveis_quantitativas
indice_graficos_distribuicoes_variaveis_numericas <- resultado_distribuicoes_variaveis_numericas$graficos_distribuicoes



# ------------------------------------------------------------
# 6. Aplicar controles univariados - indivíduo
# ------------------------------------------------------------
# Regras univariadas explicitamente previstas na especificação da sala de veille:
# - nascimento após a data de referência, identificado por idade calculada pela data menor que zero;
# - idade exata por data de nascimento igual ou superior a 100 anos;
# - idade presumida em meses inválida ou incomum quando IND0081 >= 12;
# - idade presumida em anos igual ou superior a 100 anos.
# As regras que dependem de combinação com sexo, parentesco, escolaridade,
# fecundidade por faixa etária ou consistências internas ficam para o script 25.

aplicar_atipico_fixo_baixo(
  individuo_df,
  "IDADE_POR_DATA_PLAUSIBILIDADE",
  0,
  "Nascimento após a data de referência",
  "individuo_demografia", "C", "individuo",
  c("IND0071", "IND0072", "IND0073", "DATA_NASCIMENTO_PLAUSIBILIDADE", "AFA000", "IND0010"),
  "Crítico de plausibilidade", "Verificar com supervisor",
  "A idade calculada pela data de nascimento ficou negativa, indicando nascimento após a data de referência."
)

aplicar_atipico_fixo_alto(
  individuo_df,
  "IDADE_POR_DATA_PLAUSIBILIDADE",
  parametros_atipicos_univariados$idade_por_data_alerta_100_mais,
  "Idade por data de nascimento de 100 anos ou mais",
  "individuo_demografia", "C", "individuo",
  c("IND0071", "IND0072", "IND0073", "DATA_NASCIMENTO_PLAUSIBILIDADE", "IDADE_REVOLU_PLAUSIBILIDADE", "AFA000", "IND0010"),
  "Prioritário", "Verificar com supervisor",
  "A idade calculada pela data de nascimento é igual ou superior a 100 anos."
)

aplicar_atipico_fixo_alto(
  individuo_df,
  "IND0081",
  parametros_atipicos_univariados$idade_meses_invalida_alerta,
  "Idade declarada em meses igual ou superior a 12",
  "individuo_demografia", "C", "individuo",
  c("IND0080", "IND0082", "IDADE_REVOLU_PLAUSIBILIDADE", "INDICADOR_IDADE_OBTIDA_POR", "AFA000", "IND0010"),
  "Crítico de plausibilidade", "Verificar com supervisor",
  "IND0081 representa idade em meses e deveria estar entre 0 e 11."
)

aplicar_atipico_fixo_alto(
  individuo_df,
  "IND0082",
  parametros_atipicos_univariados$idade_presumida_anos_alerta_100,
  "Idade declarada em anos de 100 anos ou mais",
  "individuo_demografia", "C", "individuo",
  c("IND0080", "IND0081", "IDADE_REVOLU_PLAUSIBILIDADE", "INDICADOR_IDADE_OBTIDA_POR", "AFA000", "IND0010"),
  "Prioritário", "Verificar com supervisor",
  "IND0082 representa idade declarada em anos e é igual ou superior a 100."
)

aplicar_atipico_fixo_alto(
  individuo_df,
  "IDADE_REVOLU_PLAUSIBILIDADE",
  parametros_atipicos_univariados$idade_alerta_100_mais,
  "Pessoa com idade de 100 anos ou mais",
  "individuo_demografia", "C", "individuo",
  c("IND0030", "ORIGEM_IDADE_PLAUSIBILIDADE", "INDICADOR_IDADE_OBTIDA_POR", "AFA000", "IND0010"),
  "Prioritário", "Verificar com supervisor",
  "Idade igual ou superior a 100 anos é válida, mas deve ser conferida como caso atípico."
)

aplicar_atipico_fixo_alto(
  individuo_df,
  "IDADE_REVOLU_PLAUSIBILIDADE",
  parametros_atipicos_univariados$idade_alerta_120_mais,
  "Pessoa com idade de 120 anos ou mais",
  "individuo_demografia", "C", "individuo",
  c("IND0030", "ORIGEM_IDADE_PLAUSIBILIDADE", "INDICADOR_IDADE_OBTIDA_POR", "AFA000", "IND0010"),
  "Crítico de plausibilidade", "Enviar para verificação de campo",
  "Idade igual ou superior a 120 anos é extremamente rara e deve ser priorizada para verificação."
)

# Rendimento: usa limiar estatístico alto. Não fixa valor monetário para permitir calibração pelos dados observados.
aplicar_atipico_alto(
  individuo_df,
  "IND0440",
  "Rendimento mensal habitual muito elevado",
  "individuo_trabalho", "D", "individuo",
  c("IDADE_REVOLU_PLAUSIBILIDADE", "STATUT_ACTIVITE_15_PLAUS", "IND0400", "IND0410", "IND0420"),
  NA_real_,
  "Prioritário", "Revisar centralmente",
  "Rendimento mensal habitual está no extremo superior da distribuição observada."
)

aplicar_atipico_alto(
  individuo_df,
  "IND0450",
  "Rendimento mensal percebido muito elevado",
  "individuo_trabalho", "D", "individuo",
  c("IDADE_REVOLU_PLAUSIBILIDADE", "STATUT_ACTIVITE_15_PLAUS", "IND0400", "IND0410", "IND0420", "IND0440"),
  NA_real_,
  "Prioritário", "Revisar centralmente",
  "Rendimento mensal percebido está no extremo superior da distribuição observada."
)

# Fecundidade: controles fixos e estatísticos.
aplicar_atipico_fixo_alto(
  individuo_df,
  "FILHOS_NASCIDOS_VIVOS_TOTAL_DECLARADO_PLAUS",
  parametros_atipicos_univariados$filhos_nascidos_vivos_alerta,
  "Total declarado de filhos nascidos vivos muito elevado",
  "individuo_fecundidade", "D", "individuo",
  c("IDADE_REVOLU_PLAUSIBILIDADE", "IND0030", "IND0480", "IND0501", "IND0502"),
  "Prioritário", "Revisar centralmente",
  "Número de filhos nascidos vivos igual ou superior ao limiar configurado."
)

aplicar_atipico_fixo_alto(
  individuo_df,
  "FILHOS_NASCIDOS_VIVOS_DETALHE_PLAUS",
  parametros_atipicos_univariados$filhos_nascidos_vivos_alerta,
  "Soma detalhada de filhos nascidos vivos muito elevada",
  "individuo_fecundidade", "D", "individuo",
  c("IDADE_REVOLU_PLAUSIBILIDADE", "IND0030", "IND0480", "IND0490", "IND0501", "IND0502"),
  "Prioritário", "Revisar centralmente",
  "Soma de filhos homens e mulheres nascidos vivos igual ou superior ao limiar configurado."
)

aplicar_atipico_fixo_alto(
  individuo_df,
  "FILHOS_SOBREVIVENTES_TOTAL_PLAUS",
  parametros_atipicos_univariados$filhos_sobreviventes_alerta,
  "Total de filhos sobreviventes muito elevado",
  "individuo_fecundidade", "D", "individuo",
  c("IDADE_REVOLU_PLAUSIBILIDADE", "IND0030", "IND0511", "IND0512"),
  "Atenção", "Revisar centralmente",
  "Total de filhos sobreviventes igual ou superior ao limiar configurado."
)

aplicar_atipico_fixo_alto(
  individuo_df,
  "NASCIMENTOS_12M_TOTAL_PLAUS",
  parametros_atipicos_univariados$nascimentos_12m_alerta,
  "Número elevado de nascimentos nos últimos 12 meses",
  "individuo_fecundidade", "D", "individuo",
  c("IDADE_REVOLU_PLAUSIBILIDADE", "IND0030", "IND0514", "IND0515"),
  "Prioritário", "Revisar centralmente",
  "Número de nascimentos nos últimos 12 meses igual ou superior ao limiar configurado."
)


# ------------------------------------------------------------
# 7. Aplicar controles univariados - agregado
# ------------------------------------------------------------

aplicar_atipico_fixo_alto(
  agregado_df,
  "QTD_INDIVIDUOS_CALC_PLAUS",
  parametros_atipicos_univariados$tamanho_agregado_alerta,
  "Agregado com número muito elevado de indivíduos",
  "agregado", "B", "agregado",
  c("AFH001", "AFH001_NUM_PLAUS", "AFA000"),
  "Prioritário", "Verificar com supervisor",
  "Agregado com número de indivíduos igual ou superior ao limiar configurado."
)

aplicar_atipico_fixo_alto(
  agregado_df,
  "AFH001_NUM_PLAUS",
  parametros_atipicos_univariados$tamanho_agregado_alerta,
  "Agregado com total declarado de pessoas muito elevado",
  "agregado", "B", "agregado",
  c("QTD_INDIVIDUOS_CALC_PLAUS", "AFA000"),
  "Prioritário", "Verificar com supervisor",
  "Total declarado de pessoas no agregado igual ou superior ao limiar configurado."
)

aplicar_atipico_fixo_alto(
  agregado_df,
  "QTD_EMIGRANTES_CALC_PLAUS",
  parametros_atipicos_univariados$emigrantes_agregado_alerta,
  "Agregado com número muito elevado de emigrantes",
  "agregado", "B", "agregado",
  c("AFF001", "AFF002", "AFF002_NUM_PLAUS", "AFA000"),
  "Atenção", "Revisar centralmente",
  "Número de emigrantes associados ao agregado igual ou superior ao limiar configurado."
)

aplicar_atipico_fixo_alto(
  agregado_df,
  "QTD_OBITOS_CALC_PLAUS",
  parametros_atipicos_univariados$obitos_agregado_alerta,
  "Agregado com número muito elevado de óbitos",
  "agregado", "B", "agregado",
  c("AFG001", "AFG002", "AFG002_NUM_PLAUS", "AFA000"),
  "Prioritário", "Verificar com supervisor",
  "Número de óbitos associados ao agregado igual ou superior ao limiar configurado."
)


# ------------------------------------------------------------
# 8. Aplicar controles univariados - alojamento
# ------------------------------------------------------------
# Variáveis numéricas de alojamento podem variar conforme o XML. O script avalia
# automaticamente variáveis terminadas em _NUM_PLAUS criadas no script 22.

vars_alojamento_num <- names(alojamento_df)[grepl("_NUM_PLAUS$", names(alojamento_df))]

if (length(vars_alojamento_num) > 0) {
  for (v in vars_alojamento_num) {
    aplicar_atipico_alto(
      alojamento_df,
      v,
      paste0("Valor muito elevado em ", v),
      "alojamento", "B", "alojamento",
      c("ALA000", "AFA000"),
      NA_real_,
      "Atenção", "Revisar centralmente",
      paste0("Valor de ", v, " está no extremo superior da distribuição observada. ")
    )
  }
} else {
  adicionar_limiar("alojamento", "alojamento", "_NUM_PLAUS", "Variáveis numéricas de alojamento", "não executado", "alto", numeric(0), NA_real_, NA_real_, NA_real_, NA_real_, NA_real_, 0L, "Não executada", "Nenhuma variável de alojamento terminada em _NUM_PLAUS encontrada.")
}


# ------------------------------------------------------------
# 9. Aplicar controles univariados - emigração e mortalidade
# ------------------------------------------------------------

aplicar_atipico_fixo_alto(
  emigracao_df,
  "IDADE_PARTIDA_PLAUS",
  parametros_atipicos_univariados$idade_partida_emigrante_alerta,
  "Emigrante com idade de partida muito elevada",
  "agregado_emigracao", "B", "emigrante",
  c("EMA000", "AFA000", "EMA001", "EMA002", "ANO_PARTIDA_PLAUS"),
  "Atenção", "Revisar centralmente",
  "Idade de partida do emigrante igual ou superior ao limiar configurado."
)

aplicar_atipico_fixo_alto(
  mortalidade_df,
  "IDADE_FALECIDO_ANOS_PLAUS",
  parametros_atipicos_univariados$idade_falecido_alerta,
  "Óbito com idade do falecido de 100 anos ou mais",
  "agregado_mortalidade", "B", "obito",
  c("MOA000", "AFA000", "MOA001", "MOA002A", "MOA004"),
  "Atenção", "Revisar centralmente",
  "Idade do falecido igual ou superior ao limiar configurado."
)


# ------------------------------------------------------------
# 10. Resumos dos alertas
# ------------------------------------------------------------

if (nrow(alertas_atipicos_univariados) > 0) {
  alertas_atipicos_univariados <- alertas_atipicos_univariados %>%
    mutate(
      prioridade = as.integer(prioridade),
      prioridade = ifelse(is.na(prioridade), prioridade_por_gravidade(gravidade_plausibilidade), prioridade),
      valor_numerico = suppressWarnings(as.numeric(valor_numerico)),
      limiar_usado = suppressWarnings(as.numeric(limiar_usado))
    ) %>%
    arrange(prioridade, equipe_responsavel, modulo, nome_controle, desc(valor_numerico))
}

resumo_atipicos_univariados <- alertas_atipicos_univariados %>%
  group_by(equipe_responsavel, modulo, nome_controle, variavel_concernida, gravidade_plausibilidade, prioridade) %>%
  summarise(alertas = n(), .groups = "drop") %>%
  arrange(prioridade, desc(alertas), equipe_responsavel, modulo)

if (nrow(resumo_atipicos_univariados) == 0) {
  resumo_atipicos_univariados <- data.frame(
    equipe_responsavel = character(), modulo = character(), nome_controle = character(),
    variavel_concernida = character(), gravidade_plausibilidade = character(),
    prioridade = integer(), alertas = integer(), stringsAsFactors = FALSE
  )
}

resumo_atipicos_por_modulo <- alertas_atipicos_univariados %>%
  group_by(equipe_responsavel, modulo, gravidade_plausibilidade, prioridade) %>%
  summarise(alertas = n(), .groups = "drop") %>%
  arrange(prioridade, desc(alertas), equipe_responsavel, modulo)

if (nrow(resumo_atipicos_por_modulo) == 0) {
  resumo_atipicos_por_modulo <- data.frame(
    equipe_responsavel = character(), modulo = character(), gravidade_plausibilidade = character(),
    prioridade = integer(), alertas = integer(), stringsAsFactors = FALSE
  )
}

resumo_atipicos_por_regiao <- alertas_atipicos_univariados %>%
  filter(!campo_vazio(COD_REGIAO)) %>%
  group_by(COD_REGIAO, equipe_responsavel, modulo) %>%
  summarise(alertas = n(), .groups = "drop") %>%
  arrange(desc(alertas), COD_REGIAO, equipe_responsavel)

if (nrow(resumo_atipicos_por_regiao) == 0) {
  resumo_atipicos_por_regiao <- data.frame(
    COD_REGIAO = character(), equipe_responsavel = character(), modulo = character(),
    alertas = integer(), stringsAsFactors = FALSE
  )
}

resumo_atipicos_por_dr <- alertas_atipicos_univariados %>%
  filter(!campo_vazio(COD_DR)) %>%
  group_by(COD_REGIAO, COD_SETOR, COD_DR, equipe_responsavel, modulo) %>%
  summarise(alertas = n(), .groups = "drop") %>%
  arrange(desc(alertas), COD_REGIAO, COD_SETOR, COD_DR)

if (nrow(resumo_atipicos_por_dr) == 0) {
  resumo_atipicos_por_dr <- data.frame(
    COD_REGIAO = character(), COD_SETOR = character(), COD_DR = character(),
    equipe_responsavel = character(), modulo = character(), alertas = integer(),
    stringsAsFactors = FALSE
  )
}

resumo_atipicos_por_agente <- alertas_atipicos_univariados %>%
  filter(!campo_vazio(agente)) %>%
  group_by(agente, equipe_responsavel, modulo) %>%
  summarise(alertas = n(), .groups = "drop") %>%
  arrange(desc(alertas), agente)

if (nrow(resumo_atipicos_por_agente) == 0) {
  resumo_atipicos_por_agente <- data.frame(
    agente = character(), equipe_responsavel = character(), modulo = character(),
    alertas = integer(), stringsAsFactors = FALSE
  )
}


# ------------------------------------------------------------
# 11. Salvar saídas
# ------------------------------------------------------------

arquivo_alertas_atipicos <- criar_nome_arquivo_local(pasta_atipicos_univariados, "alertas_atipicos_univariados", "csv")
arquivo_alertas_atipicos_rds <- criar_nome_arquivo_local(pasta_atipicos_univariados, "alertas_atipicos_univariados", "rds")
arquivo_resumo_atipicos <- criar_nome_arquivo_local(pasta_atipicos_univariados, "resumo_atipicos_univariados", "csv")
arquivo_limiares_atipicos <- criar_nome_arquivo_local(pasta_atipicos_univariados, "limiares_atipicos_univariados", "csv")
arquivo_resumo_modulo <- criar_nome_arquivo_local(pasta_atipicos_univariados, "resumo_atipicos_univariados_por_modulo", "csv")
arquivo_resumo_regiao <- criar_nome_arquivo_local(pasta_atipicos_univariados, "resumo_atipicos_univariados_por_regiao", "csv")
arquivo_resumo_dr <- criar_nome_arquivo_local(pasta_atipicos_univariados, "resumo_atipicos_univariados_por_dr", "csv")
arquivo_resumo_agente <- criar_nome_arquivo_local(pasta_atipicos_univariados, "resumo_atipicos_univariados_por_agente", "csv")
arquivo_html_atipicos <- criar_nome_arquivo_local(pasta_atipicos_univariados, "relatorio_atipicos_univariados", "html")

salvar_csv_seguro_local(alertas_atipicos_univariados, arquivo_alertas_atipicos)
salvar_rds_seguro_local(alertas_atipicos_univariados, arquivo_alertas_atipicos_rds)
salvar_csv_seguro_local(resumo_atipicos_univariados, arquivo_resumo_atipicos)
salvar_csv_seguro_local(limiares_atipicos_univariados, arquivo_limiares_atipicos)
salvar_csv_seguro_local(resumo_atipicos_por_modulo, arquivo_resumo_modulo)
salvar_csv_seguro_local(resumo_atipicos_por_regiao, arquivo_resumo_regiao)
salvar_csv_seguro_local(resumo_atipicos_por_dr, arquivo_resumo_dr)
salvar_csv_seguro_local(resumo_atipicos_por_agente, arquivo_resumo_agente)


# ------------------------------------------------------------
# 12. Relatório HTML
# ------------------------------------------------------------

total_alertas <- nrow(alertas_atipicos_univariados)
total_prioritarios <- sum(alertas_atipicos_univariados$gravidade_plausibilidade %in% c("Prioritário", "Crítico de plausibilidade"), na.rm = TRUE)
total_regras_executadas <- sum(limiares_atipicos_univariados$status == "Executada", na.rm = TRUE)
total_regras_nao_executadas <- sum(limiares_atipicos_univariados$status != "Executada", na.rm = TRUE)
total_modulos <- length(unique(alertas_atipicos_univariados$modulo[!campo_vazio(alertas_atipicos_univariados$modulo)]))
total_regioes <- length(unique(alertas_atipicos_univariados$COD_REGIAO[!campo_vazio(alertas_atipicos_univariados$COD_REGIAO)]))

top_alertas <- head(alertas_atipicos_univariados, opcoes_plausibilidade$limite_linhas_listagem_html)
top_limiares <- limiares_atipicos_univariados %>% arrange(status, desc(alertas))
top_dr <- head(resumo_atipicos_por_dr, 30)
top_agente <- head(resumo_atipicos_por_agente, 30)

html_atipicos <- paste0(
  "<!DOCTYPE html>
<html lang='pt'>
<head>
<meta charset='UTF-8'>
<title>Relatório de Atípicos Univariados - RGPH4</title>
", estilo_html_plausibilidade, "
</head>
<body>

<h1>Relatório de Atípicos Univariados - RGPH4</h1>
<p class='subtitulo'>Execução: ", escapar_html_local(as.character(data_hora_execucao_plausibilidade)), " | ID: ", escapar_html_local(id_execucao_plausibilidade), "</p>

<div class='cards'>
  <div class='card problema'><div class='numero'>", total_alertas, "</div><div class='rotulo'>Alertas de atípicos</div></div>
  <div class='card alerta'><div class='numero'>", total_prioritarios, "</div><div class='rotulo'>Alertas prioritários/críticos</div></div>
  <div class='card'><div class='numero'>", total_regras_executadas, "</div><div class='rotulo'>Controles executados</div></div>
  <div class='card alerta'><div class='numero'>", total_regras_nao_executadas, "</div><div class='rotulo'>Controles não executados</div></div>
  <div class='card operacional'><div class='numero'>", total_modulos, "</div><div class='rotulo'>Módulos com alerta</div></div>
  <div class='card operacional'><div class='numero'>", total_regioes, "</div><div class='rotulo'>Regiões com alerta</div></div>
</div>

<div class='nota'>
Este relatório identifica valores extremos ou raros analisando uma variável de cada vez. Os alertas não indicam erro automático; indicam casos válidos que merecem revisão técnica, especialmente quando concentrados em território, agente, tablet ou módulo.
</div>

<h2>Resumo por controle</h2>
<table>
  <tr><th>Equipe</th><th>Módulo</th><th>Controle</th><th>Variável</th><th>Gravidade</th><th>Prioridade</th><th>Alertas</th></tr>
  ", gerar_linhas_tabela_html_local(
    resumo_atipicos_univariados,
    c("equipe_responsavel", "modulo", "nome_controle", "variavel_concernida", "gravidade_plausibilidade", "prioridade", "alertas"),
    "Nenhum alerta de atípico encontrado."
  ), "
</table>

<h2>Limires e estatísticas usados</h2>
<table>
  <tr><th>Módulo</th><th>Variável</th><th>Controle</th><th>Método</th><th>N válidos</th><th>Mediana</th><th>Q3</th><th>Máximo</th><th>Limiar final</th><th>Alertas</th><th>Status</th></tr>
  ", gerar_linhas_tabela_html_local(
    top_limiares,
    c("modulo", "variavel", "nome_controle", "metodo_limiar", "n_validos", "mediana", "q3", "maximo", "limiar_final", "alertas", "status"),
    "Nenhum limiar calculado."
  ), "
</table>

<h2>Resumo por módulo</h2>
<table>
  <tr><th>Equipe</th><th>Módulo</th><th>Gravidade</th><th>Prioridade</th><th>Alertas</th></tr>
  ", gerar_linhas_tabela_html_local(
    resumo_atipicos_por_modulo,
    c("equipe_responsavel", "modulo", "gravidade_plausibilidade", "prioridade", "alertas"),
    "Nenhum alerta por módulo."
  ), "
</table>

<h2>Resumo por região</h2>
<table>
  <tr><th>Região</th><th>Equipe</th><th>Módulo</th><th>Alertas</th></tr>
  ", gerar_linhas_tabela_html_local(
    resumo_atipicos_por_regiao,
    c("COD_REGIAO", "equipe_responsavel", "modulo", "alertas"),
    "Nenhum alerta por região."
  ), "
</table>

<h2>Ranking por DR</h2>
<table>
  <tr><th>Região</th><th>Setor</th><th>DR</th><th>Equipe</th><th>Módulo</th><th>Alertas</th></tr>
  ", gerar_linhas_tabela_html_local(
    top_dr,
    c("COD_REGIAO", "COD_SETOR", "COD_DR", "equipe_responsavel", "modulo", "alertas"),
    "Nenhum alerta por DR."
  ), "
</table>

<h2>Ranking por agente</h2>
<table>
  <tr><th>Agente</th><th>Equipe</th><th>Módulo</th><th>Alertas</th></tr>
  ", gerar_linhas_tabela_html_local(
    top_agente,
    c("agente", "equipe_responsavel", "modulo", "alertas"),
    "Nenhum alerta por agente."
  ), "
</table>

<h2>Alertas detalhados</h2>
<p class='subtitulo'>Mostrando no máximo ", opcoes_plausibilidade$limite_linhas_listagem_html, " linhas. Para a lista completa, usar o CSV detalhado.</p>
<table>
  <tr>
    <th>Prioridade</th><th>Equipe</th><th>Módulo</th><th>Controle</th><th>Região</th><th>Setor</th><th>DR</th><th>Agregado</th><th>Indivíduo</th><th>Variável</th><th>Valor</th><th>Limiar</th><th>Ação proposta</th>
  </tr>
  ", gerar_linhas_tabela_html_local(
    top_alertas,
    c("prioridade", "equipe_responsavel", "modulo", "nome_controle", "COD_REGIAO", "COD_SETOR", "COD_DR", "AFA000", "INA000", "variavel_concernida", "valor_numerico", "limiar_usado", "acao_proposta"),
    "Nenhum alerta detalhado."
  ), "
</table>

<h2>Arquivos gerados</h2>
<table>
  <tr><th>Produto</th><th>Arquivo</th></tr>
  <tr><td>Alertas detalhados CSV</td><td>", escapar_html_local(arquivo_alertas_atipicos), "</td></tr>
  <tr><td>Alertas detalhados RDS</td><td>", escapar_html_local(arquivo_alertas_atipicos_rds), "</td></tr>
  <tr><td>Resumo por controle CSV</td><td>", escapar_html_local(arquivo_resumo_atipicos), "</td></tr>
  <tr><td>Limiar e estatísticas CSV</td><td>", escapar_html_local(arquivo_limiares_atipicos), "</td></tr>
  <tr><td>Resumo por módulo CSV</td><td>", escapar_html_local(arquivo_resumo_modulo), "</td></tr>
  <tr><td>Resumo por região CSV</td><td>", escapar_html_local(arquivo_resumo_regiao), "</td></tr>
  <tr><td>Resumo por DR CSV</td><td>", escapar_html_local(arquivo_resumo_dr), "</td></tr>
  <tr><td>Resumo por agente CSV</td><td>", escapar_html_local(arquivo_resumo_agente), "</td></tr>
  <tr><td>Relatório HTML</td><td>", escapar_html_local(arquivo_html_atipicos), "</td></tr>
</table>

<p class='rodape'>
Relatório gerado pela rotina 24_detectar_atipicos_univariados.R.
</p>

</body>
</html>"
)

writeLines(html_atipicos, arquivo_html_atipicos, useBytes = TRUE)


# ------------------------------------------------------------
# 13. Mensagem final
# ------------------------------------------------------------

if (isTRUE(opcoes_plausibilidade$mostrar_mensagens_console)) {
  cat("============================================================\n")
  cat("Detecção de atípicos univariados concluída\n")
  cat("ID da execução:", id_execucao_plausibilidade, "\n")
  cat("Total de alertas:", total_alertas, "\n")
  cat("Alertas prioritários/críticos:", total_prioritarios, "\n")
  cat("Controles executados:", total_regras_executadas, "\n")
  cat("Controles não executados:", total_regras_nao_executadas, "\n")
  cat("Alertas CSV:", arquivo_alertas_atipicos, "\n")
  cat("Limiar e estatísticas CSV:", arquivo_limiares_atipicos, "\n")
  cat("Relatório HTML:", arquivo_html_atipicos, "\n")
  cat("============================================================\n")
}
