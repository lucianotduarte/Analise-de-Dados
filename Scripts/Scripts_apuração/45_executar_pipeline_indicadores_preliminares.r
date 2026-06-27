# -*- coding: UTF-8 -*-
# ============================================================
# RGPH4 - Etapa 3: Indicadores derivados preliminares
# Script 45: Executar pipeline de indicadores preliminares
# Arquivo: 45_executar_pipeline_indicadores_preliminares.R
# ============================================================
# Objetivo:
# - Executar, de forma ordenada e auditável, os scripts da Etapa 3.
# - Rodar a configuração, preparação das bases, scripts temáticos,
#   consolidação e frequências exploratórias.
# - Registrar início, fim, duração, status, avisos, erros e arquivos de log.
# - Permitir execução completa ou parcial do pipeline.
# - Gerar CSV, RDS e relatório HTML com o resumo da execução.
#
# Ordem padrão:
# 31 - Configuração dos indicadores preliminares.
# 32 - Preparação das bases analíticas.
# 33 - Indicadores demográficos.
# 34 - Indicadores de educação.
# 35 - Indicadores de trabalho.
# 35b - Indicadores complementares de trabalho e rendimento.
# 36 - Indicadores de nupcialidade e fecundidade.
# 36b - Indicadores de migração interna e imigração internacional.
# 37 - Indicadores de mortalidade.
# 38 - Indicadores de emigração internacional.
# 39 - Indicadores de agregado familiar.
# 40 - Indicadores de alojamento.
# 41 - Indicadores de edifício.
# 42 - Consolidação geral dos indicadores preliminares.
# 43 - Frequências das variáveis primárias.
# 44 - Frequências das variáveis derivadas dos indicadores.
#
# Observação:
# Por padrão, continuar_em_caso_de_erro = TRUE. Assim, uma falha em um script
# temático não impede a execução dos demais scripts, mas fica registrada no
# relatório final. Para interromper no primeiro erro, altere para FALSE.
# ============================================================

options(stringsAsFactors = FALSE, scipen = 999, encoding = "UTF-8", warn = 1)

inicio_pipeline_45 <- Sys.time()

cat("============================================================\n")
cat("RGPH4 - Etapa 3: Script 45 - Pipeline de indicadores preliminares\n")
cat("Início:", format(inicio_pipeline_45, "%Y-%m-%d %H:%M:%S"), "\n")
cat("============================================================\n\n")

# ============================================================
# 1. Parâmetros de execução
# ============================================================

continuar_em_caso_de_erro <- TRUE
abrir_relatorio_final <- FALSE

# Para rodar apenas parte do pipeline, informe os códigos desejados, por exemplo:
# scripts_a_executar <- c("31", "32", "33", "34")
# Para executar todos, deixe NULL.
scripts_a_executar <- NULL

# Para pular algum script específico, informe os códigos, por exemplo:
# scripts_a_pular <- c("43", "44")
scripts_a_pular <- character(0)

# Define se o script 45 deve tentar checar os produtos RDS esperados após a execução.
verificar_produtos_apos_execucao <- TRUE

# Ambiente onde os scripts serão executados.
# Usar .GlobalEnv facilita a inspeção posterior dos objetos no RStudio.
ambiente_pipeline <- .GlobalEnv

# ============================================================
# 2. Funções auxiliares mínimas antes da configuração
# ============================================================

normalizar_caminho_local <- function(path) {
  normalizePath(path, winslash = "/", mustWork = FALSE)
}

criar_pasta_local <- function(path) {
  if (!dir.exists(path)) dir.create(path, recursive = TRUE, showWarnings = FALSE)
  normalizar_caminho_local(path)
}

esc_html_local <- function(x) {
  x <- as.character(x)
  x <- gsub("&", "&amp;", x, fixed = TRUE)
  x <- gsub("<", "&lt;", x, fixed = TRUE)
  x <- gsub(">", "&gt;", x, fixed = TRUE)
  x <- gsub('"', "&quot;", x, fixed = TRUE)
  x
}

valor_vazio_45 <- function(x) {
  is.na(x) | trimws(as.character(x)) == ""
}

safe_div <- function(num, den, mult = 1) {
  num <- as.numeric(num)
  den <- as.numeric(den)
  ifelse(!is.na(den) & den > 0, (num / den) * mult, NA_real_)
}

mais_recente <- function(arquivos) {
  arquivos <- arquivos[!is.na(arquivos) & file.exists(arquivos)]
  if (length(arquivos) == 0) return(NA_character_)
  arquivos[order(file.info(arquivos)$mtime, decreasing = TRUE)][1]
}

obter_pasta_raiz_inicial <- function() {
  candidatos <- c(
    if (exists("pasta_raiz", inherits = TRUE)) get("pasta_raiz", inherits = TRUE) else NA_character_,
    "C:/Users/AI-TIC--03/Documents/Guine Buissau/Análise de dados",
    getwd(),
    dirname(getwd())
  )

  candidatos <- candidatos[!is.na(candidatos) & nzchar(candidatos)]
  candidatos <- unique(normalizar_caminho_local(candidatos))

  existente <- candidatos[dir.exists(candidatos)]
  if (length(existente) > 0) return(existente[1])
  candidatos[1]
}

pasta_raiz_inicial <- obter_pasta_raiz_inicial()

# ============================================================
# 3. Localização da pasta de scripts
# ============================================================

localizar_pasta_scripts_indicadores <- function() {
  candidatos <- c(
    if (exists("pasta_scripts", inherits = TRUE)) get("pasta_scripts", inherits = TRUE) else NA_character_,
    file.path(pasta_raiz_inicial, "Scripts", "scripts_indicadores_preliminares_rgph4"),
    file.path(getwd(), "scripts_indicadores_preliminares_rgph4"),
    getwd(),
    dirname(getwd()),
    "C:/Users/AI-TIC--03/Documents/Guine Buissau/Análise de dados/Scripts/scripts_indicadores_preliminares_rgph4"
  )

  candidatos <- candidatos[!is.na(candidatos) & nzchar(candidatos)]
  candidatos <- unique(normalizar_caminho_local(candidatos))

  com_script_31 <- candidatos[file.exists(file.path(candidatos, "31_configuracao_indicadores_preliminares.R"))]
  if (length(com_script_31) > 0) return(com_script_31[1])

  existentes <- candidatos[dir.exists(candidatos)]
  if (length(existentes) > 0) return(existentes[1])

  candidatos[1]
}

pasta_scripts_pipeline <- localizar_pasta_scripts_indicadores()

# ============================================================
# 4. Catálogo de scripts do pipeline
# ============================================================

catalogo_scripts_pipeline <- data.frame(
  ordem = seq_len(16),
  codigo = c("31", "32", "33", "34", "35", "35b", "36", "36b", "37", "38", "39", "40", "41", "42", "43", "44"),
  grupo = c(
    "Configuração", "Bases", "Indicadores", "Indicadores", "Indicadores", "Indicadores",
    "Indicadores", "Indicadores", "Indicadores", "Indicadores", "Indicadores", "Indicadores",
    "Indicadores", "Consolidação", "Frequências", "Frequências"
  ),
  descricao = c(
    "Configuração dos indicadores preliminares",
    "Preparação das bases analíticas dos indicadores",
    "Indicadores demográficos",
    "Indicadores de educação",
    "Indicadores de trabalho",
    "Indicadores complementares de trabalho e rendimento",
    "Indicadores de nupcialidade e fecundidade",
    "Indicadores de migração interna e imigração internacional",
    "Indicadores de mortalidade",
    "Indicadores de emigração internacional",
    "Indicadores do agregado familiar",
    "Indicadores de alojamento",
    "Indicadores de edifício",
    "Consolidação geral dos indicadores preliminares",
    "Frequências das variáveis primárias",
    "Frequências das variáveis derivadas dos indicadores"
  ),
  obrigatorio = c(TRUE, TRUE, TRUE, TRUE, TRUE, FALSE, TRUE, FALSE, TRUE, TRUE, TRUE, TRUE, TRUE, FALSE, FALSE, FALSE),
  stringsAsFactors = FALSE
)

arquivos_candidatos_scripts <- list(
  "31" = c("31_configuracao_indicadores_preliminares.R"),
  "32" = c(
    "32_preparar_bases_indicadores_preliminares.R",
    "32_preparar_bases_analiticas_indicadores.R",
    "32_preparar_bases_derivadas_indicadores.R"
  ),
  "33" = c("33_calcular_indicadores_demograficos.R", "33_calcular_indicadores_demográficos.R"),
  "34" = c("34_calcular_indicadores_educacao.R", "34_calcular_indicadores_educação.R"),
  "35" = c("35_calcular_indicadores_trabalho.R"),
  "35b" = c(
    "35b_calcular_indicadores_trabalho_complementares.R",
    "35b_calcular_indicadores_trabalho_rendimento.R",
    "35b_calcular_indicadores_trabalho_e_rendimento.R",
    "35b_calcular_indicadores_complementares_trabalho_rendimento.R"
  ),
  "36" = c(
    "36_calcular_indicadores_nupcialidade_fecundidade.R",
    "36_calcular_indicadores_fecundidade_nupcialidade.R",
    "36_calcular_indicadores_nupcialidade.R"
  ),
  "36b" = c(
    "36b_calcular_indicadores_migracao_interna_imigracao.R",
    "36b_calcular_indicadores_migração_interna_imigração.R",
    "36b_calcular_indicadores_migracao.R"
  ),
  "37" = c("37_calcular_indicadores_mortalidade.R"),
  "38" = c(
    "38_calcular_indicadores_emigracao_internacional.R",
    "38_calcular_indicadores_emigração_internacional.R",
    "38_calcular_indicadores_emigracao.R"
  ),
  "39" = c("39_calcular_indicadores_agregado_familiar.R", "39_calcular_indicadores_agregado.R"),
  "40" = c("40_calcular_indicadores_alojamento.R"),
  "41" = c("41_calcular_indicadores_edificio.R", "41_calcular_indicadores_edifício.R"),
  "42" = c("42_consolidar_indicadores_preliminares.R"),
  "43" = c("43_gerar_frequencias_variaveis_primarias.R", "43_gerar_frequências_variáveis_primárias.R"),
  "44" = c(
    "44_gerar_frequencias_variaveis_derivadas_indicadores.R",
    "44_gerar_frequências_variáveis_derivadas_indicadores.R"
  )
)

produtos_esperados_por_script <- list(
  "32" = c("bases_indicadores_atual.rds", "bases_analiticas_indicadores_atual.rds"),
  "33" = c("produtos_indicadores_demograficos_atual.rds"),
  "34" = c("produtos_indicadores_educacao_atual.rds"),
  "35" = c("produtos_indicadores_trabalho_atual.rds"),
  "35b" = c("produtos_indicadores_trabalho_complementares_atual.rds", "produtos_indicadores_trabalho_rendimento_atual.rds"),
  "36" = c("produtos_indicadores_nupcialidade_fecundidade_atual.rds"),
  "36b" = c("produtos_indicadores_migracao_atual.rds"),
  "37" = c("produtos_indicadores_mortalidade_atual.rds"),
  "38" = c("produtos_indicadores_emigracao_atual.rds"),
  "39" = c("produtos_indicadores_agregado_atual.rds"),
  "40" = c("produtos_indicadores_alojamento_atual.rds"),
  "41" = c("produtos_indicadores_edificio_atual.rds"),
  "42" = c("produtos_consolidacao_indicadores_etapa3_atual.rds"),
  "43" = c("produtos_frequencias_variaveis_primarias_atual.rds"),
  "44" = c("produtos_frequencias_variaveis_derivadas_indicadores_atual.rds")
)

# ============================================================
# 5. Selecionar scripts para execução
# ============================================================

selecionar_scripts_pipeline <- function(catalogo) {
  out <- catalogo

  if (!is.null(scripts_a_executar)) {
    out <- out[out$codigo %in% scripts_a_executar, , drop = FALSE]
  }

  if (length(scripts_a_pular) > 0) {
    out <- out[!out$codigo %in% scripts_a_pular, , drop = FALSE]
  }

  out[order(out$ordem), , drop = FALSE]
}

scripts_pipeline <- selecionar_scripts_pipeline(catalogo_scripts_pipeline)

if (nrow(scripts_pipeline) == 0) {
  stop("Nenhum script selecionado para execução. Verifique scripts_a_executar e scripts_a_pular.", call. = FALSE)
}

# ============================================================
# 6. Localizar scripts no disco
# ============================================================

localizar_arquivo_script <- function(codigo) {
  candidatos_nome <- arquivos_candidatos_scripts[[codigo]]
  if (is.null(candidatos_nome) || length(candidatos_nome) == 0) return(NA_character_)

  candidatos <- c(
    file.path(pasta_scripts_pipeline, candidatos_nome),
    file.path(getwd(), candidatos_nome),
    file.path(dirname(getwd()), candidatos_nome),
    file.path(pasta_raiz_inicial, "Scripts", "scripts_indicadores_preliminares_rgph4", candidatos_nome)
  )

  candidatos <- unique(normalizar_caminho_local(candidatos))
  encontrados <- candidatos[file.exists(candidatos)]

  if (length(encontrados) > 0) return(encontrados[1])

  # Busca recursiva restrita à pasta Scripts da raiz do projeto, se existir.
  pasta_busca <- file.path(pasta_raiz_inicial, "Scripts")
  if (dir.exists(pasta_busca)) {
    todos <- list.files(pasta_busca, pattern = "[.]R$|[.]r$", full.names = TRUE, recursive = TRUE)
    encontrados_rec <- todos[basename(todos) %in% candidatos_nome]
    if (length(encontrados_rec) > 0) return(normalizar_caminho_local(encontrados_rec[1]))
  }

  NA_character_
}

scripts_pipeline$arquivo_script <- vapply(scripts_pipeline$codigo, localizar_arquivo_script, character(1))
scripts_pipeline$arquivo_encontrado <- !is.na(scripts_pipeline$arquivo_script) & file.exists(scripts_pipeline$arquivo_script)

# ============================================================
# 7. Pastas preliminares de log e saída do pipeline
# ============================================================

pasta_saida_preliminar_45 <- criar_pasta_local(file.path(pasta_raiz_inicial, "output_indicadores_preliminares_rgph4"))
pasta_pipeline_45 <- criar_pasta_local(file.path(pasta_saida_preliminar_45, "pipeline_execucao"))
pasta_logs_pipeline_45 <- criar_pasta_local(file.path(pasta_pipeline_45, "logs_scripts"))
pasta_relatorios_pipeline_45 <- criar_pasta_local(file.path(pasta_saida_preliminar_45, "relatorios"))

id_execucao_pipeline_45 <- if (exists("id_execucao_indicadores", inherits = TRUE)) {
  as.character(get("id_execucao_indicadores", inherits = TRUE))
} else {
  format(Sys.time(), "%Y%m%d_%H%M%S")
}

if (is.na(id_execucao_pipeline_45) || !nzchar(id_execucao_pipeline_45)) {
  id_execucao_pipeline_45 <- format(Sys.time(), "%Y%m%d_%H%M%S")
}

# ============================================================
# 8. Executar scripts
# ============================================================

executar_script_pipeline <- function(item) {
  codigo <- item$codigo[1]
  descricao <- item$descricao[1]
  arquivo <- item$arquivo_script[1]
  obrigatorio <- item$obrigatorio[1]

  inicio <- Sys.time()
  log_script <- file.path(
    pasta_logs_pipeline_45,
    paste0(sprintf("%02s", codigo), "_", gsub("[^A-Za-z0-9]+", "_", descricao), "_", id_execucao_pipeline_45, ".log")
  )

  if (is.na(arquivo) || !file.exists(arquivo)) {
    fim <- Sys.time()
    status <- if (obrigatorio) "ausente_obrigatorio" else "ausente_opcional"
    msg <- paste0("Script não encontrado: ", paste(arquivos_candidatos_scripts[[codigo]], collapse = ", "))
    writeLines(c(
      paste("Código:", codigo),
      paste("Descrição:", descricao),
      paste("Status:", status),
      paste("Mensagem:", msg),
      paste("Início:", format(inicio, "%Y-%m-%d %H:%M:%S")),
      paste("Fim:", format(fim, "%Y-%m-%d %H:%M:%S"))
    ), log_script, useBytes = TRUE)

    return(data.frame(
      codigo = codigo,
      grupo = item$grupo[1],
      descricao = descricao,
      obrigatorio = obrigatorio,
      arquivo_script = NA_character_,
      status = status,
      sucesso = FALSE,
      inicio = format(inicio, "%Y-%m-%d %H:%M:%S"),
      fim = format(fim, "%Y-%m-%d %H:%M:%S"),
      duracao_segundos = as.numeric(difftime(fim, inicio, units = "secs")),
      n_avisos = 0,
      erro = msg,
      log_script = log_script,
      stringsAsFactors = FALSE
    ))
  }

  cat("------------------------------------------------------------\n")
  cat("Executando script", codigo, "-", descricao, "\n")
  cat("Arquivo:", arquivo, "\n")

  avisos <- character(0)
  erro <- NA_character_
  status <- "sucesso"
  sucesso <- TRUE

  tmp_out <- tempfile(fileext = ".txt")
  con <- file(tmp_out, open = "wt", encoding = "UTF-8")
  sink_ativo <- FALSE

  resultado <- tryCatch({
    sink(con, type = "output")
    sink_ativo <- TRUE

    withCallingHandlers(
      {
        source(arquivo, local = ambiente_pipeline, encoding = "UTF-8", echo = FALSE, keep.source = FALSE)
      },
      warning = function(w) {
        avisos <<- c(avisos, conditionMessage(w))
        invokeRestart("muffleWarning")
      }
    )

    TRUE
  }, error = function(e) {
    erro <<- conditionMessage(e)
    FALSE
  }, finally = {
    if (sink_ativo) sink(type = "output")
    close(con)
  })

  if (!isTRUE(resultado)) {
    sucesso <- FALSE
    status <- "erro"
  }

  fim <- Sys.time()
  saida <- if (file.exists(tmp_out)) readLines(tmp_out, warn = FALSE, encoding = "UTF-8") else character(0)

  log_conteudo <- c(
    "============================================================",
    paste("Código:", codigo),
    paste("Descrição:", descricao),
    paste("Arquivo:", normalizar_caminho_local(arquivo)),
    paste("Obrigatório:", obrigatorio),
    paste("Status:", status),
    paste("Sucesso:", sucesso),
    paste("Início:", format(inicio, "%Y-%m-%d %H:%M:%S")),
    paste("Fim:", format(fim, "%Y-%m-%d %H:%M:%S")),
    paste("Duração segundos:", round(as.numeric(difftime(fim, inicio, units = "secs")), 3)),
    "============================================================",
    "",
    "[AVISOS]",
    if (length(avisos) == 0) "Sem avisos capturados." else unique(avisos),
    "",
    "[ERRO]",
    if (is.na(erro)) "Sem erro." else erro,
    "",
    "[SAÍDA DO SCRIPT]",
    if (length(saida) == 0) "Sem saída capturada." else saida
  )

  writeLines(log_conteudo, log_script, useBytes = TRUE)

  if (sucesso) {
    cat("Status: OK\n")
  } else {
    cat("Status: ERRO -", erro, "\n")
  }

  data.frame(
    codigo = codigo,
    grupo = item$grupo[1],
    descricao = descricao,
    obrigatorio = obrigatorio,
    arquivo_script = normalizar_caminho_local(arquivo),
    status = status,
    sucesso = sucesso,
    inicio = format(inicio, "%Y-%m-%d %H:%M:%S"),
    fim = format(fim, "%Y-%m-%d %H:%M:%S"),
    duracao_segundos = as.numeric(difftime(fim, inicio, units = "secs")),
    n_avisos = length(unique(avisos)),
    erro = erro,
    log_script = normalizar_caminho_local(log_script),
    stringsAsFactors = FALSE
  )
}

resultados_execucao_lista <- list()
interromper_pipeline <- FALSE

for (i in seq_len(nrow(scripts_pipeline))) {
  item <- scripts_pipeline[i, ]
  resultado_i <- executar_script_pipeline(item)
  resultados_execucao_lista[[item$codigo[1]]] <- resultado_i

  if (!resultado_i$sucesso[1] && resultado_i$obrigatorio[1] && !continuar_em_caso_de_erro) {
    interromper_pipeline <- TRUE
    cat("\nPipeline interrompido após erro em script obrigatório:", item$codigo[1], "\n")
    break
  }
}

resultados_execucao_pipeline <- dplyr::bind_rows(resultados_execucao_lista)

# ============================================================
# 9. Atualizar pastas após a configuração, se possível
# ============================================================

pasta_raiz_final <- if (exists("pasta_raiz", inherits = TRUE)) {
  normalizar_caminho_local(get("pasta_raiz", inherits = TRUE))
} else {
  pasta_raiz_inicial
}

pasta_saida_indicadores_final <- if (exists("pasta_saida_indicadores", inherits = TRUE)) {
  normalizar_caminho_local(get("pasta_saida_indicadores", inherits = TRUE))
} else if (exists("pastas_indicadores", inherits = TRUE) && "raiz" %in% names(get("pastas_indicadores", inherits = TRUE))) {
  normalizar_caminho_local(get("pastas_indicadores", inherits = TRUE)$raiz)
} else {
  criar_pasta_local(file.path(pasta_raiz_final, "output_indicadores_preliminares_rgph4"))
}

pasta_pipeline_45 <- criar_pasta_local(file.path(pasta_saida_indicadores_final, "pipeline_execucao"))
pasta_logs_pipeline_45_final <- criar_pasta_local(file.path(pasta_pipeline_45, "logs_scripts"))
pasta_relatorios_pipeline_45 <- if (exists("pastas_indicadores", inherits = TRUE) && "relatorios" %in% names(get("pastas_indicadores", inherits = TRUE))) {
  criar_pasta_local(get("pastas_indicadores", inherits = TRUE)$relatorios)
} else {
  criar_pasta_local(file.path(pasta_saida_indicadores_final, "relatorios"))
}

# Se a configuração definiu outra pasta de saída, os logs anteriores permanecem
# na pasta preliminar. O relatório final indicará o caminho de cada log.

# ============================================================
# 10. Verificação de produtos esperados
# ============================================================

localizar_produto_saida <- function(nomes_esperados) {
  if (is.null(nomes_esperados) || length(nomes_esperados) == 0) return(NA_character_)

  todos_rds <- list.files(pasta_saida_indicadores_final, pattern = "[.]rds$", full.names = TRUE, recursive = TRUE)
  if (length(todos_rds) == 0) return(NA_character_)

  encontrados <- todos_rds[basename(todos_rds) %in% nomes_esperados]
  if (length(encontrados) > 0) return(mais_recente(encontrados))

  # Fallback por prefixo removendo _atual.rds
  prefixos <- gsub("_atual[.]rds$", "", nomes_esperados, ignore.case = TRUE)
  candidatos <- character(0)
  for (p in prefixos) {
    candidatos <- c(candidatos, todos_rds[grepl(p, basename(todos_rds), ignore.case = TRUE)])
  }

  if (length(candidatos) == 0) return(NA_character_)
  mais_recente(candidatos)
}

if (verificar_produtos_apos_execucao) {
  diagnostico_produtos_pipeline <- lapply(seq_len(nrow(catalogo_scripts_pipeline)), function(i) {
    codigo <- catalogo_scripts_pipeline$codigo[i]
    nomes_esperados <- produtos_esperados_por_script[[codigo]]
    arquivo <- localizar_produto_saida(nomes_esperados)
    info <- if (!is.na(arquivo) && file.exists(arquivo)) file.info(arquivo) else NULL

    data.frame(
      codigo = codigo,
      descricao = catalogo_scripts_pipeline$descricao[i],
      produto_esperado = ifelse(is.null(nomes_esperados), NA_character_, paste(nomes_esperados, collapse = "; ")),
      produto_encontrado = !is.na(arquivo) && file.exists(arquivo),
      arquivo_produto = ifelse(is.na(arquivo), NA_character_, normalizar_caminho_local(arquivo)),
      tamanho_bytes = if (is.null(info)) NA_real_ else as.numeric(info$size),
      modificado_em = if (is.null(info)) NA_character_ else format(info$mtime, "%Y-%m-%d %H:%M:%S"),
      stringsAsFactors = FALSE
    )
  }) |>
    dplyr::bind_rows()
} else {
  diagnostico_produtos_pipeline <- data.frame()
}

# ============================================================
# 11. Resumos da execução
# ============================================================

fim_pipeline_45 <- Sys.time()
duracao_pipeline_45 <- difftime(fim_pipeline_45, inicio_pipeline_45, units = "secs")

resumo_execucao_pipeline <- data.frame(
  indicador = c(
    "Scripts selecionados",
    "Scripts executados ou avaliados",
    "Scripts com sucesso",
    "Scripts com erro",
    "Scripts ausentes obrigatórios",
    "Scripts ausentes opcionais",
    "Scripts com avisos",
    "Pipeline interrompido",
    "Continuar em caso de erro",
    "Produtos esperados encontrados",
    "Produtos esperados ausentes",
    "Duração total em segundos"
  ),
  valor = c(
    nrow(scripts_pipeline),
    nrow(resultados_execucao_pipeline),
    sum(resultados_execucao_pipeline$sucesso, na.rm = TRUE),
    sum(resultados_execucao_pipeline$status == "erro", na.rm = TRUE),
    sum(resultados_execucao_pipeline$status == "ausente_obrigatorio", na.rm = TRUE),
    sum(resultados_execucao_pipeline$status == "ausente_opcional", na.rm = TRUE),
    sum(resultados_execucao_pipeline$n_avisos > 0, na.rm = TRUE),
    ifelse(interromper_pipeline, 1, 0),
    ifelse(continuar_em_caso_de_erro, 1, 0),
    if (nrow(diagnostico_produtos_pipeline) == 0) NA_real_ else sum(diagnostico_produtos_pipeline$produto_encontrado, na.rm = TRUE),
    if (nrow(diagnostico_produtos_pipeline) == 0) NA_real_ else sum(!diagnostico_produtos_pipeline$produto_encontrado & !is.na(diagnostico_produtos_pipeline$produto_esperado), na.rm = TRUE),
    as.numeric(duracao_pipeline_45)
  ),
  stringsAsFactors = FALSE
)

resumo_por_grupo <- resultados_execucao_pipeline |>
  dplyr::group_by(.data$grupo) |>
  dplyr::summarise(
    scripts = dplyr::n(),
    sucesso = sum(.data$sucesso, na.rm = TRUE),
    erro = sum(.data$status == "erro", na.rm = TRUE),
    ausente = sum(grepl("^ausente", .data$status), na.rm = TRUE),
    duracao_segundos = sum(.data$duracao_segundos, na.rm = TRUE),
    avisos = sum(.data$n_avisos, na.rm = TRUE),
    .groups = "drop"
  )

scripts_com_problema <- resultados_execucao_pipeline |>
  dplyr::filter(!.data$sucesso | .data$n_avisos > 0) |>
  dplyr::arrange(.data$codigo)

# ============================================================
# 12. Salvar produtos do script 45
# ============================================================

produtos_pipeline_45 <- list(
  parametros = list(
    continuar_em_caso_de_erro = continuar_em_caso_de_erro,
    abrir_relatorio_final = abrir_relatorio_final,
    scripts_a_executar = scripts_a_executar,
    scripts_a_pular = scripts_a_pular,
    verificar_produtos_apos_execucao = verificar_produtos_apos_execucao,
    pasta_raiz_inicial = pasta_raiz_inicial,
    pasta_raiz_final = pasta_raiz_final,
    pasta_scripts_pipeline = pasta_scripts_pipeline,
    pasta_saida_indicadores_final = pasta_saida_indicadores_final
  ),
  catalogo_scripts_pipeline = catalogo_scripts_pipeline,
  scripts_pipeline = scripts_pipeline,
  resultados_execucao_pipeline = resultados_execucao_pipeline,
  resumo_execucao_pipeline = resumo_execucao_pipeline,
  resumo_por_grupo = resumo_por_grupo,
  scripts_com_problema = scripts_com_problema,
  diagnostico_produtos_pipeline = diagnostico_produtos_pipeline
)

arquivo_produtos_45_rds <- file.path(pasta_pipeline_45, paste0("produtos_pipeline_indicadores_preliminares_", id_execucao_pipeline_45, ".rds"))
arquivo_produtos_45_atual_rds <- file.path(pasta_pipeline_45, "produtos_pipeline_indicadores_preliminares_atual.rds")

saveRDS(produtos_pipeline_45, arquivo_produtos_45_rds)
saveRDS(produtos_pipeline_45, arquivo_produtos_45_atual_rds)

salvar_csv_local <- function(df, arquivo) {
  criar_pasta_local(dirname(arquivo))
  readr::write_csv(df, arquivo, na = "")
  invisible(arquivo)
}

arquivos_csv_45 <- list(
  resumo_execucao_pipeline = resumo_execucao_pipeline,
  resultados_execucao_pipeline = resultados_execucao_pipeline,
  resumo_por_grupo = resumo_por_grupo,
  scripts_com_problema = scripts_com_problema,
  diagnostico_produtos_pipeline = diagnostico_produtos_pipeline,
  scripts_pipeline = scripts_pipeline
)

arquivos_csv_gerados_45 <- list()
for (nm in names(arquivos_csv_45)) {
  arq <- file.path(pasta_pipeline_45, paste0(nm, "_", id_execucao_pipeline_45, ".csv"))
  salvar_csv_local(arquivos_csv_45[[nm]], arq)
  arquivos_csv_gerados_45[[nm]] <- data.frame(
    produto = nm,
    tipo = "csv",
    arquivo = normalizar_caminho_local(arq),
    linhas = nrow(arquivos_csv_45[[nm]]),
    colunas = ncol(arquivos_csv_45[[nm]]),
    stringsAsFactors = FALSE
  )
}

arquivos_csv_gerados_45 <- dplyr::bind_rows(arquivos_csv_gerados_45)

# ============================================================
# 13. Relatório HTML do pipeline
# ============================================================

criar_tabela_html_local <- function(df, max_linhas = 300) {
  if (is.null(df) || nrow(df) == 0) return("<p><em>Sem registros.</em></p>")
  df <- as.data.frame(df, stringsAsFactors = FALSE)
  if (nrow(df) > max_linhas) df <- utils::head(df, max_linhas)
  cab <- paste0("<th>", esc_html_local(names(df)), "</th>", collapse = "")
  linhas <- apply(df, 1, function(r) paste0("<tr>", paste0("<td>", esc_html_local(r), "</td>", collapse = ""), "</tr>"))
  paste0("<table><thead><tr>", cab, "</tr></thead><tbody>", paste(linhas, collapse = "\n"), "</tbody></table>")
}

status_geral <- if (any(resultados_execucao_pipeline$status == "erro", na.rm = TRUE) || any(resultados_execucao_pipeline$status == "ausente_obrigatorio", na.rm = TRUE)) {
  "Concluído com problemas"
} else if (any(resultados_execucao_pipeline$status == "ausente_opcional", na.rm = TRUE) || any(resultados_execucao_pipeline$n_avisos > 0, na.rm = TRUE)) {
  "Concluído com avisos"
} else {
  "Concluído com sucesso"
}

classe_status <- if (status_geral == "Concluído com sucesso") "ok" else "erro"

arquivos_gerados_html <- dplyr::bind_rows(
  data.frame(produto = "produtos_pipeline_indicadores_preliminares_rds", tipo = "rds", arquivo = normalizar_caminho_local(arquivo_produtos_45_rds), linhas = NA_integer_, colunas = NA_integer_, stringsAsFactors = FALSE),
  arquivos_csv_gerados_45
)

corpo_relatorio_45 <- paste0(
  "<h1>RGPH4 - Execução do pipeline de indicadores preliminares</h1>",
  "<p><strong>Status geral:</strong> <span class='", classe_status, "'>", esc_html_local(status_geral), "</span></p>",
  "<p><strong>ID da execução:</strong> <span class='mono'>", esc_html_local(id_execucao_pipeline_45), "</span></p>",
  "<p><strong>Início:</strong> ", esc_html_local(format(inicio_pipeline_45, "%Y-%m-%d %H:%M:%S")), "</p>",
  "<p><strong>Fim:</strong> ", esc_html_local(format(fim_pipeline_45, "%Y-%m-%d %H:%M:%S")), "</p>",
  "<p><strong>Duração:</strong> ", round(as.numeric(duracao_pipeline_45), 2), " segundos</p>",
  "<p><strong>Pasta de scripts:</strong> <span class='mono'>", esc_html_local(pasta_scripts_pipeline), "</span></p>",
  "<p><strong>Pasta de saída:</strong> <span class='mono'>", esc_html_local(pasta_saida_indicadores_final), "</span></p>",
  "<div class='nota'><strong>Nota:</strong> Este relatório registra a execução operacional do pipeline. Ele não valida o conteúdo metodológico final dos indicadores. Scripts com erro, ausentes ou com avisos devem ser revisados nos logs individuais.</div>",
  "<h2>1. Resumo da execução</h2>", criar_tabela_html_local(resumo_execucao_pipeline),
  "<h2>2. Resultado por grupo</h2>", criar_tabela_html_local(resumo_por_grupo),
  "<h2>3. Resultado por script</h2>", criar_tabela_html_local(resultados_execucao_pipeline),
  "<h2>4. Scripts com erro, ausência ou avisos</h2>", criar_tabela_html_local(scripts_com_problema),
  "<h2>5. Diagnóstico dos produtos esperados</h2>", criar_tabela_html_local(diagnostico_produtos_pipeline),
  "<h2>6. Scripts selecionados e localização</h2>", criar_tabela_html_local(scripts_pipeline),
  "<h2>7. Arquivos gerados pelo script 45</h2>", criar_tabela_html_local(arquivos_gerados_html),
  "<div class='rodape'>Relatório gerado automaticamente pelo script 45_executar_pipeline_indicadores_preliminares.R.</div>"
)

arquivo_relatorio_45 <- file.path(pasta_pipeline_45, paste0("relatorio_pipeline_indicadores_preliminares_", id_execucao_pipeline_45, ".html"))
html_45 <- paste0(
  "<!doctype html><html><head><meta charset='UTF-8'><title>RGPH4 - Pipeline de indicadores preliminares</title>",
  "<style>body{font-family:Arial,sans-serif;margin:24px;}table{border-collapse:collapse;width:100%;font-size:12px;}th,td{border:1px solid #ddd;padding:5px;vertical-align:top;}th{background:#f2f2f2;} .nota{background:#fff8dc;border-left:4px solid #c9a227;padding:10px;margin:12px 0;} .mono{font-family:Consolas,monospace;} .ok{color:#087f23;font-weight:bold;} .erro{color:#b00020;font-weight:bold;} .rodape{font-size:11px;color:#666;margin-top:24px;border-top:1px solid #ddd;padding-top:8px;}</style>",
  "</head><body>", corpo_relatorio_45, "</body></html>"
)
writeLines(html_45, arquivo_relatorio_45, useBytes = TRUE)

arquivo_relatorio_45_relatorios <- file.path(pasta_relatorios_pipeline_45, paste0("relatorio_pipeline_indicadores_preliminares_", id_execucao_pipeline_45, ".html"))
writeLines(html_45, arquivo_relatorio_45_relatorios, useBytes = TRUE)

# Atualizar produtos com caminho do relatório.
produtos_pipeline_45$arquivo_relatorio_45 <- normalizar_caminho_local(arquivo_relatorio_45)
produtos_pipeline_45$arquivo_relatorio_45_relatorios <- normalizar_caminho_local(arquivo_relatorio_45_relatorios)
saveRDS(produtos_pipeline_45, arquivo_produtos_45_rds)
saveRDS(produtos_pipeline_45, arquivo_produtos_45_atual_rds)

if (abrir_relatorio_final && interactive() && file.exists(arquivo_relatorio_45)) {
  utils::browseURL(arquivo_relatorio_45)
}

# ============================================================
# 14. Resumo final no console
# ============================================================

cat("\nPipeline de indicadores preliminares concluído.\n")
cat("Status geral:", status_geral, "\n")
cat("Scripts selecionados:", nrow(scripts_pipeline), "\n")
cat("Scripts com sucesso:", sum(resultados_execucao_pipeline$sucesso, na.rm = TRUE), "\n")
cat("Scripts com erro:", sum(resultados_execucao_pipeline$status == "erro", na.rm = TRUE), "\n")
cat("Scripts ausentes obrigatórios:", sum(resultados_execucao_pipeline$status == "ausente_obrigatorio", na.rm = TRUE), "\n")
cat("Scripts ausentes opcionais:", sum(resultados_execucao_pipeline$status == "ausente_opcional", na.rm = TRUE), "\n")
cat("Produtos esperados encontrados:", ifelse(nrow(diagnostico_produtos_pipeline) == 0, NA, sum(diagnostico_produtos_pipeline$produto_encontrado, na.rm = TRUE)), "\n")
cat("Produtos RDS do pipeline:", normalizar_caminho_local(arquivo_produtos_45_rds), "\n")
cat("Relatório HTML:", normalizar_caminho_local(arquivo_relatorio_45), "\n")
cat("Duração total:", round(as.numeric(duracao_pipeline_45), 2), "segundos\n")
cat("============================================================\n")
