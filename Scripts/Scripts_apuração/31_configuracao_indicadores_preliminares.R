# -*- coding: UTF-8 -*-
# ============================================================
# RGPH4 - Etapa 3: Indicadores derivados preliminares
# Script 31: Configuração dos indicadores preliminares
# Arquivo: 31_configuracao_indicadores_preliminares.R
# ============================================================
# Objetivo:
# - Criar a estrutura operacional da Etapa 3.
# - Definir caminhos, parâmetros, grupos etários, estilo HTML e funções auxiliares.
# - Definir o plano operacional dos scripts conforme o pipeline 45.
# - Criar todas as pastas usadas pelos scripts 32 a 45.
# - Salvar um objeto RDS com a configuração para uso pelos scripts seguintes.
# - Gerar relatório HTML simples da configuração carregada.
#
# Observação metodológica:
# Os indicadores produzidos nesta etapa são preliminares, internos e não oficiais,
# baseados em dados ainda sem edição final e sem imputação definitiva. Devem ser
# usados apenas para controle de qualidade, análise exploratória, sala de veille
# e coordenação técnica.
# ============================================================

options(
  stringsAsFactors = FALSE,
  scipen = 999,
  encoding = "UTF-8",
  warn = 1
)

inicio_script_indicadores <- Sys.time()
data_hora_execucao_indicadores <- format(inicio_script_indicadores, "%Y-%m-%d %H:%M:%S")
id_execucao_indicadores <- format(inicio_script_indicadores, "%Y%m%d_%H%M%S")

cat("============================================================\n")
cat("RGPH4 - Etapa 3: Configuração dos indicadores preliminares\n")
cat("Início:", data_hora_execucao_indicadores, "\n")
cat("ID da execução:", id_execucao_indicadores, "\n")
cat("============================================================\n\n")

# ============================================================
# 1. Funções auxiliares gerais
# ============================================================

normalizar_caminho <- function(path) {
  normalizePath(path, winslash = "/", mustWork = FALSE)
}

montar_caminho <- function(...) {
  normalizar_caminho(file.path(...))
}

criar_pasta <- function(path) {
  path <- normalizar_caminho(path)
  if (!dir.exists(path)) {
    ok <- dir.create(path, recursive = TRUE, showWarnings = FALSE)
    if (!ok && !dir.exists(path)) {
      stop("Não foi possível criar a pasta: ", path, call. = FALSE)
    }
  }
  path
}

existe_arquivo <- function(path) {
  length(path) == 1 && !is.na(path) && nzchar(path) && file.exists(path)
}

existe_pasta <- function(path) {
  length(path) == 1 && !is.na(path) && nzchar(path) && dir.exists(path)
}

valor_vazio <- function(x) {
  is.na(x) | trimws(as.character(x)) == ""
}

remover_acentos <- function(x) {
  x <- as.character(x)
  y <- suppressWarnings(iconv(x, from = "", to = "ASCII//TRANSLIT"))
  y[is.na(y)] <- x[is.na(y)]
  y
}

normalizar_nome <- function(x) {
  x <- as.character(x)
  x <- remover_acentos(x)
  x <- tolower(trimws(x))
  x <- gsub("[[:space:]]+", "_", x)
  x <- gsub("[^a-z0-9_]+", "_", x)
  x <- gsub("_+", "_", x)
  x <- gsub("^_|_$", "", x)
  x
}

normalizar_categoria <- function(x) {
  x <- as.character(x)
  x <- remover_acentos(x)
  x <- toupper(trimws(x))
  x <- gsub("[[:space:]]+", "_", x)
  x <- gsub("[^A-Z0-9_]+", "_", x)
  x <- gsub("_+", "_", x)
  x <- gsub("^_|_$", "", x)
  x[x == "" | is.na(x)] <- NA_character_
  x
}

esc_html <- function(x) {
  x <- as.character(x)
  x[is.na(x)] <- ""
  x <- gsub("&", "&amp;", x, fixed = TRUE)
  x <- gsub("<", "&lt;", x, fixed = TRUE)
  x <- gsub(">", "&gt;", x, fixed = TRUE)
  x <- gsub('"', "&quot;", x, fixed = TRUE)
  x
}

criar_tabela_html <- function(df, max_linhas = 300) {
  if (is.null(df) || nrow(df) == 0) {
    return("<p><em>Sem registros.</em></p>")
  }
  
  df <- as.data.frame(df, stringsAsFactors = FALSE)
  
  if (!is.null(max_linhas) && is.finite(max_linhas) && nrow(df) > max_linhas) {
    df <- utils::head(df, max_linhas)
  }
  
  nomes <- names(df)
  
  cabecalho <- paste0(
    "<tr>",
    paste0("<th>", esc_html(nomes), "</th>", collapse = ""),
    "</tr>"
  )
  
  linhas <- apply(df, 1, function(linha) {
    paste0(
      "<tr>",
      paste0("<td>", esc_html(linha), "</td>", collapse = ""),
      "</tr>"
    )
  })
  
  paste0(
    "<table>",
    cabecalho,
    paste0(linhas, collapse = "\n"),
    "</table>"
  )
}

salvar_csv_seguro <- function(df, arquivo, na = "") {
  criar_pasta(dirname(arquivo))
  arquivo <- normalizar_caminho(arquivo)
  
  if (requireNamespace("readr", quietly = TRUE)) {
    readr::write_csv2(df, arquivo, na = na)
  } else {
    utils::write.csv2(df, arquivo, row.names = FALSE, na = na, fileEncoding = "UTF-8")
  }
  
  invisible(arquivo)
}

salvar_rds_seguro <- function(obj, arquivo) {
  criar_pasta(dirname(arquivo))
  arquivo <- normalizar_caminho(arquivo)
  saveRDS(obj, arquivo)
  invisible(arquivo)
}

salvar_duplo_rds_csv <- function(obj, nome_base, pasta, salvar_csv = TRUE, salvar_rds = TRUE) {
  criar_pasta(pasta)
  saidas <- list()
  
  if (salvar_rds) {
    saidas$rds <- salvar_rds_seguro(obj, file.path(pasta, paste0(nome_base, ".rds")))
  }
  
  if (salvar_csv && is.data.frame(obj)) {
    saidas$csv <- salvar_csv_seguro(obj, file.path(pasta, paste0(nome_base, ".csv")))
  }
  
  invisible(saidas)
}

selecionar_colunas_existentes <- function(df, colunas) {
  colunas[colunas %in% names(df)]
}

coluna_existe <- function(df, coluna) {
  coluna %in% names(df)
}

primeira_coluna_existente <- function(df, candidatas) {
  candidatas <- candidatas[candidatas %in% names(df)]
  if (length(candidatas) == 0) return(NA_character_)
  candidatas[1]
}

coalesce_colunas <- function(df, candidatas, padrao = NA) {
  candidatas <- candidatas[candidatas %in% names(df)]
  if (length(candidatas) == 0) {
    return(rep(padrao, nrow(df)))
  }
  
  x <- df[[candidatas[1]]]
  if (length(candidatas) > 1) {
    for (col in candidatas[-1]) {
      vazio <- is.na(x) | trimws(as.character(x)) == ""
      x[vazio] <- df[[col]][vazio]
    }
  }
  x
}

como_numero <- function(x) {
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

corrigir_inf_nan <- function(df) {
  df[] <- lapply(df, function(x) {
    if (is.numeric(x)) x[is.nan(x) | is.infinite(x)] <- NA_real_
    x
  })
  df
}

padronizar_codigo <- function(x, largura = 2) {
  x <- as.character(x)
  x <- trimws(x)
  x[x == "" | is.na(x)] <- NA_character_
  
  out <- x
  idx <- !is.na(x)
  out[idx] <- paste0(strrep("0", pmax(0, largura - nchar(x[idx]))), x[idx])
  out
}

padronizar_cod_regiao <- function(x) padronizar_codigo(x, largura = 2)
padronizar_cod_setor  <- function(x) padronizar_codigo(x, largura = 2)
padronizar_cod_dr     <- function(x) padronizar_codigo(x, largura = 4)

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
# 2. Detecção robusta da pasta raiz e das pastas de scripts
# ============================================================

detectar_pasta_raiz <- function() {
  arquivo_paths_rgph4 <- file.path(getwd(), "00_paths.R")
  if (!file.exists(arquivo_paths_rgph4)) {
    arquivo_paths_rgph4 <- file.path(dirname(getwd()), "Scripts_apuração", "00_paths.R")
  }
  if (!file.exists(arquivo_paths_rgph4)) {
    arquivo_paths_rgph4 <- "C:/Analise de Dados/Scripts/Scripts_apuração/00_paths.R"
  }
  if (file.exists(arquivo_paths_rgph4)) {
    source(arquivo_paths_rgph4, encoding = "UTF-8")
    if (exists("DIR_RAIZ")) return(normalizar_caminho(DIR_RAIZ))
  }

  wd <- normalizar_caminho(getwd())
  candidato_padrao <- "C:/Users/AI-TIC--03/Documents/Guine Buissau/Análise de dados"
  
  candidatos <- c(candidato_padrao, wd)
  
  atual <- wd
  for (i in seq_len(8)) {
    atual <- dirname(atual)
    candidatos <- c(candidatos, atual)
  }
  
  pos <- regexpr("Análise de dados", wd, fixed = TRUE)
  if (!is.na(pos[1]) && pos[1] > 0) {
    fim <- pos[1] + attr(pos, "match.length") - 1
    candidatos <- c(substr(wd, 1, fim), candidatos)
  }
  
  candidatos <- unique(normalizar_caminho(candidatos))
  
  pontuar_candidato <- function(p) {
    pontos <- 0
    if (dir.exists(p)) pontos <- pontos + 1
    if (dir.exists(file.path(p, "Bases"))) pontos <- pontos + 2
    if (dir.exists(file.path(p, "Bases", "Bases RGPH4"))) pontos <- pontos + 3
    if (dir.exists(file.path(p, "Dicionários"))) pontos <- pontos + 2
    if (dir.exists(file.path(p, "Dicionarios"))) pontos <- pontos + 1
    if (file.exists(file.path(p, "Dicionários", "SAR RGPH.xlsx"))) pontos <- pontos + 6
    if (file.exists(file.path(p, "Dicionarios", "SAR RGPH.xlsx"))) pontos <- pontos + 5
    if (dir.exists(file.path(p, "Scripts"))) pontos <- pontos + 2
    if (dir.exists(file.path(p, "Scripts", "scripts_indicadores_preliminares_rgph4"))) pontos <- pontos + 4
    pontos
  }
  
  pontuacao <- vapply(candidatos, pontuar_candidato, numeric(1))
  candidatos_validos <- candidatos[pontuacao == max(pontuacao) & pontuacao > 0]
  
  if (length(candidatos_validos) > 0) {
    return(candidatos_validos[1])
  }
  
  warning(
    "Não foi possível confirmar automaticamente a pasta raiz do projeto. ",
    "Será usado o caminho padrão informado no projeto: ", candidato_padrao,
    call. = FALSE
  )
  
  normalizar_caminho(candidato_padrao)
}

pasta_raiz <- detectar_pasta_raiz()

candidatos_scripts <- unique(normalizar_caminho(c(
  getwd(),
  file.path(pasta_raiz, "Scripts", "scripts_indicadores_preliminares_rgph4"),
  file.path(pasta_raiz, "scripts_indicadores_preliminares_rgph4"),
  file.path(pasta_raiz, "Scripts", "scripts_validacao_rgph4"),
  file.path(pasta_raiz, "scripts_validacao_rgph4"),
  file.path(pasta_raiz, "Scripts")
)))

pontuar_pasta_scripts <- function(p) {
  pontos <- 0
  if (dir.exists(p)) pontos <- pontos + 1
  if (file.exists(file.path(p, "31_configuracao_indicadores_preliminares.R"))) pontos <- pontos + 8
  if (file.exists(file.path(p, "45_executar_pipeline_indicadores_preliminares.R"))) pontos <- pontos + 8
  if (grepl("scripts_indicadores_preliminares_rgph4", p, ignore.case = TRUE)) pontos <- pontos + 5
  if (grepl("scripts_validacao_rgph4", p, ignore.case = TRUE)) pontos <- pontos + 1
  pontos
}

pontuacao_scripts <- vapply(candidatos_scripts, pontuar_pasta_scripts, numeric(1))
pasta_scripts <- candidatos_scripts[which.max(pontuacao_scripts)]

if (!dir.exists(pasta_scripts)) {
  pasta_scripts <- criar_pasta(file.path(pasta_raiz, "Scripts", "scripts_indicadores_preliminares_rgph4"))
}

# ============================================================
# 3. Caminhos principais do projeto
# ============================================================

pasta_bases <- montar_caminho(pasta_raiz, "Bases", "Bases RGPH4")
pasta_dicionarios <- montar_caminho(pasta_raiz, "Dicionários")
if (!dir.exists(pasta_dicionarios) && dir.exists(file.path(pasta_raiz, "Dicionarios"))) {
  pasta_dicionarios <- montar_caminho(pasta_raiz, "Dicionarios")
}

pasta_saida_validacao <- montar_caminho(pasta_raiz, "output_validacao_rgph4")
pasta_saida_plausibilidade <- montar_caminho(pasta_raiz, "output_plausibilidade_rgph4")
pasta_saida_indicadores <- montar_caminho(pasta_raiz, "output_indicadores_preliminares_rgph4")

if (exists("DIR_BASES_RGPH4")) pasta_bases <- DIR_BASES_RGPH4
if (exists("DIR_DICIONARIOS")) pasta_dicionarios <- DIR_DICIONARIOS
if (exists("DIR_OUTPUT_VALIDACAO")) pasta_saida_validacao <- DIR_OUTPUT_VALIDACAO
if (exists("DIR_OUTPUT_PLAUSIBILIDADE")) pasta_saida_plausibilidade <- DIR_OUTPUT_PLAUSIBILIDADE
if (exists("DIR_OUTPUT_INDICADORES")) pasta_saida_indicadores <- DIR_OUTPUT_INDICADORES

arquivo_dicionario_sar <- montar_caminho(pasta_dicionarios, "SAR RGPH.xlsx")
if (exists("ARQ_DICIONARIO_SAR")) arquivo_dicionario_sar <- ARQ_DICIONARIO_SAR
arquivo_questionario <- montar_caminho(pasta_raiz, "QUESTIONARIO RGPH4.V8 rev ctp.xlsx")

arquivos_referencia <- list(
  questionario_excel = arquivo_questionario,
  dicionario_sar = arquivo_dicionario_sar,
  pdf_edificio = montar_caminho(pasta_raiz, "Edificio.pdf"),
  pdf_alojamento = montar_caminho(pasta_raiz, "Alojamento.pdf"),
  pdf_agregado = montar_caminho(pasta_raiz, "Agregado.pdf"),
  pdf_individuo = montar_caminho(pasta_raiz, "indivíduo.pdf"),
  pdf_emigracao = montar_caminho(pasta_raiz, "Emigração internacional.pdf"),
  pdf_mortalidade = montar_caminho(pasta_raiz, "Mortalidade.pdf"),
  pdf_agregado_uso_interno = montar_caminho(pasta_raiz, "Agregado uso interno noapp de coleta de dados.pdf")
)

# ============================================================
# 4. Estrutura de pastas da Etapa 3 alinhada ao pipeline 45
# ============================================================

pastas_indicadores <- list(
  raiz = pasta_saida_indicadores,
  bases_analiticas = montar_caminho(pasta_saida_indicadores, "bases_analiticas"),
  indicadores_demograficos = montar_caminho(pasta_saida_indicadores, "indicadores_demograficos"),
  indicadores_educacao = montar_caminho(pasta_saida_indicadores, "indicadores_educacao"),
  indicadores_trabalho = montar_caminho(pasta_saida_indicadores, "indicadores_trabalho"),
  indicadores_trabalho_complementares = montar_caminho(pasta_saida_indicadores, "indicadores_trabalho_complementares"),
  indicadores_nupcialidade_fecundidade = montar_caminho(pasta_saida_indicadores, "indicadores_nupcialidade_fecundidade"),
  indicadores_migracao = montar_caminho(pasta_saida_indicadores, "indicadores_migracao"),
  indicadores_mortalidade = montar_caminho(pasta_saida_indicadores, "indicadores_mortalidade"),
  indicadores_emigracao = montar_caminho(pasta_saida_indicadores, "indicadores_emigracao"),
  indicadores_agregado = montar_caminho(pasta_saida_indicadores, "indicadores_agregado"),
  indicadores_alojamento = montar_caminho(pasta_saida_indicadores, "indicadores_alojamento"),
  indicadores_edificio = montar_caminho(pasta_saida_indicadores, "indicadores_edificio"),
  consolidacao_geral = montar_caminho(pasta_saida_indicadores, "consolidacao_geral"),
  consolidacao = montar_caminho(pasta_saida_indicadores, "consolidacao_geral"),
  frequencias_variaveis_primarias = montar_caminho(pasta_saida_indicadores, "frequencias_variaveis_primarias"),
  frequencias_variaveis_derivadas_indicadores = montar_caminho(pasta_saida_indicadores, "frequencias_variaveis_derivadas_indicadores"),
  frequencias_variaveis_derivadas = montar_caminho(pasta_saida_indicadores, "frequencias_variaveis_derivadas_indicadores"),
  graficos = montar_caminho(pasta_saida_indicadores, "graficos"),
  relatorios = montar_caminho(pasta_saida_indicadores, "relatorios"),
  pipeline_execucao = montar_caminho(pasta_saida_indicadores, "pipeline_execucao"),
  execucao_pipeline = montar_caminho(pasta_saida_indicadores, "pipeline_execucao"),
  logs = montar_caminho(pasta_saida_indicadores, "logs"),
  logs_scripts = montar_caminho(pasta_saida_indicadores, "pipeline_execucao", "logs_scripts"),
  dashboard = montar_caminho(pasta_saida_indicadores, "dashboard")
)

# Aliases mantidos para compatibilidade com versões anteriores dos scripts.
pastas_indicadores$indicadores_habitacao <- pastas_indicadores$indicadores_alojamento
pastas_indicadores$indicadores_fecundidade_mortalidade_migracao <- pastas_indicadores$indicadores_nupcialidade_fecundidade

invisible(lapply(unique(unlist(pastas_indicadores, use.names = FALSE)), criar_pasta))

# Objetos auxiliares com nomes explícitos.
pasta_pipeline_execucao <- pastas_indicadores$pipeline_execucao
pasta_execucao_pipeline <- pastas_indicadores$execucao_pipeline
pasta_consolidacao_geral <- pastas_indicadores$consolidacao_geral

# ============================================================
# 5. Parâmetros metodológicos dos indicadores preliminares
# ============================================================

parametros_indicadores <- list(
  etapa = "Etapa 3 - Indicadores derivados preliminares e tabulações exploratórias",
  carater_resultado = "Preliminar, interno, não oficial",
  aviso_metodologico = paste(
    "Indicadores calculados com dados ainda sem edição final e sem imputação definitiva.",
    "Devem ser usados apenas para controle de qualidade, análise exploratória, sala de veille e coordenação técnica."
  ),
  data_referencia_indicadores = as.Date("2026-06-01"),
  data_referencia_idade = as.Date("2026-06-01"),
  confirmar_momento_censitario = TRUE,
  idade_minima_trabalho = 10,
  idade_minima_pia = 15,
  idade_minima_fecundidade = 12,
  idade_maxima_fecundidade = 49,
  idade_limite_criancas = 5,
  idade_limite_idosos_60 = 60,
  idade_limite_idosos_65 = 65,
  gerar_total_pais = TRUE,
  gerar_por_regiao = TRUE,
  gerar_por_setor = TRUE,
  gerar_por_dr = TRUE,
  gerar_por_sexo = TRUE,
  gerar_por_grupo_idade = TRUE,
  gerar_por_urbano_rural = TRUE,
  gerar_csv = TRUE,
  gerar_rds = TRUE,
  gerar_html = TRUE,
  gerar_graficos = TRUE,
  max_linhas_preview_html = 300,
  max_linhas_csv_amostra_dr = 5000,
  continuar_pipeline_em_caso_de_erro = TRUE
)



# ============================================================
# Convenções analíticas para não resposta, não se aplica e valores inválidos
# ============================================================

# Regra geral da Etapa 3:
# - Categóricas: não resposta recebe 9/99/999/9999 conforme o número de dígitos;
#   não se aplica fica em branco/NA; valor inválido fica em branco/NA na variável
#   analítica e é preservado em *_STATUS.
# - Quantitativas: não resposta/não calculado recebe -1; não se aplica fica em
#   branco/NA_real_; valor inválido fica em branco/NA_real_ na variável analítica
#   e é preservado em *_STATUS.

codigos_especiais_analiticos <- list(
  categoricas = list(
    regra_geral = "Variável categórica mantém código válido; não resposta recebe 9/99/999/9999 conforme número de dígitos; não se aplica fica em branco/NA; valor inválido fica em branco/NA na variável analítica e é preservado no STATUS.",
    nao_resposta_um_digito = "9",
    nao_resposta_dois_digitos = "99",
    nao_resposta_tres_digitos = "999",
    nao_resposta_quatro_digitos = "9999",
    nao_se_aplica = NA_character_,
    valor_invalido = NA_character_,
    status_valor_valido = "Valor válido",
    status_nao_resposta = "Não resposta",
    status_nao_se_aplica = "Não se aplica",
    status_valor_invalido = "Valor inválido transformado em branco",
    status_indefinido = "Indefinido"
  ),
  quantitativas = list(
    regra_geral = "Variável quantitativa mantém valor válido; não resposta ou não calculado recebe -1; não se aplica fica em branco/NA_real_; valor inválido fica em branco/NA_real_ na variável analítica e é preservado no STATUS.",
    nao_resposta = -1,
    nao_calculado = -1,
    nao_se_aplica = NA_real_,
    valor_invalido = NA_real_,
    status_valor_valido = "Valor válido",
    status_nao_resposta = "Não resposta / não calculado",
    status_nao_se_aplica = "Não se aplica",
    status_valor_invalido = "Valor inválido transformado em branco",
    status_indefinido = "Indefinido"
  )
)

codigos_especiais_analiticos_df <- data.frame(
  tipo_variavel = c(
    "Categórica", "Categórica", "Categórica", "Categórica", "Categórica", "Categórica", "Categórica",
    "Quantitativa", "Quantitativa", "Quantitativa", "Quantitativa", "Quantitativa"
  ),
  situacao = c(
    "Valor válido",
    "Não resposta - variável de 1 dígito",
    "Não resposta - variável de 2 dígitos",
    "Não resposta - variável de 3 dígitos",
    "Não resposta - variável de 4 dígitos",
    "Não se aplica",
    "Valor inválido",
    "Valor válido",
    "Não resposta / não calculado",
    "Não se aplica",
    "Valor inválido",
    "Indefinido"
  ),
  valor_analitico = c(
    "Mantém código original válido",
    "9",
    "99",
    "999",
    "9999",
    "Branco/NA",
    "Branco/NA",
    "Mantém valor numérico válido",
    "-1",
    "Branco/NA_real_",
    "Branco/NA_real_",
    "Branco/NA_real_"
  ),
  status_preenchimento = c(
    "Valor válido",
    "Não resposta",
    "Não resposta",
    "Não resposta",
    "Não resposta",
    "Não se aplica",
    "Valor inválido transformado em branco",
    "Valor válido",
    "Não resposta / não calculado",
    "Não se aplica",
    "Valor inválido transformado em branco",
    "Indefinido"
  ),
  observacao = c(
    "Usado na variável *_ANALITICA.",
    "Aplicável quando os códigos válidos têm 1 dígito.",
    "Aplicável quando os códigos válidos têm 2 dígitos.",
    "Aplicável quando os códigos válidos têm 3 dígitos.",
    "Aplicável quando os códigos válidos têm 4 dígitos.",
    "Não se aplica deve permanecer sempre em branco/NA.",
    "A variável analítica fica em branco, mas o motivo deve aparecer em *_STATUS.",
    "Usado para médias, medianas, grupos e indicadores numéricos.",
    "Código negativo reservado; deve ser excluído de médias, medianas e grupos válidos.",
    "Não se aplica deve permanecer sempre em branco/NA_real_.",
    "A variável analítica fica em branco/NA_real_, mas o motivo deve aparecer em *_STATUS.",
    "Situação residual; deve ser investigada quando aparecer."
  ),
  stringsAsFactors = FALSE
)

obter_codigo_nao_resposta_categorica <- function(valores_validos, minimo_digitos = 1) {
  valores_validos <- as.character(valores_validos)
  valores_validos <- valores_validos[!is.na(valores_validos) & trimws(valores_validos) != ""]
  
  if (length(valores_validos) == 0) {
    n_digitos <- minimo_digitos
  } else {
    n_digitos <- max(nchar(trimws(valores_validos)), na.rm = TRUE)
    n_digitos <- max(n_digitos, minimo_digitos)
  }
  
  paste(rep("9", n_digitos), collapse = "")
}

classificar_preenchimento_categorico <- function(valor, aplica, valores_validos) {
  valor_chr <- as.character(valor)
  valor_chr <- trimws(valor_chr)
  valor_chr[is.na(valor_chr) | valor_chr == ""] <- NA_character_
  
  valores_validos <- as.character(valores_validos)
  valores_validos <- trimws(valores_validos)
  
  dplyr::case_when(
    !aplica ~ codigos_especiais_analiticos$categoricas$status_nao_se_aplica,
    aplica & is.na(valor_chr) ~ codigos_especiais_analiticos$categoricas$status_nao_resposta,
    aplica & valor_chr %in% valores_validos ~ codigos_especiais_analiticos$categoricas$status_valor_valido,
    aplica & !valor_chr %in% valores_validos ~ codigos_especiais_analiticos$categoricas$status_valor_invalido,
    TRUE ~ codigos_especiais_analiticos$categoricas$status_indefinido
  )
}

criar_variavel_categorica_analitica <- function(valor, aplica, valores_validos) {
  valor_chr <- as.character(valor)
  valor_chr <- trimws(valor_chr)
  valor_chr[is.na(valor_chr) | valor_chr == ""] <- NA_character_
  
  status <- classificar_preenchimento_categorico(
    valor = valor_chr,
    aplica = aplica,
    valores_validos = valores_validos
  )
  
  cod_nao_resposta <- obter_codigo_nao_resposta_categorica(valores_validos)
  
  dplyr::case_when(
    status == codigos_especiais_analiticos$categoricas$status_valor_valido ~ valor_chr,
    status == codigos_especiais_analiticos$categoricas$status_nao_resposta ~ cod_nao_resposta,
    status == codigos_especiais_analiticos$categoricas$status_nao_se_aplica ~ NA_character_,
    status == codigos_especiais_analiticos$categoricas$status_valor_invalido ~ NA_character_,
    TRUE ~ NA_character_
  )
}

classificar_preenchimento_quantitativo <- function(valor, aplica, minimo = -Inf, maximo = Inf) {
  valor_num <- como_numero(valor)
  
  dplyr::case_when(
    !aplica ~ codigos_especiais_analiticos$quantitativas$status_nao_se_aplica,
    aplica & is.na(valor_num) ~ codigos_especiais_analiticos$quantitativas$status_nao_resposta,
    aplica & !is.na(valor_num) & valor_num >= minimo & valor_num <= maximo ~ codigos_especiais_analiticos$quantitativas$status_valor_valido,
    aplica & !is.na(valor_num) & (valor_num < minimo | valor_num > maximo) ~ codigos_especiais_analiticos$quantitativas$status_valor_invalido,
    TRUE ~ codigos_especiais_analiticos$quantitativas$status_indefinido
  )
}

criar_variavel_quantitativa_analitica <- function(valor, aplica, minimo = -Inf, maximo = Inf) {
  valor_num <- como_numero(valor)
  
  status <- classificar_preenchimento_quantitativo(
    valor = valor_num,
    aplica = aplica,
    minimo = minimo,
    maximo = maximo
  )
  
  dplyr::case_when(
    status == codigos_especiais_analiticos$quantitativas$status_valor_valido ~ valor_num,
    status == codigos_especiais_analiticos$quantitativas$status_nao_resposta ~ codigos_especiais_analiticos$quantitativas$nao_resposta,
    status == codigos_especiais_analiticos$quantitativas$status_nao_se_aplica ~ NA_real_,
    status == codigos_especiais_analiticos$quantitativas$status_valor_invalido ~ NA_real_,
    TRUE ~ NA_real_
  )
}


niveis_agregacao_padrao <- c(
  "pais",
  "regiao",
  "setor",
  "dr",
  "sexo",
  "grupo_idade_quinquenal",
  "grupo_idade_decenal",
  "urbano_rural"
)

variaveis_candidatas <- list(
  cod_regiao = c("COD_REGIAO_INDICADOR", "COD_REGIAO_PAD", "COD_REGIAO", "Cod_Regiao", "cod_regiao", "REGIAO", "regiao"),
  cod_setor = c("COD_SETOR_INDICADOR", "COD_SETOR_PAD", "COD_SETOR", "Cod_Setor", "cod_setor", "SETOR", "setor"),
  cod_dr = c("COD_DR_INDICADOR", "COD_DR_PAD", "COD_DR", "Cod_DR", "cod_dr", "DR", "dr"),
  cod_zc = c("COD_ZC", "Cod_ZC", "cod_zc", "ZC", "zona_controle"),
  cod_loc = c("COD_LOC_INDICADOR", "COD_LOC_PAD", "COD_LOC", "LOCALIDADE", "localidade"),
  urbano_rural = c("MEIO_INDICADOR", "MEIO_PAD", "URBANO_RURAL", "MEIO", "meio", "MILIEU", "milieu", "ZONA"),
  agente = c("COD_AGENTE", "cod_agente", "ID_AGENTE", "id_agente", "AGENTE"),
  tablet = c("TABLET", "tablet", "ID_TABLET", "id_tablet", "DEVICEID", "deviceid"),
  versao_app = c("VERSAO_APP", "versao_app", "APP_VERSION", "app_version"),
  versao_xml = c("VERSAO_XML", "versao_xml", "XML_VERSION", "xml_version"),
  id_edificio = c("ID_EDIFICIO_INDICADOR", "EDA000", "id_edificio"),
  id_alojamento = c("ID_ALOJAMENTO_INDICADOR", "ALA000", "id_alojamento"),
  id_agregado = c("ID_AGREGADO_INDICADOR", "AFA000", "id_agregado"),
  id_individuo = c("ID_INDIVIDUO_INDICADOR", "INA000", "IND000", "id_individuo"),
  sexo = c("SEXO_INDICADOR", "SEXO_PAD", "IND003", "SEXO", "sexo"),
  idade = c("IDADE_INDICADOR", "IDADE_INDICADORES", "IDADE_BASE_PAD", "IDADE_CALCULADA", "IDADE_POR_DATA_PLAUSIBILIDADE", "IDADE", "IND0082", "IND0081", "idade"),
  residencia = c("CONDICAO_POPULACAO_INDICADOR", "CONDICAO_RESIDENCIA_INDICADOR", "IND005", "RESIDENCIA", "residencia", "ESTATUTO_RESIDENCIA"),
  presenca_noite = c("IND006", "PRESENCA_NOITE", "presenca_noite")
)

# ============================================================
# 6. Grupos etários padrão
# ============================================================

rotulos_quinquenais <- c(
  paste0(sprintf("%02d", seq(0, 95, by = 5)), "-", sprintf("%02d", seq(4, 99, by = 5))),
  "100+"
)

rotulos_decenais <- c(
  paste0(sprintf("%02d", seq(0, 90, by = 10)), "-", sprintf("%02d", seq(9, 99, by = 10))),
  "100+"
)

grupo_etario_quinquenal <- function(idade) {
  idade <- como_numero(idade)
  cut(
    idade,
    breaks = c(seq(0, 100, by = 5), Inf),
    labels = rotulos_quinquenais,
    right = FALSE,
    include.lowest = TRUE
  )
}

grupo_etario_decenal <- function(idade) {
  idade <- como_numero(idade)
  cut(
    idade,
    breaks = c(seq(0, 100, by = 10), Inf),
    labels = rotulos_decenais,
    right = FALSE,
    include.lowest = TRUE
  )
}

grupo_etario_sintetico <- function(idade) {
  idade <- como_numero(idade)
  cut(
    idade,
    breaks = c(0, 5, 15, 25, 60, 65, Inf),
    labels = c("0-4", "5-14", "15-24", "25-59", "60-64", "65+"),
    right = FALSE,
    include.lowest = TRUE
  )
}

criar_flags_grandes_grupos <- function(idade) {
  idade <- como_numero(idade)
  data.frame(
    flag_0_4 = !is.na(idade) & idade >= 0 & idade <= 4,
    flag_5_14 = !is.na(idade) & idade >= 5 & idade <= 14,
    flag_15_24 = !is.na(idade) & idade >= 15 & idade <= 24,
    flag_15_64 = !is.na(idade) & idade >= 15 & idade <= 64,
    flag_60_mais = !is.na(idade) & idade >= 60,
    flag_65_mais = !is.na(idade) & idade >= 65
  )
}

adicionar_grupos_etarios <- function(df, var_idade = NULL) {
  if (is.null(var_idade)) {
    var_idade <- primeira_coluna_existente(df, variaveis_candidatas$idade)
  }
  
  if (is.na(var_idade) || !var_idade %in% names(df)) {
    warning("Nenhuma variável de idade foi encontrada para criar grupos etários.", call. = FALSE)
    return(df)
  }
  
  idade <- como_numero(df[[var_idade]])
  flags <- criar_flags_grandes_grupos(idade)
  
  df$IDADE_INDICADORES <- idade
  df$GRUPO_IDADE_QUINQUENAL <- grupo_etario_quinquenal(idade)
  df$GRUPO_IDADE_DECENAL <- grupo_etario_decenal(idade)
  df$GRUPO_IDADE_SINTETICO <- grupo_etario_sintetico(idade)
  
  cbind(df, flags)
}

grupos_etarios_df <- data.frame(
  tipo = c(
    rep("quinquenal", length(rotulos_quinquenais)),
    rep("decenal", length(rotulos_decenais)),
    rep("sintetico", 6),
    rep("flag_sobreposta", 6)
  ),
  grupo = c(
    rotulos_quinquenais,
    rotulos_decenais,
    c("0-4", "5-14", "15-24", "25-59", "60-64", "65+"),
    c("0-4", "5-14", "15-24", "15-64", "60+", "65+")
  ),
  stringsAsFactors = FALSE
)

# ============================================================
# 7. Estilo HTML padrão
# ============================================================

estilo_html_indicadores <- paste0(
  "<style>",
  "body{font-family:Arial,Helvetica,sans-serif;margin:28px;color:#222;background:#fff;}",
  "h1{font-size:24px;margin-bottom:6px;color:#17365d;}",
  "h2{font-size:19px;margin-top:28px;color:#17365d;border-bottom:1px solid #ddd;padding-bottom:4px;}",
  "h3{font-size:16px;margin-top:20px;color:#333;}",
  "p{font-size:14px;line-height:1.45;}",
  ".nota{background:#fff8dc;border-left:5px solid #e0a800;padding:12px;margin:14px 0;}",
  ".ok{color:#146c2e;font-weight:bold;}",
  ".falha{color:#a00000;font-weight:bold;}",
  ".erro{color:#a00000;font-weight:bold;}",
  ".mono{font-family:Consolas,Monaco,monospace;font-size:13px;}",
  "table{border-collapse:collapse;width:100%;margin:10px 0 22px 0;font-size:13px;}",
  "th{background:#17365d;color:#fff;text-align:left;padding:7px;border:1px solid #ccc;}",
  "td{padding:6px;border:1px solid #ccc;vertical-align:top;}",
  "tr:nth-child(even){background:#f7f7f7;}",
  ".rodape{font-size:12px;color:#666;margin-top:32px;border-top:1px solid #ddd;padding-top:12px;}",
  "</style>"
)

gerar_html_simples <- function(titulo, corpo_html, arquivo) {
  html <- paste0(
    "<!DOCTYPE html>",
    "<html lang='pt'>",
    "<head><meta charset='UTF-8'>",
    "<title>", esc_html(titulo), "</title>",
    estilo_html_indicadores,
    "</head><body>",
    corpo_html,
    "</body></html>"
  )
  criar_pasta(dirname(arquivo))
  writeLines(html, arquivo, useBytes = TRUE)
  invisible(normalizar_caminho(arquivo))
}

# ============================================================
# 8. Pacotes recomendados
# ============================================================

pacotes_recomendados <- c(
  "dplyr",
  "tidyr",
  "readr",
  "stringr",
  "lubridate",
  "ggplot2",
  "forcats",
  "readxl"
)

status_pacotes <- data.frame(
  pacote = pacotes_recomendados,
  instalado = vapply(pacotes_recomendados, requireNamespace, logical(1), quietly = TRUE),
  stringsAsFactors = FALSE
)

pacotes_ausentes <- status_pacotes$pacote[!status_pacotes$instalado]
if (length(pacotes_ausentes) > 0) {
  warning(
    "Pacotes recomendados não instalados: ", paste(pacotes_ausentes, collapse = ", "),
    ". O script 31 continua, mas alguns scripts seguintes podem precisar deles.",
    call. = FALSE
  )
}

for (pkg in status_pacotes$pacote[status_pacotes$instalado]) {
  suppressPackageStartupMessages(library(pkg, character.only = TRUE))
}

# ============================================================
# 9. Plano operacional da Etapa 3 alinhado ao script 45
# ============================================================

plano_scripts_indicadores <- data.frame(
  ordem_execucao = seq_len(16),
  codigo = c("31", "32", "33", "34", "35", "35b", "36", "36b", "37", "38", "39", "40", "41", "42", "43", "44"),
  script = c(
    "31_configuracao_indicadores_preliminares.R",
    "32_preparar_bases_indicadores_preliminares.R",
    "33_calcular_indicadores_demograficos.R",
    "34_calcular_indicadores_educacao.R",
    "35_calcular_indicadores_trabalho.R",
    "35b_calcular_indicadores_trabalho_complementares.R",
    "36_calcular_indicadores_nupcialidade_fecundidade.R",
    "36b_calcular_indicadores_migracao_interna_imigracao.R",
    "37_calcular_indicadores_mortalidade.R",
    "38_calcular_indicadores_emigracao_internacional.R",
    "39_calcular_indicadores_agregado_familiar.R",
    "40_calcular_indicadores_alojamento.R",
    "41_calcular_indicadores_edificio.R",
    "42_consolidar_indicadores_preliminares.R",
    "43_gerar_frequencias_variaveis_primarias.R",
    "44_gerar_frequencias_variaveis_derivadas_indicadores.R"
  ),
  grupo = c(
    "Configuração", "Bases", rep("Indicadores", 11), "Consolidação", "Frequências", "Frequências"
  ),
  finalidade = c(
    "Configuração geral, caminhos, parâmetros, pastas, HTML e funções auxiliares.",
    "Preparação das bases analíticas para indicadores preliminares.",
    "Cálculo de indicadores demográficos preliminares.",
    "Cálculo de indicadores preliminares de educação.",
    "Cálculo de indicadores preliminares de trabalho, sem variáveis abertas.",
    "Cálculo complementar de variáveis de trabalho e rendimento.",
    "Cálculo de indicadores preliminares de nupcialidade e fecundidade.",
    "Cálculo de indicadores preliminares de migração interna e imigração internacional.",
    "Cálculo de indicadores preliminares de mortalidade no agregado.",
    "Cálculo de indicadores preliminares de emigração internacional.",
    "Cálculo de indicadores preliminares do agregado familiar.",
    "Cálculo de indicadores preliminares de alojamento.",
    "Cálculo de indicadores preliminares de edifício.",
    "Consolidação geral dos produtos dos scripts 33 a 41.",
    "Geração de frequências das variáveis primárias das bases analíticas.",
    "Geração de frequências das variáveis derivadas usadas nos indicadores."
  ),
  obrigatorio_pipeline = c(TRUE, TRUE, TRUE, TRUE, TRUE, FALSE, TRUE, FALSE, TRUE, TRUE, TRUE, TRUE, TRUE, FALSE, FALSE, FALSE),
  interativo = FALSE,
  stringsAsFactors = FALSE
)

arquivos_candidatos_scripts <- list(
  "31" = c("31_configuracao_indicadores_preliminares.R"),
  "32" = c("32_preparar_bases_indicadores_preliminares.R", "32_preparar_bases_analiticas_indicadores.R", "32_preparar_bases_derivadas_indicadores.R"),
  "33" = c("33_calcular_indicadores_demograficos.R", "33_calcular_indicadores_demográficos.R"),
  "34" = c("34_calcular_indicadores_educacao.R", "34_calcular_indicadores_educação.R"),
  "35" = c("35_calcular_indicadores_trabalho.R"),
  "35b" = c("35b_calcular_indicadores_trabalho_complementares.R", "35b_calcular_indicadores_trabalho_rendimento.R", "35b_calcular_indicadores_trabalho_e_rendimento.R", "35b_calcular_indicadores_complementares_trabalho_rendimento.R"),
  "36" = c("36_calcular_indicadores_nupcialidade_fecundidade.R", "36_calcular_indicadores_fecundidade_nupcialidade.R", "36_calcular_indicadores_nupcialidade.R"),
  "36b" = c("36b_calcular_indicadores_migracao_interna_imigracao.R", "36b_calcular_indicadores_migração_interna_imigração.R", "36b_calcular_indicadores_migracao.R"),
  "37" = c("37_calcular_indicadores_mortalidade.R"),
  "38" = c("38_calcular_indicadores_emigracao_internacional.R", "38_calcular_indicadores_emigração_internacional.R", "38_calcular_indicadores_emigracao.R"),
  "39" = c("39_calcular_indicadores_agregado_familiar.R", "39_calcular_indicadores_agregado.R"),
  "40" = c("40_calcular_indicadores_alojamento.R"),
  "41" = c("41_calcular_indicadores_edificio.R", "41_calcular_indicadores_edifício.R"),
  "42" = c("42_consolidar_indicadores_preliminares.R"),
  "43" = c("43_gerar_frequencias_variaveis_primarias.R", "43_gerar_frequências_variáveis_primárias.R"),
  "44" = c("44_gerar_frequencias_variaveis_derivadas_indicadores.R", "44_gerar_frequências_variáveis_derivadas_indicadores.R"),
  "45" = c("45_executar_pipeline_indicadores_preliminares.R")
)

produtos_esperados_por_script <- list(
  "31" = c("configuracao_indicadores_preliminares_atual.rds"),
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
  "44" = c("produtos_frequencias_variaveis_derivadas_indicadores_atual.rds"),
  "45" = c("produtos_pipeline_indicadores_preliminares_atual.rds")
)

localizar_script_no_disco <- function(codigo) {
  candidatos_nome <- arquivos_candidatos_scripts[[codigo]]
  if (is.null(candidatos_nome)) return(NA_character_)
  
  candidatos <- c(
    file.path(pasta_scripts, candidatos_nome),
    file.path(getwd(), candidatos_nome),
    file.path(dirname(getwd()), candidatos_nome),
    file.path(pasta_raiz, "Scripts", "scripts_indicadores_preliminares_rgph4", candidatos_nome)
  )
  
  candidatos <- unique(normalizar_caminho(candidatos))
  encontrados <- candidatos[file.exists(candidatos)]
  if (length(encontrados) > 0) return(encontrados[1])
  
  pasta_busca <- file.path(pasta_raiz, "Scripts")
  if (dir.exists(pasta_busca)) {
    todos <- list.files(pasta_busca, pattern = "[.]R$|[.]r$", full.names = TRUE, recursive = TRUE)
    encontrados_rec <- todos[basename(todos) %in% candidatos_nome]
    if (length(encontrados_rec) > 0) return(normalizar_caminho(encontrados_rec[1]))
  }
  
  NA_character_
}

plano_scripts_indicadores$arquivo_encontrado <- vapply(plano_scripts_indicadores$codigo, localizar_script_no_disco, character(1))
plano_scripts_indicadores$existe <- !is.na(plano_scripts_indicadores$arquivo_encontrado) & file.exists(plano_scripts_indicadores$arquivo_encontrado)

plano_scripts_indicadores_extendido <- rbind(
  plano_scripts_indicadores,
  data.frame(
    ordem_execucao = 17,
    codigo = "45",
    script = "45_executar_pipeline_indicadores_preliminares.R",
    grupo = "Pipeline",
    finalidade = "Executor geral da Etapa 3.",
    obrigatorio_pipeline = FALSE,
    interativo = FALSE,
    arquivo_encontrado = localizar_script_no_disco("45"),
    existe = existe_arquivo(localizar_script_no_disco("45")),
    stringsAsFactors = FALSE
  )
)

produtos_esperados_df <- do.call(rbind, lapply(names(produtos_esperados_por_script), function(cod) {
  data.frame(
    codigo = cod,
    produto_esperado = produtos_esperados_por_script[[cod]],
    stringsAsFactors = FALSE
  )
}))

# ============================================================
# 10. Data frames de configuração e checagem
# ============================================================

checagem_caminhos <- data.frame(
  item = c(
    "Pasta raiz",
    "Pasta de scripts",
    "Pasta das bases",
    "Pasta de dicionários",
    "Arquivo SAR RGPH.xlsx",
    "Arquivo QUESTIONARIO RGPH4.V8 rev ctp.xlsx",
    "Saída da validação",
    "Saída da plausibilidade",
    "Saída da Etapa 3"
  ),
  caminho = c(
    pasta_raiz,
    pasta_scripts,
    pasta_bases,
    pasta_dicionarios,
    arquivo_dicionario_sar,
    arquivo_questionario,
    pasta_saida_validacao,
    pasta_saida_plausibilidade,
    pasta_saida_indicadores
  ),
  existe = c(
    dir.exists(pasta_raiz),
    dir.exists(pasta_scripts),
    dir.exists(pasta_bases),
    dir.exists(pasta_dicionarios),
    file.exists(arquivo_dicionario_sar),
    file.exists(arquivo_questionario),
    dir.exists(pasta_saida_validacao),
    dir.exists(pasta_saida_plausibilidade),
    dir.exists(pasta_saida_indicadores)
  ),
  stringsAsFactors = FALSE
)

checagem_pastas_indicadores <- data.frame(
  pasta = names(pastas_indicadores),
  caminho = unlist(pastas_indicadores, use.names = FALSE),
  existe = vapply(unlist(pastas_indicadores, use.names = FALSE), dir.exists, logical(1)),
  stringsAsFactors = FALSE
)

parametros_df <- data.frame(
  parametro = names(parametros_indicadores),
  valor = vapply(parametros_indicadores, function(x) paste(as.character(x), collapse = "; "), character(1)),
  stringsAsFactors = FALSE
)

# ============================================================
# 11. Objeto de configuração para os scripts seguintes
# ============================================================

config_indicadores <- list(
  id_execucao_indicadores = id_execucao_indicadores,
  data_hora_execucao_indicadores = data_hora_execucao_indicadores,
  inicio_script_indicadores = inicio_script_indicadores,
  pasta_raiz = pasta_raiz,
  pasta_scripts = pasta_scripts,
  pasta_bases = pasta_bases,
  pasta_dicionarios = pasta_dicionarios,
  pasta_saida_validacao = pasta_saida_validacao,
  pasta_saida_plausibilidade = pasta_saida_plausibilidade,
  pasta_saida_indicadores = pasta_saida_indicadores,
  pasta_pipeline_execucao = pasta_pipeline_execucao,
  pastas_indicadores = pastas_indicadores,
  arquivos_referencia = arquivos_referencia,
  arquivo_dicionario_sar = arquivo_dicionario_sar,
  arquivo_questionario = arquivo_questionario,
  parametros_indicadores = parametros_indicadores,
  codigos_especiais_analiticos = codigos_especiais_analiticos,
  codigos_especiais_analiticos_df = codigos_especiais_analiticos_df,
  niveis_agregacao_padrao = niveis_agregacao_padrao,
  variaveis_candidatas = variaveis_candidatas,
  rotulos_quinquenais = rotulos_quinquenais,
  rotulos_decenais = rotulos_decenais,
  grupos_etarios_df = grupos_etarios_df,
  estilo_html_indicadores = estilo_html_indicadores,
  pacotes_recomendados = pacotes_recomendados,
  status_pacotes = status_pacotes,
  plano_scripts_indicadores = plano_scripts_indicadores,
  plano_scripts_indicadores_extendido = plano_scripts_indicadores_extendido,
  arquivos_candidatos_scripts = arquivos_candidatos_scripts,
  produtos_esperados_por_script = produtos_esperados_por_script,
  produtos_esperados_df = produtos_esperados_df,
  checagem_caminhos = checagem_caminhos,
  checagem_pastas_indicadores = checagem_pastas_indicadores
)

arquivo_config_rds <- file.path(
  pastas_indicadores$pipeline_execucao,
  paste0("configuracao_indicadores_preliminares_", id_execucao_indicadores, ".rds")
)

arquivo_config_atual_rds <- file.path(
  pastas_indicadores$pipeline_execucao,
  "configuracao_indicadores_preliminares_atual.rds"
)

salvar_rds_seguro(config_indicadores, arquivo_config_rds)
salvar_rds_seguro(config_indicadores, arquivo_config_atual_rds)

salvar_csv_seguro(
  checagem_caminhos,
  file.path(pastas_indicadores$pipeline_execucao, paste0("checagem_caminhos_indicadores_", id_execucao_indicadores, ".csv"))
)

salvar_csv_seguro(
  checagem_pastas_indicadores,
  file.path(pastas_indicadores$pipeline_execucao, paste0("checagem_pastas_indicadores_", id_execucao_indicadores, ".csv"))
)

salvar_csv_seguro(
  parametros_df,
  file.path(pastas_indicadores$pipeline_execucao, paste0("parametros_indicadores_", id_execucao_indicadores, ".csv"))
)

salvar_csv_seguro(
  codigos_especiais_analiticos_df,
  file.path(
    pastas_indicadores$pipeline_execucao,
    paste0("codigos_especiais_analiticos_", id_execucao_indicadores, ".csv")
  )
)
salvar_csv_seguro(
  grupos_etarios_df,
  file.path(pastas_indicadores$pipeline_execucao, paste0("grupos_etarios_indicadores_", id_execucao_indicadores, ".csv"))
)

salvar_csv_seguro(
  plano_scripts_indicadores_extendido,
  file.path(pastas_indicadores$pipeline_execucao, paste0("plano_scripts_indicadores_", id_execucao_indicadores, ".csv"))
)

salvar_csv_seguro(
  produtos_esperados_df,
  file.path(pastas_indicadores$pipeline_execucao, paste0("produtos_esperados_indicadores_", id_execucao_indicadores, ".csv"))
)

# ============================================================
# 12. Relatório HTML de configuração carregada
# ============================================================

status_texto <- function(x) {
  ifelse(x, "OK", "Não encontrado")
}

checagem_caminhos_html <- checagem_caminhos
checagem_caminhos_html$existe <- status_texto(checagem_caminhos_html$existe)

checagem_pastas_html <- checagem_pastas_indicadores
checagem_pastas_html$existe <- status_texto(checagem_pastas_html$existe)

status_pacotes_html <- status_pacotes
status_pacotes_html$instalado <- status_texto(status_pacotes_html$instalado)

plano_scripts_html <- plano_scripts_indicadores_extendido
plano_scripts_html$existe <- status_texto(plano_scripts_html$existe)

# Segurança: caso o bloco de convenções analíticas ainda não tenha sido criado,
# evita erro na geração do relatório.
if (!exists("codigos_especiais_analiticos_df", inherits = TRUE)) {
  codigos_especiais_analiticos_df <- data.frame(
    tipo_variavel = character(),
    situacao = character(),
    valor_analitico = character(),
    status_preenchimento = character(),
    observacao = character(),
    stringsAsFactors = FALSE
  )
}

corpo_relatorio_config <- paste0(
  "<h1>RGPH4 - Etapa 3: Configuração dos indicadores preliminares</h1>",
  "<p><strong>ID da execução:</strong> <span class='mono'>", esc_html(id_execucao_indicadores), "</span></p>",
  "<p><strong>Data/hora:</strong> ", esc_html(data_hora_execucao_indicadores), "</p>",
  
  "<div class='nota'><strong>Aviso metodológico:</strong> ",
  esc_html(parametros_indicadores$aviso_metodologico),
  "</div>",
  
  "<h2>1. Caminhos principais</h2>",
  criar_tabela_html(checagem_caminhos_html),
  
  "<h2>2. Estrutura de pastas da Etapa 3</h2>",
  criar_tabela_html(checagem_pastas_html, max_linhas = 500),
  
  "<h2>3. Parâmetros gerais</h2>",
  criar_tabela_html(parametros_df, max_linhas = 500),
  
  "<h2>4. Convenções analíticas para não resposta, não se aplica e valores inválidos</h2>",
  criar_tabela_html(codigos_especiais_analiticos_df, max_linhas = 500),
  
  "<h2>5. Grupos etários padrão</h2>",
  criar_tabela_html(grupos_etarios_df, max_linhas = 500),
  
  "<h2>6. Pacotes recomendados</h2>",
  criar_tabela_html(status_pacotes_html),
  
  "<h2>7. Plano dos scripts da Etapa 3 conforme pipeline 45</h2>",
  criar_tabela_html(plano_scripts_html, max_linhas = 500),
  
  "<h2>8. Produtos esperados por script</h2>",
  criar_tabela_html(produtos_esperados_df, max_linhas = 500),
  
  "<h2>9. Arquivos de configuração salvos</h2>",
  criar_tabela_html(data.frame(
    arquivo = c(
      "configuracao_indicadores_preliminares_<id>.rds",
      "configuracao_indicadores_preliminares_atual.rds"
    ),
    caminho = c(
      arquivo_config_rds,
      arquivo_config_atual_rds
    ),
    stringsAsFactors = FALSE
  )),
  
  "<div class='rodape'>Relatório gerado automaticamente pelo script 31_configuracao_indicadores_preliminares.R.</div>"
)

arquivo_relatorio_config <- file.path(
  pastas_indicadores$relatorios,
  paste0("relatorio_configuracao_indicadores_preliminares_", id_execucao_indicadores, ".html")
)

gerar_html_simples(
  titulo = "RGPH4 - Configuração dos indicadores preliminares",
  corpo_html = corpo_relatorio_config,
  arquivo = arquivo_relatorio_config
)

arquivo_relatorio_config_pipeline <- file.path(
  pastas_indicadores$pipeline_execucao,
  paste0("relatorio_configuracao_indicadores_preliminares_", id_execucao_indicadores, ".html")
)

gerar_html_simples(
  titulo = "RGPH4 - Configuração dos indicadores preliminares",
  corpo_html = corpo_relatorio_config,
  arquivo = arquivo_relatorio_config_pipeline
)
# ============================================================
# 13. Objetos expostos para os scripts seguintes
# ============================================================

# Os scripts 32 em diante podem assumir que estes objetos existem após:
# source("31_configuracao_indicadores_preliminares.R")
#
# Principais objetos:
# - id_execucao_indicadores
# - data_hora_execucao_indicadores
# - pasta_raiz
# - pasta_scripts
# - pasta_bases
# - pasta_dicionarios
# - pasta_saida_indicadores
# - pasta_pipeline_execucao
# - pastas_indicadores
# - parametros_indicadores
# - variaveis_candidatas
# - config_indicadores
# - estilo_html_indicadores
# - plano_scripts_indicadores
# - arquivos_candidatos_scripts
# - produtos_esperados_por_script
# - funções auxiliares definidas neste script

fim_script_indicadores <- Sys.time()
duracao_script_indicadores <- difftime(fim_script_indicadores, inicio_script_indicadores, units = "secs")

resumo_configuracao_indicadores <- data.frame(
  id_execucao_indicadores = id_execucao_indicadores,
  inicio = format(inicio_script_indicadores, "%Y-%m-%d %H:%M:%S"),
  fim = format(fim_script_indicadores, "%Y-%m-%d %H:%M:%S"),
  duracao_segundos = as.numeric(duracao_script_indicadores),
  pasta_raiz = pasta_raiz,
  pasta_scripts = pasta_scripts,
  pasta_bases = pasta_bases,
  pasta_saida_indicadores = pasta_saida_indicadores,
  pasta_pipeline_execucao = pasta_pipeline_execucao,
  arquivo_config_rds = arquivo_config_rds,
  relatorio_html = arquivo_relatorio_config,
  stringsAsFactors = FALSE
)

salvar_csv_seguro(
  resumo_configuracao_indicadores,
  file.path(pastas_indicadores$pipeline_execucao, paste0("resumo_configuracao_indicadores_", id_execucao_indicadores, ".csv"))
)

salvar_rds_seguro(
  resumo_configuracao_indicadores,
  file.path(pastas_indicadores$pipeline_execucao, paste0("resumo_configuracao_indicadores_", id_execucao_indicadores, ".rds"))
)

cat("Configuração da Etapa 3 concluída.\n")
cat("Pasta raiz:", pasta_raiz, "\n")
cat("Pasta de scripts:", pasta_scripts, "\n")
cat("Pasta de bases:", pasta_bases, "\n")
cat("Pasta de saída:", pasta_saida_indicadores, "\n")
cat("Pasta do pipeline:", pasta_pipeline_execucao, "\n")
cat("Arquivo de configuração RDS:", arquivo_config_rds, "\n")
cat("Relatório HTML:", arquivo_relatorio_config, "\n")
cat("Duração:", round(as.numeric(duracao_script_indicadores), 2), "segundos\n")
cat("============================================================\n")
