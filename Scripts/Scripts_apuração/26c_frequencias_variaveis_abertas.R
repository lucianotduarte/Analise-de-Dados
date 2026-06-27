# ============================================================
# 26c - Frequências de variáveis texto com campos abertos
# RGPH4 - Plausibilidade
# ============================================================
#
# Objetivo:
#   Gerar tabelas de frequência para variáveis abertas/texto.
#
# Saídas:
#   C:/Users/AI-TIC--03/Documents/Guine Buissau/Análise de dados/
#   output_plausibilidade_rgph4/08_frequencias_simples
#
# Produtos:
#   - CSV consolidado
#   - CSV por módulo
#   - HTML por módulo
#   - Índice HTML separado: frequências de variáveis abertas
#
# Observações:
#   - Não usa id_execucao_plausibilidade nos nomes dos arquivos.
#   - Não gera gráficos.
#   - Usa labels de variáveis quando as funções/objetos do script de labels
#     estiverem disponíveis.
# ============================================================

library(htmltools)
library(dplyr)
library(readr)
library(stringr)
library(tibble)

# ------------------------------------------------------------
# 1. Pastas
# ------------------------------------------------------------

pasta_bases <- "C:/Users/AI-TIC--03/Documents/Guine Buissau/Análise de dados/output_validacao_rgph4/bases_validacao"

pasta_saida <- "C:/Users/AI-TIC--03/Documents/Guine Buissau/Análise de dados/output_plausibilidade_rgph4/08_frequencias_simples"

pasta_tabelas <- file.path(pasta_saida, "tabelas")
pasta_html <- file.path(pasta_saida, "html")
pasta_html_abertas <- file.path(pasta_html, "variaveis_abertas")

dir.create(pasta_saida, recursive = TRUE, showWarnings = FALSE)
dir.create(pasta_tabelas, recursive = TRUE, showWarnings = FALSE)
dir.create(pasta_html, recursive = TRUE, showWarnings = FALSE)
dir.create(pasta_html_abertas, recursive = TRUE, showWarnings = FALSE)

# ------------------------------------------------------------
# 2. Labels das variáveis
# ------------------------------------------------------------

arquivo_labels <- "C:/Users/AI-TIC--03/Documents/Guine Buissau/Análise de dados/Scripts/Aplica_labels_nomes_rotulos_nas _variaveis.R"

if (file.exists(arquivo_labels)) {
  source(arquivo_labels)
} else {
  warning("Script de labels não encontrado: ", arquivo_labels)
}

usar_labels_variaveis <- exists("aplicar_rotulos_variaveis") && exists("var_labels_tbl")

# ------------------------------------------------------------
# 3. Leitura das bases
# ------------------------------------------------------------

agregado <- readRDS(file.path(pasta_bases, "agregado_validacao.rds"))
alojamento <- readRDS(file.path(pasta_bases, "alojamento_validacao.rds"))
edificio <- readRDS(file.path(pasta_bases, "edificio_validacao.rds"))
individuo <- readRDS(file.path(pasta_bases, "individuo_validacao.rds"))
emigracao_internacional <- readRDS(file.path(pasta_bases, "agregado_emigracao_validacao.rds"))
mortalidade <- readRDS(file.path(pasta_bases, "agregado_mortalidade_validacao.rds"))

if (usar_labels_variaveis) {
  agregado <- aplicar_rotulos_variaveis(agregado, var_labels_tbl)
  alojamento <- aplicar_rotulos_variaveis(alojamento, var_labels_tbl)
  edificio <- aplicar_rotulos_variaveis(edificio, var_labels_tbl)
  individuo <- aplicar_rotulos_variaveis(individuo, var_labels_tbl)
  emigracao_internacional <- aplicar_rotulos_variaveis(emigracao_internacional, var_labels_tbl)
  mortalidade <- aplicar_rotulos_variaveis(mortalidade, var_labels_tbl)
}

bases <- list(
  agregado = agregado,
  alojamento = alojamento,
  edificio = edificio,
  individuo = individuo,
  emigracao_internacional = emigracao_internacional,
  mortalidade = mortalidade
)

# ------------------------------------------------------------
# 4. Variáveis abertas selecionadas
# ------------------------------------------------------------

variaveis_abertas <- c(
  "EDA002A", "EDA002B",
  "EDA003A", "EDA003B",
  "EDA004A",
  "ALB002A", "ALB003A", "ALB004A", "ALB005A", "ALB008A", "ALB010A", "ALB012A",
  "ALA007",
  "AFC004A", "AFC005A", "AFC006A",
  "EMA005", "EMA006", "EMA008A",
  "IND0060A",
  "IND0101", "IND0114", "IND0115",
  "IND0141",
  "IND0161", "IND0162", "IND0164", "IND0165", "IND0167", "IND0168",
  "IND0171", "IND0181", "IND0191", "IND0201", "IND0211",
  "IND0230", "IND0231", "IND0232", "IND0233", "IND0234", "IND0235", "IND0236", "IND0237", "IND0238",
  "IND0257", "IND0267", "IND0271", "IND0371",
  "IND0400", "IND0410",
  "IND0470", "IND0471", "IND0471A", "IND0472", "IND0473",
  "RE02",
  "INU000", "INU004", "INU009A", "INU010A", "INU010B",
  "INU020", "INU021", "INU022", "INU023", "INU024", "INU025", "INU026", "INU027", "INU027X",
  "INU061", "INU062", "INU063", "INU064"
) |>
  unique() |>
  stringr::str_to_upper()

# ------------------------------------------------------------
# 5. Processamento
# ------------------------------------------------------------

frequencias_gerais <- list()
indice_modulos <- list()
variaveis_nao_encontradas <- list()

for (modulo in names(bases)) {

  message("Processando variáveis abertas do módulo: ", modulo)

  dados <- as_tibble(bases[[modulo]])
  names(dados) <- str_to_upper(names(dados))

  variaveis_existentes <- intersect(variaveis_abertas, names(dados))
  variaveis_ausentes <- setdiff(variaveis_abertas, names(dados))

  variaveis_nao_encontradas[[modulo]] <- tibble(
    modulo = modulo,
    variavel = variaveis_ausentes
  )

  if (length(variaveis_existentes) == 0) {
    next
  }

  frequencias_modulo <- list()
  blocos_html <- c()

  for (var in variaveis_existentes) {

    label_variavel <- attr(dados[[var]], "label")

    if (is.null(label_variavel) || length(label_variavel) == 0 ||
        is.na(label_variavel) || str_squish(as.character(label_variavel)) == "") {
      titulo_variavel <- var
      descricao_variavel <- NA_character_
    } else {
      descricao_variavel <- as.character(label_variavel)
      titulo_variavel <- paste0(var, " - ", descricao_variavel)
    }

    tabela_freq <- dados |>
      transmute(
        modulo = modulo,
        variavel = var,
        descricao_variavel = descricao_variavel,
        valor_original = as.character(.data[[var]])
      ) |>
      mutate(
        valor_original = str_replace_all(valor_original, "&quot;", "\""),
        valor_original = str_replace_all(valor_original, "&#34;", "\""),
        valor_original = str_replace_all(valor_original, "&amp;", "&"),
        valor_original = str_replace_all(valor_original, "&lt;", "<"),
        valor_original = str_replace_all(valor_original, "&gt;", ">"),
        valor_limpo = str_squish(valor_original),
        valor_frequencia = case_when(
          is.na(valor_original) ~ "(NA)",
          valor_limpo == "" ~ "(vazio)",
          TRUE ~ valor_limpo
        )
      ) |>
      count(
        modulo,
        variavel,
        descricao_variavel,
        valor_frequencia,
        name = "frequencia"
      ) |>
      group_by(modulo, variavel, descricao_variavel) |>
      mutate(
        total = sum(frequencia),
        percentual = round(100 * frequencia / total, 2)
      ) |>
      ungroup() |>
      arrange(desc(frequencia), valor_frequencia)

    frequencias_modulo[[var]] <- tabela_freq

    linhas_tabela <- tabela_freq |>
      mutate(
        linha_html = paste0(
          "<tr>",
          "<td>", htmltools::htmlEscape(valor_frequencia), "</td>",
          "<td style='text-align:right;'>", frequencia, "</td>",
          "<td style='text-align:right;'>", percentual, "</td>",
          "</tr>"
        )
      ) |>
      pull(linha_html)

    bloco_html <- paste0(
      "<section class='card'>",
      "<h2>", htmltools::htmlEscape(titulo_variavel), "</h2>",
      "<table>",
      "<thead>",
      "<tr>",
      "<th>Valor informado</th>",
      "<th>Frequência</th>",
      "<th>%</th>",
      "</tr>",
      "</thead>",
      "<tbody>",
      paste(linhas_tabela, collapse = "\n"),
      "</tbody>",
      "</table>",
      "</section>"
    )

    blocos_html <- c(blocos_html, bloco_html)
  }

  frequencias_modulo <- bind_rows(frequencias_modulo)

  arquivo_csv_modulo <- file.path(
    pasta_tabelas,
    paste0("frequencias_variaveis_abertas_", modulo, ".csv")
  )

  write_csv(frequencias_modulo, arquivo_csv_modulo, na = "")

  frequencias_gerais[[modulo]] <- frequencias_modulo

  arquivo_html_modulo <- file.path(
    pasta_html_abertas,
    paste0("frequencias_variaveis_abertas_", modulo, ".html")
  )

  html_modulo <- paste0(
    "<!DOCTYPE html>",
    "<html lang='pt'>",
    "<head>",
    "<meta charset='UTF-8'>",
    "<title>Frequências de variáveis abertas - ", htmltools::htmlEscape(modulo), "</title>",
    "<style>",
    "body { font-family: Arial, sans-serif; margin: 24px; background: #f6f7f9; color: #222; }",
    "h1 { color: #1f3b57; }",
    ".card { background: white; padding: 16px; margin: 16px 0; border-radius: 8px; border: 1px solid #ddd; }",
    "table { border-collapse: collapse; width: 100%; font-size: 12px; }",
    "th, td { border: 1px solid #ddd; padding: 6px; vertical-align: top; }",
    "th { background: #1f3b57; color: white; }",
    "tr:nth-child(even) { background: #f2f4f7; }",
    "</style>",
    "</head>",
    "<body>",
    "<h1>Frequências de variáveis abertas - ", htmltools::htmlEscape(modulo), "</h1>",
    "<p>Variáveis abertas processadas: ", length(variaveis_existentes), "</p>",
    paste(blocos_html, collapse = "\n"),
    "</body>",
    "</html>"
  )

  writeLines(html_modulo, arquivo_html_modulo, useBytes = TRUE)

  indice_modulos[[modulo]] <- tibble(
    modulo = modulo,
    variaveis_processadas = length(variaveis_existentes),
    arquivo_csv = arquivo_csv_modulo,
    arquivo_html = arquivo_html_modulo
  )
}

# ------------------------------------------------------------
# 6. Saídas consolidadas
# ------------------------------------------------------------

frequencias_gerais <- bind_rows(frequencias_gerais)
indice_modulos <- bind_rows(indice_modulos)
variaveis_nao_encontradas <- bind_rows(variaveis_nao_encontradas)

arquivo_frequencias_gerais <- file.path(
  pasta_saida,
  "frequencias_gerais_variaveis_abertas.csv"
)

arquivo_indice_csv <- file.path(
  pasta_saida,
  "indice_frequencias_variaveis_abertas.csv"
)

arquivo_indice_html <- file.path(
  pasta_saida,
  "indice_frequencias_variaveis_abertas.html"
)

arquivo_nao_encontradas <- file.path(
  pasta_saida,
  "variaveis_abertas_nao_encontradas.csv"
)

write_csv(frequencias_gerais, arquivo_frequencias_gerais, na = "")
write_csv(indice_modulos, arquivo_indice_csv, na = "")
write_csv(variaveis_nao_encontradas, arquivo_nao_encontradas, na = "")

# ------------------------------------------------------------
# 7. Índice HTML separado
# ------------------------------------------------------------

linhas_indice <- indice_modulos |>
  mutate(
    linha_html = paste0(
      "<tr>",
      "<td>", htmltools::htmlEscape(modulo), "</td>",
      "<td style='text-align:right;'>", variaveis_processadas, "</td>",
      "<td><a href='html/variaveis_abertas/", basename(arquivo_html), "'>HTML</a></td>",
      "<td><a href='tabelas/", basename(arquivo_csv), "'>CSV</a></td>",
      "</tr>"
    )
  ) |>
  pull(linha_html)

html_indice <- paste0(
  "<!DOCTYPE html>",
  "<html lang='pt'>",
  "<head>",
  "<meta charset='UTF-8'>",
  "<title>Frequências de variáveis abertas</title>",
  "<style>",
  "body { font-family: Arial, sans-serif; margin: 24px; background: #f6f7f9; color: #222; }",
  "h1 { color: #1f3b57; }",
  ".nota { background: #fff3cd; border: 1px solid #ffeeba; padding: 12px; margin: 12px 0; }",
  "table { border-collapse: collapse; width: 100%; font-size: 13px; background: white; }",
  "th, td { border: 1px solid #ddd; padding: 8px; }",
  "th { background: #1f3b57; color: white; }",
  "tr:nth-child(even) { background: #f2f4f7; }",
  "a { color: #1f3b57; }",
  "</style>",
  "</head>",
  "<body>",
  "<h1>Frequências de variáveis abertas</h1>",
  "<div class='nota'>",
  "Este índice contém somente as tabelas de frequência das variáveis texto com campos abertos.",
  "</div>",
  "<p><strong>Pasta de saída:</strong> ", htmltools::htmlEscape(pasta_saida), "</p>",
  "<p><strong>CSV consolidado:</strong> <a href='", basename(arquivo_frequencias_gerais), "'>frequencias_gerais_variaveis_abertas.csv</a></p>",
  "<p><strong>Variáveis não encontradas:</strong> <a href='", basename(arquivo_nao_encontradas), "'>variaveis_abertas_nao_encontradas.csv</a></p>",
  "<table>",
  "<thead>",
  "<tr>",
  "<th>Módulo</th>",
  "<th>Variáveis abertas processadas</th>",
  "<th>HTML</th>",
  "<th>CSV</th>",
  "</tr>",
  "</thead>",
  "<tbody>",
  paste(linhas_indice, collapse = "\n"),
  "</tbody>",
  "</table>",
  "</body>",
  "</html>"
)

writeLines(html_indice, arquivo_indice_html, useBytes = TRUE)

message("------------------------------------------------------------")
message("Frequências de variáveis abertas concluídas.")
message("Índice HTML: ", arquivo_indice_html)
message("CSV consolidado: ", arquivo_frequencias_gerais)
message("Variáveis não encontradas: ", arquivo_nao_encontradas)
message("------------------------------------------------------------")
