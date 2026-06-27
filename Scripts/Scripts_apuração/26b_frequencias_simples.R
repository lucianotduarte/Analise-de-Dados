# ============================================================
# Frequências, gráficos e HTML simples
# Mantém aplicação de labels de variáveis e categorias
# ============================================================
#
# Este script pressupõe que já existem na sessão:
#   - função aplicar_rotulos_variaveis()
#   - função aplicar_rotulos_categorias()
#   - objeto var_labels_tbl
#   - objeto cat_maps
#
# O HTML e os gráficos usam:
#   - label da variável em attr(x, "label")
#   - categorias já rotuladas pela função aplicar_rotulos_categorias()
# ============================================================

library(htmltools)
library(dplyr)
library(readr)
library(stringr)
library(ggplot2)
library(tibble)


source("C:/Users/AI-TIC--03/Documents/Guine Buissau/Análise de dados/Scripts/Aplica_labels_nomes_rotulos_nas _variaveis.R")

# ------------------------------------------------------------
# 1. Pastas
# ------------------------------------------------------------

pasta_bases <- "C:/Users/AI-TIC--03/Documents/Guine Buissau/Análise de dados/output_validacao_rgph4/bases_validacao"

pasta_saida <- "C:/Users/AI-TIC--03/Documents/Guine Buissau/Análise de dados/output_plausibilidade_rgph4/08_frequencias_simples"


pasta_tabelas <- file.path(pasta_saida, "tabelas")
pasta_graficos <- file.path(pasta_saida, "graficos")
pasta_html <- file.path(pasta_saida, "html")

dir.create(pasta_saida, recursive = TRUE, showWarnings = FALSE)
dir.create(pasta_tabelas, recursive = TRUE, showWarnings = FALSE)
dir.create(pasta_graficos, recursive = TRUE, showWarnings = FALSE)
dir.create(pasta_html, recursive = TRUE, showWarnings = FALSE)

# ------------------------------------------------------------
# 2. Conferência das funções e objetos de labels
# ------------------------------------------------------------

if (!exists("aplicar_rotulos_variaveis")) {
  stop("A função aplicar_rotulos_variaveis() não foi encontrada na sessão R.")
}

if (!exists("aplicar_rotulos_categorias")) {
  stop("A função aplicar_rotulos_categorias() não foi encontrada na sessão R.")
}

if (!exists("var_labels_tbl")) {
  stop("O objeto var_labels_tbl não foi encontrado na sessão R.")
}

if (!exists("cat_maps")) {
  stop("O objeto cat_maps não foi encontrado na sessão R.")
}

# ------------------------------------------------------------
# 3. Leitura das bases
# ------------------------------------------------------------

agregado <- readRDS(file.path(pasta_bases, "agregado_validacao.rds"))
alojamento <- readRDS(file.path(pasta_bases, "alojamento_validacao.rds"))
edificio <- readRDS(file.path(pasta_bases, "edificio_validacao.rds"))
individuo <- readRDS(file.path(pasta_bases, "individuo_validacao.rds"))
emigracao_internacional <- readRDS(file.path(pasta_bases, "agregado_emigracao_validacao.rds"))
mortalidade <- readRDS(file.path(pasta_bases, "agregado_mortalidade_validacao.rds"))

# ------------------------------------------------------------
# 4. Aplicação dos labels pelas duas funções existentes
# ------------------------------------------------------------

agregado <- aplicar_rotulos_categorias(agregado, cat_maps)
alojamento <- aplicar_rotulos_categorias(alojamento, cat_maps)
edificio <- aplicar_rotulos_categorias(edificio, cat_maps)
individuo <- aplicar_rotulos_categorias(individuo, cat_maps)
emigracao_internacional <- aplicar_rotulos_categorias(emigracao_internacional, cat_maps)
mortalidade <- aplicar_rotulos_categorias(mortalidade, cat_maps)

agregado <- aplicar_rotulos_variaveis(agregado, var_labels_tbl)
alojamento <- aplicar_rotulos_variaveis(alojamento, var_labels_tbl)
edificio <- aplicar_rotulos_variaveis(edificio, var_labels_tbl)
individuo <- aplicar_rotulos_variaveis(individuo, var_labels_tbl)
emigracao_internacional <- aplicar_rotulos_variaveis(emigracao_internacional, var_labels_tbl)
mortalidade <- aplicar_rotulos_variaveis(mortalidade, var_labels_tbl)


bases <- list(
  agregado = agregado,
  alojamento = alojamento,
  edificio = edificio,
  individuo = individuo,
  emigracao_internacional = emigracao_internacional,
  mortalidade = mortalidade
)

# ------------------------------------------------------------
# 5. Variáveis selecionadas
# ------------------------------------------------------------

variaveis <- c(
  "EDA002", "EDA001", "EDA003", "EDA004", "EDA005",
  "ALA001", "ALA002", "ALA003", "ALA004",
  "ALB002", "ALB003", "ALB004", "ALB005", "ALB008", "ALB009", "ALB010", "ALB012",
  "ALA005", "ALA006",
  "AFA001", "AFA002",
  "AFB001", "AFB002", "AFB003", "AFB004", "AFB005", "AFB006", "AFB007", "AFB008", "AFB009", "AFB010",
  "AFC004", "AFC005", "AFC006",
  "AFD001", "AFD002", "AFD003", "AFD004", "AFD005", "AFD006", "AFD007", "AFD008", "AFD009", "AFD010",
  "AFD011", "AFD012", "AFD013", "AFD014", "AFD015", "AFD016", "AFD017", "AFD018", "AFD019",
  "AFF001", "EMB001", "AFG001", "MOB001", "AFI001",
  "EMA002", "EMA007", "EMA008", "EMA009", "EMA010",
  "MOA001", "MOA002A", "MOA005", "MOA009", "MOC002",
  "IND0030", "IND0060", "IND0080", "IND0090", "IND0100", "IND0117", "IND0120",
  "IND0140", "IND0150", "IND0160", "IND0163", "IND0166", "IND0170",
  "IND0180", "IND0190", "IND0200", "IND0210", "IND0220", "IND0240", "IND0241",
  "IND0242", "IND0250", "IND0251", "IND0252", "IND0260", "IND0261", "IND0262",
  "IND0270", "IND0280", "IND0290", "IND0300", "IND0310", "IND0320", "IND0330",
  "IND0340", "IND0350", "IND0361", "IND0362", "IND0363", "IND0364", "IND0365",
  "IND0366", "IND0367", "IND0368", "IND0369", "IND0370", "IND0380", "IND0381",
  "IND0390", "IND0420", "IND0430", "IND0450", "IND0460", "IND0480",
  "IND0513", "IND0520", "IND0530", "IND0540", "RE01",
  "INU005", "INU008", "INU009", "INU010", "INU030", "INU031", "INU032",
  "INU040", "INU041", "INU042", "INU050", "INU051", "INU052", "INU060"
) %>%
  unique() %>%
  str_to_upper()

# ------------------------------------------------------------
# 6. Processamento
# ------------------------------------------------------------

frequencias_gerais <- list()
indice <- list()
variaveis_nao_encontradas <- list()

for (modulo in names(bases)) {

  message("Processando módulo: ", modulo)

  dados <- as_tibble(bases[[modulo]])
  names(dados) <- str_to_upper(names(dados))

  variaveis_existentes <- intersect(variaveis, names(dados))
  variaveis_ausentes <- setdiff(variaveis, names(dados))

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

    # --------------------------------------------------------
    # Label da variável aplicado por aplicar_rotulos_variaveis()
    # --------------------------------------------------------

    label_variavel <- attr(dados[[var]], "label")

    if (is.null(label_variavel) || is.na(label_variavel) || stringr::str_squish(label_variavel) == "") {
      titulo_variavel <- var
    } else {
      titulo_variavel <- paste0(var, " - ", label_variavel)
    }

    # --------------------------------------------------------
    # Tabela de frequência
    # A categoria já deve vir rotulada por aplicar_rotulos_categorias().
    # Se a variável tiver virado factor, as categorias serão os labels.
    # --------------------------------------------------------

    tabela_freq <- dados %>%
      transmute(
        modulo = modulo,
        variavel = var,
        variavel_label = titulo_variavel,
        categoria = as.character(.data[[var]])
      ) %>%
      mutate(
        categoria = if_else(
          is.na(categoria) | str_squish(categoria) == "",
          "(vazio)",
          categoria
        ),
        categoria_num = suppressWarnings(as.numeric(categoria)),
        ordem_num = if_else(is.na(categoria_num), Inf, categoria_num)
      ) %>%
      count(modulo, variavel, variavel_label, categoria, categoria_num, ordem_num, name = "frequencia") %>%
      group_by(modulo, variavel, variavel_label) %>%
      mutate(
        total = sum(frequencia),
        percentual = round(100 * frequencia / total, 2)
      ) %>%
      ungroup() %>%
      arrange(ordem_num, categoria)

    frequencias_modulo[[var]] <- tabela_freq

    # --------------------------------------------------------
    # Gráfico PNG usando label da variável e categoria rotulada
    # --------------------------------------------------------

    tabela_grafico <- tabela_freq %>%
      arrange(ordem_num, categoria) %>%
      mutate(
        categoria_grafico = factor(categoria, levels = rev(unique(categoria)))
      )

    arquivo_grafico <- file.path(
      pasta_graficos,
      paste0(modulo, "_", var, ".png")
    )

    grafico <- ggplot(
      tabela_grafico,
      aes(x = categoria_grafico, y = frequencia)
    ) +
      geom_col() +
      coord_flip() +
      labs(
        title = titulo_variavel,
        subtitle = paste0("Módulo: ", modulo),
        x = "Categoria",
        y = "Frequência"
      ) +
      theme_minimal()

    ggsave(
      filename = arquivo_grafico,
      plot = grafico,
      width = 10,
      height = max(5, min(14, 0.25 * nrow(tabela_grafico) + 2)),
      dpi = 120
    )

    # --------------------------------------------------------
    # Bloco HTML da variável usando label e categorias rotuladas
    # --------------------------------------------------------

    linhas_tabela <- tabela_freq %>%
      mutate(
        linha_html = paste0(
          "<tr>",
          "<td>", htmltools::htmlEscape(categoria), "</td>",
          "<td style='text-align:right;'>", frequencia, "</td>",
          "<td style='text-align:right;'>", percentual, "</td>",
          "</tr>"
        )
      ) %>%
      pull(linha_html)

    caminho_grafico_relativo <- file.path(
      "..",
      "graficos",
      basename(arquivo_grafico)
    )

    bloco_html <- paste0(
      "<section class='card'>",
      "<h2>", htmltools::htmlEscape(titulo_variavel), "</h2>",
      "<p><img src='", caminho_grafico_relativo, "' style='max-width:100%; border:1px solid #ddd;'></p>",
      "<table>",
      "<thead>",
      "<tr>",
      "<th>Categoria</th>",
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

  # ----------------------------------------------------------
  # CSV por módulo
  # ----------------------------------------------------------

  frequencias_modulo <- bind_rows(frequencias_modulo)

  arquivo_csv_modulo <- file.path(
    pasta_tabelas,
    paste0(modulo, "_frequencias.csv")
  )

  write_csv(frequencias_modulo, arquivo_csv_modulo, na = "")

  frequencias_gerais[[modulo]] <- frequencias_modulo

  # ----------------------------------------------------------
  # HTML por módulo
  # ----------------------------------------------------------

  arquivo_html_modulo <- file.path(
    pasta_html,
    paste0(modulo, "_frequencias.html")
  )

  html_modulo <- paste0(
    "<!DOCTYPE html>",
    "<html lang='pt'>",
    "<head>",
    "<meta charset='UTF-8'>",
    "<title>Frequências - ", htmltools::htmlEscape(modulo), "</title>",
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
    "<h1>Frequências e gráficos - ", htmltools::htmlEscape(modulo), "</h1>",
    "<p>Variáveis processadas: ", length(variaveis_existentes), "</p>",
    paste(blocos_html, collapse = "\n"),
    "</body>",
    "</html>"
  )

  writeLines(html_modulo, arquivo_html_modulo, useBytes = TRUE)

  indice[[modulo]] <- tibble(
    modulo = modulo,
    variaveis_processadas = length(variaveis_existentes),
    arquivo_csv = arquivo_csv_modulo,
    arquivo_html = arquivo_html_modulo
  )
}

# ------------------------------------------------------------
# 7. Saídas consolidadas
# ------------------------------------------------------------

frequencias_gerais <- bind_rows(frequencias_gerais)
indice <- bind_rows(indice)
variaveis_nao_encontradas <- bind_rows(variaveis_nao_encontradas)

arquivo_frequencias_gerais <- file.path(
  pasta_saida,
  "frequencias_gerais_plausibilidade.csv"
)

arquivo_indice_csv <- file.path(
  pasta_saida,
  "indice_frequencias_plausibilidade.csv"
)

arquivo_indice_html <- file.path(
  pasta_saida,
  "indice_frequencias_plausibilidade.html"
)

arquivo_nao_encontradas <- file.path(
  pasta_saida,
  "variaveis_selecionadas_nao_encontradas.csv"
)

write_csv(frequencias_gerais, arquivo_frequencias_gerais, na = "")
write_csv(indice, arquivo_indice_csv, na = "")
write_csv(variaveis_nao_encontradas, arquivo_nao_encontradas, na = "")

# ------------------------------------------------------------
# 8. Índice HTML geral
# ------------------------------------------------------------

linhas_indice <- indice %>%
  mutate(
    linha_html = paste0(
      "<tr>",
      "<td>", htmltools::htmlEscape(modulo), "</td>",
      "<td style='text-align:right;'>", variaveis_processadas, "</td>",
      "<td><a href='html/", basename(arquivo_html), "'>HTML</a></td>",
      "<td><a href='tabelas/", basename(arquivo_csv), "'>CSV</a></td>",
      "</tr>"
    )
  ) %>%
  pull(linha_html)

html_indice <- paste0(
  "<!DOCTYPE html>",
  "<html lang='pt'>",
  "<head>",
  "<meta charset='UTF-8'>",
  "<title>Índice de frequências - Plausibilidade</title>",
  "<style>",
  "body { font-family: Arial, sans-serif; margin: 24px; background: #f6f7f9; color: #222; }",
  "h1 { color: #1f3b57; }",
  "table { border-collapse: collapse; width: 100%; font-size: 13px; }",
  "th, td { border: 1px solid #ddd; padding: 8px; }",
  "th { background: #1f3b57; color: white; }",
  "tr:nth-child(even) { background: #f2f4f7; }",
  "</style>",
  "</head>",
  "<body>",
  "<h1>Índice de frequências e gráficos</h1>",
  "<p><strong>Pasta de saída:</strong> ", htmltools::htmlEscape(pasta_saida), "</p>",
  "<p><strong>CSV consolidado:</strong> <a href='", basename(arquivo_frequencias_gerais), "'>frequencias_gerais_plausibilidade.csv</a></p>",
  "<p><strong>Variáveis não encontradas:</strong> <a href='", basename(arquivo_nao_encontradas), "'>variaveis_selecionadas_nao_encontradas.csv</a></p>",
  "<table>",
  "<thead>",
  "<tr>",
  "<th>Módulo</th>",
  "<th>Variáveis processadas</th>",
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

message("Processamento concluído.")
message("Índice HTML: ", arquivo_indice_html)
message("Saídas gravadas em: ", pasta_saida)
