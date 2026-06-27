# ============================================================
# executar_plausibilidade_simples.R
# RGPH4 - Execução simples da etapa de plausibilidade
# ============================================================

setwd("C:/Users/AI-TIC--03/Documents/Guine Buissau/Análise de dados/Scripts/scripts_plausibilidade_rgph4")


source("20_configuracao_plausibilidade.R")

# Executar apenas quando houver mudança no XML, dicionário ou regra metodológica
# source("20b_varredura_regras_xml_individuo.R")
# source("20b_varredura_regras_xml_agregado.R")
# source("20b_varredura_regras_xml_alojamento.R")
# source("20b_varredura_regras_xml_edificio.R")
# source("20b_varredura_regras_xml_emigracao_internacional.R")
# source("20b_varredura_regras_xml_mortalidade.R")
# source("20b_varredura_regras_xml_mortalidade.R")
# source("20c_criar_dicionario_plausibilidade.R")
# source("20b_varredura_regras_xml_listagem_individuos.R")
# source("20d_preparar_regras_codificacao_plausibilidade.R")

# Execução regular da preparação das bases de plausibilidade
source("21_preparar_base_validos_plausibilidade.R")

# Demais scripts da etapa de plausibilidade
source("22_criar_variaveis_derivadas_plausibilidade.R")
source("22b_criar_indicador_idade_presumida.R")
source("23_analisar_nao_declarados_elegiveis.R")
source("24_detectar_atipicos_univariados.R")
source("24b_regras_univariadas_documento.R")
source("25_detectar_combinacoes_estranhas.R")
source("25b_detectar_combinacoes_estranhas_parte2.R")
source("26_analisar_concentracao_alertas_plausibilidade.R")
source("26b_frequencias_simples.R")
source("27_gerar_relatorio_diario_plausibilidade.R")
# source("28_preparar_insumos_dashboard_plausibilidade.R")
# source("29_dashboard_plausibilidade_shiny.R")
                                                                            