# Memória Técnica: Organização, Versionamento e Governança do Projeto RGPH-4 no R (Versão 2)

Esta memória técnica consolida de forma exaustiva as diretrizes de arquitetura de software, infraestrutura de processamento, controlo de versão e documentação interoperável estabelecidas para o projeto do **Quarto Recenseamento Geral da População e Habitação (RGPH-4)** da Guiné-Bissau. O objetivo deste documento é servir de referência definitiva e "Fonte Única da Verdade" para a configuração, replicação e auditoria do ambiente de desenvolvimento estatístico.

---

## 1. Contexto Metodológico e Infraestrutura

O processamento do **RGPH-4** envolve um volume de aproximadamente **2,5 milhões de registos** unificados a partir de uma estrutura hierárquica (Edifício $\rightarrow$ Alojamento $\rightarrow$ Agregado $\rightarrow$ Indivíduo) recolhida via CAPI (dispositivos móveis). 

### Parâmetros de Hardware Disponíveis
* **Memória RAM do Servidor:** 64 GB.
* **Volume Estimado In-Memory:** A base censitária completa unificada com ~150 variáveis ocupa entre 2 GB e 4 GB de espaço nativo na RAM do R. O hardware possui uma margem de segurança de mais de 15 vezes o volume dos dados, viabilizando o processamento vetorizado paralelo.

### Alinhamento GSBPM (Fase 5 - Processar)
Os scripts desenvolvidos e controlados nesta infraestrutura mapeiam-se diretamente nos subprocessos internacionais do **Generic Statistical Business Process Model**:
* **5.1 Integrar Dados:** Validação de chaves hierárquicas e consistência topológica.
* **5.2 Classificar e Codificar:** Limpeza de texto aberto e codificação internacional.
* **5.3 Revisar e Validar:** Execução das matrizes lógicas de inconsistência (Crítica Estrutural).
* **5.4 Editar e Imputar:** Correções determinísticas ("Se-Então") e imputação probabilística por vizinho mais próximo (*Hot-Deck*).
* **5.5 Derivar Novas Variáveis:** Geração de variáveis agregadas domiciliares pós-limpeza.
* **5.6 Calcular Pesos:** Ajuste e recalibração dos fatores de ponderação.
* **5.7 Calcular Agregados:** Extração de pirâmides etárias, razões de sexo e macroindicadores.
* **5.8 Finalizar Ficheiros de Dados:** Consolidação final e gravação na base tratada definitiva.

---

## 2. Arquitetura do Projeto e Estrutura de Pastas

Para garantir a portabilidade absoluta do código (permitindo que os scripts rodem identicamente no computador local do analista Windows e no servidor de produção Linux), adota-se o padrão de **Projeto Único Raiz (Monorepo)** no RStudio. A ancoragem do projeto é feita pelo arquivo `analise_de_dados.Rproj` localizado estritamente na raiz do diretório.

### Árvore Completa de Diretórios

```text
analise_de_dados/              <- Diretório Raiz do Projeto (Ancoragem)
│
├── analise_de_dados.Rproj     <- Arquivo de Projeto do RStudio (Criado na Raiz)
├── .gitignore                 <- Arquivo de restrição de sincronização do Git
├── README.md                  <- Manual de boas-vindas, setup e metadados do projeto
│
├── regras/                    <- Metadados e regras estruturadas legíveis por máquina
│   ├── 01_chaves_estrutura.yml
│   ├── 02_demografia_basica.rules
│   └── 03_educacao_trabalho.yml
│
├── R/                         <- Funções modulares customizadas (scripts reutilizáveis)
│   ├── funcoes_hotdeck.R
│   ├── funcoes_db_conexao.R
│   └── funcoes_utils.R
│
├── inputs/                    <- Dados de entrada categorizados por maturidade e ciclo
│   ├── 01_brutos/             <- Microdados originais da recolha para validação inicial
│   ├── 02_interim/            <- Lotes geográficos espaciais intermediários (.parquet / .rds)
│   └── 03_finais/             <- Base 100% tratada, limpa e fechada para consumo
│
├── outputs/                   <- Resultados gerados em cada fase da pipeline
│   ├── 01_relatorios_validacao/  <- Diagnósticos estruturais e logs de chaves e duplicados
│   ├── 02_diagnosticos_critica/  <- Frequências de omissão e relatórios de execução Hot-Deck
│   ├── 03_graficos_exploratorios/<- Pirâmides etárias, histogramas e mapas espaciais (LISA)
│   └── 04_tabelas_divulgacao/    <- Quadros de apuramento oficiais prontos para publicação
│
├── referencias/               <- XMLs dos questionários CAPI, dicionários e manuais da CES
│
└── scripts/                   <- Pipeline lógica sequencial e numerada por módulos
    ├── 01_validacao_inicial/  <- Consistência de chaves, verificação de fluxos e duplicidades
    │   ├── 01_checar_chaves.R
    │   └── 02_eliminar_duplicados.R
    │
    ├── 02_tratamento_dados/   <- Aplicação de regras determinísticas e Hot-Deck Espacial
    │   ├── 01_correcoes_deterministicas.R
    │   ├── 02_regionalizacao_skater.R
    │   └── 03_imputacao_probabilistica.R
    │
    ├── 03_analise_exploratoria/<- Análise descritiva pós-tratamento e testes espaciais
    │   ├── 01_distribuicao_idades.R
    │   └── 02_autocorrelacao_moran.R
    │
    └── 04_divulgacao_resultados/<- Geração de tabelas de fecho e relatórios metodológicos
        ├── 01_gerar_tabelas_oficiais.R
        └── 02_renderizar_relatorio_qualidade.R
```

### Regra de Ouro de Portabilidade: Banimento do `setwd()`
É terminantemente proibido o uso de caminhos absolutos atrelados ao utilizador do sistema (ex: `setwd("C:/Users/INEGBP107/Documents...")`). Em substituição, utiliza-se o pacote `here`. O `here` localiza de forma automatizada a raiz do projeto a partir da posição do arquivo `.Rproj`.

```r
library(here)
library(data.table)

# Código 100% portátil entre computadores locais e o servidor Linux
dados_brutos <- fread(here("inputs", "01_brutos", "rgph4_indivíduos_bruto.csv"))
```

---

## 3. Isolamento de Contexto: Projeto vs. Workspace

Para blindar o censo contra falhas invisíveis de processamento e contaminação de variáveis na memória, diferencia-se rigorosamente os conceitos de Ambiente Organizacional e Memória Computacional:

* **Projeto (`.Rproj`):** Contexto físico e estrutural. Controla o diretório de trabalho corrente, caminhos relativos, mapeamento Git e os scripts abertos no ecrã.
* **Workspace (Ambiente Global):** Contexto virtual residente na memória RAM do R. Contém objetos vivos, matrizes de dados, tabelas e funções carregadas na sessão.

### Diretriz de Reprodutibilidade Estatística
O RStudio deve ser configurado nas opções globais (`Tools -> Global Options`) para:
1.  **NUNCA** salvar automaticamente o Workspace para o arquivo `.RData` ao fechar a sessão.
2.  **NUNCA** carregar o arquivo `.RData` automaticamente ao iniciar o projeto.

**Justificativa:** Confiar em resíduos de memória guardados de sessões anteriores mascara erros de scripts mal escritos que dependem de variáveis órfãs criadas manualmente no console. Cada script da pipeline deve ser autossuficiente, iniciando com a memória limpa, executando suas próprias leituras e limpando seus objetos temporários.

---

## 4. Controle de Versão e Governança com o Git

O controlo de versão via Git é obrigatório para registar a evolução histórica da lógica censitária, mitigar riscos de perda de código e viabilizar auditorias internacionais de transparência.

### Instalação no Ambiente Local (Windows)
A instalação automatizada do motor do Git na máquina Windows local é feita diretamente pelo terminal utilizando o gerenciador de pacotes nativo:
```bash
winget install --id Git.Git -e --source winget
```

### Configuração Inicial e Identificação (Executado uma única vez)
```bash
git config --global user.name "Nome do Analista"
git config --global user.email "seu_email@ine.gb"
```

### Ativação no RStudio
Para ativar a interface visual dentro do projeto existente:
1.  Ir ao menu superior: `Tools` > `Project Options...` > `Git/SVN`.
2.  Alterar o campo *Version control system* de *(None)* para **Git**.
3.  Confirmar a inicialização do repositório e aceitar o reinício automático da IDE.
4.  A aba **Git** aparecerá no quadrante superior direito do RStudio para controle visual de *Staging* (`git add`) e *Commits* (`git commit`).

### Gerenciamento de Arquivos Grandes (`.gitignore`)
O Git foi desenhado para monitorar arquivos de texto (códigos e regras). Ele degrada a performance e falha ao rastrear arquivos binários volumosos de dados. O arquivo `.gitignore` na raiz do projeto deve ser configurado para impedir que bases de dados sejam enviadas ao repositório:
```text
.Rproj.user
.RData
.Rhistory
inputs/
outputs/
data/
*.parquet
*.rds
*.csv
*.xlsx
*.sav
```

---

## 5. Documentação de Regras e Interoperabilidade

Arquivos em formato Word (`.docx`) ou Excel (`.xlsx`) falham como documentação técnica final porque ocultam fórmulas, quebram fluxos automatizados e impossibilitam o rastreamento de mudanças linha por linha pelo Git. As regras de consistência demográfica e socioeconômica devem ser escritas em formatos de **Texto Estruturado**.

### Formatos Recomendados e Aplicação

#### A. YAML (Recomendado para Matrizes de Regras Complexas)
Permite mapear metadados em linguagem natural (justificativa demográfica, bloco, gravidade) juntamente com as expressões lógicas exatas que o R (`data.table`) ou o MySQL vão executar. É a melhor escolha para interoperabilidade.

*Exemplo de regra em YAML (`regras/demografia.yml`):*
```yaml
- id: REG_DEM_001
  bloco: "Demografia Básica"
  variaveis: ["idade", "estado_civil"]
  titulo: "Idade mínima para casamento"
  descricao: "Indivíduos com menos de 15 anos devem ser obrigatoriamente Solteiros (Código 1)."
  expressao_r: "idade < 15 & estado_civil != 1"
  expressao_sql: "idade < 15 AND estado_civil <> 1"
  gravidade: "Erro Crítico"
  acao: "Imputação Determinística"
```

#### B. Sintaxe `.rules` (Pacote `validate` do R)
Excelente para validações rápidas diretamente no R. O pacote `validate` lê este arquivo de texto puro e confronta diretamente com a base de dados, gerando relatórios de qualidade automáticos.

*Exemplo de arquivo `regras/validacao.rules`:*
```r
# @id REG_DEM_001
# @label "Idade mínima para casamento"
if (idade < 15) estado_civil == 1

# @id REG_FEC_002
# @label "Fecundidade Masculina"
if (sexo == 1) filhos_nascidos_vivos == 0 | is.na(filhos_nascidos_vivos)
```

#### C. JSON
Altamente recomendado se as regras precisarem ser armazenadas e consultadas nativamente de dentro do banco de dados MySQL via queries lógicas, utilizando tipos de coluna `JSON` e funções como `JSON_EXTRACT()`.

---

## 6. Diretrizes Específicas para Scripts de Tratamento de Dados

Para a subpasta `scripts/02_tratamento_dados/`, os scripts criados no AI Studio devem respeitar rigorosamente os seguintes critérios técnicos estabelecidos na arquitetura:

1.  **Modificações In-Place com `data.table`:** Devido à restrição de eficiência, o uso de cópias ocultas do R base ou do `dplyr` clássico é proibido para as correções massivas. Deve-se usar estritamente a sintaxe `data.table` com o operador `:=` para alterar os valores diretamente no endereço de memória RAM.
2.  **Restrição Combinatória no Hot-Deck (SKATER):** É proibida a execução de algoritmos de distância combinatória de forma global na base de 2,5 milhões de registos. O script deve executar previamente a regionalização dos setores censitários por similaridade socioeconômica e contiguidade geográfica baseando-se no algoritmo **SKATER** (*Assunção et al., 2006*), criando lotes geográficos controlados.
3.  **Escala dos Lotes Geográficos:** Os lotes gerados pelo SKATER para o pool de doadores do Hot-Deck devem respeitar os seguintes limites de parada:
    * **Piso Mínimo:** 10.000 a 20.000 indivíduos por lote (garante massa crítica de doadores e evita exaustão estatística).
    * **Teto Máximo:** 150.000 indivíduos por lote (otimiza a velocidade do processamento vetorizado dentro dos 64 GB de RAM).
