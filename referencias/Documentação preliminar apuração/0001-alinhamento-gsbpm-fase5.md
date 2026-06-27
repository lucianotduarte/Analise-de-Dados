# RDM 0001: Alinhamento Estratégico com o GSBPM Fase 5 e Mapeamento de Lacunas Metodológicas

**Status:** Aprovado  
**Data:** 27/06/2026  
**Autor:** Equipe Técnica de Tratamento de Dados - RGPH-4  
**Projeto:** Quarto Recenseamento Geral da População e Habitação da Guiné-Bissau  

---

## 1. Contexto Metodológico
O processamento da base de dados do RGPH-4 estima um universo de aproximadamente 2,5 milhões de registros organizados de forma hierárquica (Edifício $\rightarrow$ Alojamento $\rightarrow$ Agregado Familiar $\rightarrow$ Indivíduo). Para mitigar riscos de arbitrariedade no tratamento de inconsistências e garantir a auditabilidade do censo por agências internacionais (UNFPA, Banco Mundial, CEPAL), a proposta inicial de engenharia de dados precisou ser formalmente mapeada segundo as diretrizes do **GSBPM (Generic Statistical Business Process Model)**, focando estritamente na **Fase 5 (Processar)**.

Este documento registra a matriz de correspondência entre o ecossistema computacional planejado (R + MySQL) e os subprocessos do GSBPM, além de expor quatro lacunas críticas observadas no desenho de fluxo original que foram sanadas por esta decisão.

---

## 2. Matriz de Alinhamento: RGPH-4 vs. GSBPM Fase 5

O fluxo de execução in-memory nos 64 GB de RAM do servidor foi estruturado para responder linearmente aos seguintes subprocessos padronizados:

| Subprocesso GSBPM | Etapa Equivalente no RGPH-4 | Operação Computacional (MySQL / R) |
| :--- | :--- | :--- |
| **5.1 Integrar Dados** | Macroetapa I: Validação de Chaves e Topologia | Conexão via R ao banco bruto, unificação das tabelas jerárquicas e checagem de integridade das chaves (ID_EDI, ID_ALJ, ID_AGR, ID_IND). |
| **5.2 Classificar e Codificar** | Macroetapa IV: Processamento de Texto Aberto | Limpeza de strings e conversão automática de variáveis textuais (Ocupação e Atividade Econômica) em códigos estruturados de classificações internacionais. |
| **5.3 Revisar e Validar** | Macroetapa II e III: Crítica Estrutural Básica e Diagnósticos | Execução das matrizes lógicas de inconsistência, cálculo das frequências de erros e geração da tabela de triagem para correção assistida. |
| **5.4 Editar e Imputar** | Macroetapa V e VI: Correções Determinísticas e Imputação Probabilística | Execução automatizada das regras "Se-Então" e processamento fatiado do algoritmo Hot-Deck por lotes espaciais. Gravação na `tabela_movimentos`. |
| **5.5 Derivar Novas Variáveis** | *Lacuna Corrigida* (Ver Seção 3) | Criação de variáveis sintéticas ou agregadas domiciliares baseadas no dado já limpo de todos os indivíduos da família. |
| **5.6 Calcular Pesos** | Resolução de Duplicidades Geográficas | Recalibragem e ajuste dos fatores de ponderação e expansão após eliminação de duplicidades físicas e erros de contiguidade. |
| **5.7 Calcular Agregados** | Macroetapa VII: Indicadores Preliminares | Extração de tabulações macro, médias, razões de sexo e pirâmides etárias para validação de consistência demográfica global. |
| **5.8 Finalizar Ficheiros** | Consolidação Final na Base Tratada | Execução do *Bulk Append* gerando as tabelas limpas definitivas (`clean_*`) e fechamento das transações de escrita do banco. |

---

## 3. Lacunas Críticas Identificadas e Resoluções Técnicas

Durante o forçamento do fluxo do RGPH-4 para dentro do rigor normativo do GSBPM e das recomendações da *Conference of European Statisticians (CES/UNECE)*, foram detectadas 4 falhas de processo ocultas na modelagem inicial:

### Lacuna 1: Omissão do Subprocesso 5.5 (Derivação de Variáveis Pós-Imputação)
* **O Problema:** O fluxo original avançava diretamente da imputação de indivíduos por blocos (5.4) para o cálculo de agregados macro (5.7). Contudo, variáveis complexas do domicílio só guardam consistência matemática se geradas **depois** que todos os membros da família passaram pela limpeza.
* **Resolução:** Inclusão obrigatória de um script de compilação pós-imputação na pasta `scripts/02_tratamento_dados/`. Este script recalcula e injeta na tabela de agregados familiares variáveis derivadas como: *Rendimento Total do Agregado Familiar* (soma dos rendimentos individuais imputados), *Tipo de Núcleo Familiar* (monoparental, estendido, nuclear) e *Condição de Pobreza Domiciliar*.

### Lacuna 2: Ausência do Gate de Qualidade Iterativo (Loop 5.4 $\rightarrow$ 5.3)
* **O Problema:** O algoritmo de Hot-Deck (5.4) escolhe um doador estatisticamente válido com base em variáveis de controle. No entanto, ao injetar esse valor no receptor, o sistema pode criar acidentalmente uma contradição de fluxo secundária invisível (ex: imputar um nível de educação incompatível com a idade real do receptor).
* **Resolução:** Implementação de um **Quality Gate Iterativo**. Após o processamento probabilístico de um lote espacial, o R é forçado a reexecutar o script de validação de consistência interna (5.3) *estritamente* nos registros que sofreram imputação. O lote só é liberado para consolidação se a taxa de inconsistência residual for rigorosamente zero.

### Lacuna 3: Falta de Integração de Paradados Espaciais na Triagem (5.1 e 5.3)
* **O Problema:** Erros operacionais em dispositivos CAPI geram "transbordamentos geográficos" (o inquiridor realiza a entrevista fisicamente no Setor A, mas o GPS do tablet registra coordenadas no limite do Setor B). Se ignorado, o Hot-Deck buscará vizinhos socioeconômicos incorretos baseando-se em clusters espaciais distorcidos.
* **Resolução:** Ficou decidido que a etapa de integração (5.1) e crítica estrutural (5.3) cruzará os limites digitais oficiais dos setores censitários (Shapefiles) com os metadados de geolocalização da coleta (paradados), gerando flags de inconsistência geográfica antes que os lotes do algoritmo SKATER sejam fechados.

### Lacuna 4: Rastreabilidade das Versões de Lógica no Log de Movimentos
* **O Problema:** As regras demográficas sofrem refinamentos constantes pela equipe de demografia ao longo dos testes. Gravar na `tabela_movimentos` do MySQL apenas o valor antigo, o valor novo e a coluna afetada impede que o INE saiba **qual versão do algoritmo** tomou aquela decisão de correção.
* **Resolução:** A estrutura da tabela de logs e movimentos no banco MySQL foi estendida. Passa a ser obrigatório o preenchimento da coluna `id_versao_regra` (ex: `v1.2_critica_educacao`), que armazena a hash do Git ou a identificação do arquivo YAML de regras vigente no momento exato em que o servidor aplicou a modificação *in-place*.

---

## 4. Consequências e Pontos de Atenção para a Engenharia de Código
1.  **Gargalo de Performance:** O loop iterativo do Quality Gate (Revalidar após imputar) aumenta o tempo de processamento. Para mitigar o impacto nos 64 GB de RAM, as revalidações devem operar apenas em vetores fatiados via chaves indexadas do `data.table`.
2.  **Reprodutibilidade:** Nenhuma alteração de dados pode ocorrer de forma livre no console do R. Toda ação de edição de dados (5.4) deve ser disparada por expressões lógicas externas extraídas via parsers de arquivos estruturados (YAML/Rules).