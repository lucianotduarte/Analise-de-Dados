# Memória Técnica para o Codex GPT
## Tratamento de Dados, Regras de Preenchimento e Estrutura Hierárquica – RGPH4

Documento de referência para orientar a geração de scripts no Codex GPT.

---

### 1. Objetivo geral
O objetivo do tratamento de dados é aplicar regras de preenchimento, validade, consistência, fluxo/salto, plausibilidade e integridade estrutural sobre as bases brutas do RGPH4.

As regras devem ser aplicadas sem apagar, substituir ou corrigir automaticamente os valores originais. A finalidade é identificar e registrar todas as falhas ou casos suspeitos.

A saída esperada deve conter:
1. **Base original marcada**:
   - Todas as variáveis originais
   - `REGRAS_FALHADAS`
   - `MENSAGENS_FALHA`
   - `ACOES_RECOMENDADAS`
   - `CRITICIDADES`
2. **Tabela longa de falhas**:
   - Uma linha por falha encontrada
   - `ID_REGISTRO`
   - `ID_REGRA`
   - `TABELA`
   - `VARIAVEL_TECNICA`
   - `QUESTION`
   - `MENSAGEM_FALHA`
   - `ACAO_RECOMENDADA`
   - `CRITICIDADE`

Quando mais de uma regra falhar no mesmo registro, as colunas de marcação devem concatenar os textos com o separador: `|`

---

### 2. Universo geral de aplicação das regras
Todas as tabelas possuem a coluna `STATUS`. A primeira etapa do tratamento deve aplicar as regras apenas para **STATUS = 1**.

| STATUS | Interpretação | Tratamento nesta etapa |
| :---: | :--- | :--- |
| **0** | Não iniciado | Não aplicar regras gerais de completude nesta etapa |
| **1** | Completo/finalizado | Aplicar regras de preenchimento, validade, consistência e plausibilidade |
| **2** | Incompleto | Tratar posteriormente |
| **3** | Incompleto | Tratar posteriormente |
| **4** | Questionário de indivíduo somente com lista de indivíduos completa | Tratar posteriormente |

* **Filtro geral inicial:** `STATUS = 1`

---

### 3. Estrutura hierárquica das tabelas
A estrutura hierárquica principal do RGPH4 é definida por:
```text
edificio ──> alojamento ──> agregado ──> individuo
```

Módulos relacionados ao agregado: `agregado_emigracao` e `agregado_mortalidade`. Outras tabelas auxiliares ou operacionais podem existir, como `estrutura`, `indicadores`, `utilizacao` e `cartografia`.

> ⚠️ **Atenção:** A chave `ID_PONTO` não deve ser usada como chave universal entre todos os níveis, porque identifica apenas o ponto/edifício, e não distingue corretamente o alojamento, o agregado e o indivíduo dentro do mesmo ponto. O join deve respeitar a hierarquia real.

---

### 4. Estrutura dos identificadores
A estrutura de identificação é estritamente hierárquica. O campo `ED_COD_GEO_FIXO` é equivalente ao `ID_PONTO` e ao identificador do edifício.

#### Exemplos de Valores de Identificadores:
* **ID_PONTO / edifício:** `1051036100700209274`
* **ID de alojamento:** `0731072101801224567003`
* **ID de agregado:** `011100910030040238000101`
* **ID de indivíduo:** `10510361007002092740010105`

No ID do indivíduo estão embutidas as identificações dos níveis superiores. Para o exemplo do indivíduo (`10510361007002092740010105`), a decomposição lógica é:

| Trecho do ID | Significado | Regra de extração |
| :--- | :--- | :--- |
| **posições 1 a 19** | ID do edifício / ID_PONTO | `substr(ID, 1, 19)` |
| **posições 1 a 22** | ID do alojamento | `substr(ID, 1, 22)` |
| **posições 1 a 24** | ID do agregado | `substr(ID, 1, 24)` |
| **posições 25 a 26** | Número do indivíduo dentro do agregado | `substr(ID, 25, 26)` |
| **ID completo** | ID do indivíduo | `ID` |

> 📌 **Nota:** Todos os identificadores devem ser tratados como **texto**, nunca como numérico, de forma a preservar os zeros à esquerda.

---

### 5. Chaves existentes em cada tabela

| Tabela | Chaves existentes | Interpretação / Ação |
| :--- | :--- | :--- |
| **edificio** | `id`; `id_ponto` | `ID_EDIFICIO = id_ponto` ou `id`, conforme estrutura concreta da tabela. |
| **alojamento** | `id`; `id_ponto` | `ID_ALOJAMENTO = id`; `ID_EDIFICIO = id_ponto`. |
| **agregado** | `id`; `id_ponto`; `id_alojamento` | `ID_AGREGADO = id`; `ID_ALOJAMENTO = id_alojamento`; `ID_EDIFICIO = id_ponto`. |
| **individuo** | `id`; `id_ponto` | Criar chaves derivadas para processamento estruturado: `ID_EDIFICIO_DERIVADO`, `ID_ALOJAMENTO_DERIVADO`, `ID_AGREGADO_DERIVADO`, `ID_INDIVIDUO_DERIVADO`. |

---

### 6. Join hierárquico correto

#### 6.1 Indivíduos em alojamentos particulares
Para indivíduos em alojamentos particulares, a flag é **INACOL = 0**. O caminho correto para o relacionamento relacional é:
```text
individuo ──> agregado ──> alojamento ──> edificio
```
**Condições de ligação:**
```sql
substr(individuo.id, 1, 24) = agregado.id
agregado.id_alojamento = alojamento.id
alojamento.id_ponto = edificio.id_ponto
```

#### 6.2 Indivíduos em alojamentos coletivos
Para indivíduos em alojamentos coletivos, a flag é **INACOL = 1**. O caminho correto **não passa** pela tabela de agregados. A lógica de relacionamento direto é:
```text
individuo ──> alojamento ──> edificio
```
**Condições de ligação:**
```sql
substr(individuo.id, 1, 22) = alojamento.id
alojamento.id_ponto = edificio.id_ponto
```
*Isto é fundamental porque indivíduos em alojamentos coletivos usam as variáveis com prefixo `INU...` e não devem depender da existência de um registro de agregado.*

---

### 7. Separação entre indivíduo particular e coletivo

| Universo | Condição | Prefixo de variáveis | Regra geral de filtragem |
| :--- | :---: | :---: | :--- |
| **Indivíduo em alojamento particular** | `INACOL = 0` | `IND` | Aplicar regras IND quando `STATUS = 1 AND INACOL = 0` |
| **Indivíduo em alojamento coletivo** | `INACOL = 1` | `INU` | Aplicar regras INU quando `STATUS = 1 AND INACOL = 1` |

---

### 8. Estrutura do catálogo de regras
A planilha de regras validada possui as seguintes colunas principais estruturais:
* `ID_REGRA`
* `MODULO`
* `TABELA`
* `VARIAVEL_TECNICA`
* `QUESTION`
* `DESCRICAO`
* `TIPO_REGRA`
* `DEPENDENCIA_PREENCHIMENTO_VERIFICACAO`
* `VARIAVEIS_PRECEDENTES`
* `EXPRESSAO_LOGICA_FALHA_CASO_SUSPEITO`
* `EXPRESSAO_LOGICA_LITERAL`
* `MENSAGEM_CAMPO_SUPERVISAO`
* `ACAO_RECOMENDADA`
* `CRITICIDADE`

> 🎯 **Diretriz de Execução:** A coluna principal para aplicação automática é **EXPRESSAO_LOGICA_FALHA_CASO_SUSPEITO**. A mensagem operacional deve vir da coluna `MENSAGEM_CAMPO_SUPERVISAO`; a ação deve vir de `ACAO_RECOMENDADA`; e a criticidade deve vir de `CRITICIDADE`.

---

### 9. Padrão de identificação das regras
O padrão validado para o campo `ID_REGRA` é `AAA99999`, em que `AAA` representa o prefixo alfabético do módulo e `99999` é um sequencial numérico de cinco dígitos.

| Prefixo | Módulo correspondente |
| :---: | :--- |
| **EDI** | Edifício |
| **ALO** | Alojamento |
| **AGR** | Agregado |
| **IND** | Indivíduo em alojamento particular |
| **INU** | Indivíduo em alojamento coletivo |
| **EMI** | Emigração |
| **MOR** | Mortalidade |
| **UTI** | Utilização / paradata |
| **EST** | Estrutura / cartografia |
| **TRV** | Regra transversal entre tabelas |

---

### 10. Tipos de regra
As regras de crítica do censo dividem-se nas seguintes categorias formais:
1. Estrutural / chave de identificação
2. Completude obrigatória
3. Completude obrigatória condicional
4. Valor inválido
5. Preenchimento fora do universo
6. Consistência entre variáveis
7. Combinação suspeita / plausibilidade
8. Alerta operacional / verificação de terreno
9. Integridade relacional entre tabelas

---

### 11. Regra estrutural / chave de identificação
Verificam a ausência ou inconsistência dos identificadores técnicos indispensáveis.
* **Expressão lógica de falha de exemplo:**
```sql
STATUS = 1 AND (ID IS NULL OR TRIM(CAST(ID AS CHAR)) = '')
```

| Campo de metadado | Valor recomendado |
| :--- | :--- |
| **Tipo** | Estrutural / chave de identificação |
| **Ação** | Corrigir em gabinete / suporte técnico |
| **Criticidade** | 5 |
| **Mensagem** | Identificador técnico do registro em branco. Encaminhar para verificação de base/sincronização. |

---

### 12. Regras de completude obrigatória
Uma variável de preenchimento obrigatório universal deve estar preenchida para todos os registros do universo ativo do módulo.
* **Exemplo para sexo em indivíduo particular (`IND0030` / `IN-03` / Sexo):**
```sql
STATUS = 1 AND INACOL = 0 AND (IND0030 IS NULL OR TRIM(CAST(IND0030 AS CHAR)) = '')
```
* **Metadados de Saída:**
  - **Mensagem:** `IN-03 (Sexo) não preenchido.`
  - **Ação:** `Corrigir`
  - **Criticidade:** `5`

---

### 13. Regras de completude obrigatória condicional
Uma variável de preenchimento obrigatório condicional só deve ser exigida quando a condição lógica de entrada do fluxo (salto) for avaliada como verdadeira.
* **Exemplo para `IND0163`, aplicável estritamente a visitantes:**
```sql
STATUS = 1 
AND INACOL = 0 
AND TRIM(CAST(IND0040 AS CHAR)) = '2' 
AND TRIM(CAST(IND0050 AS CHAR)) = '1' 
AND (IND0163 IS NULL OR TRIM(CAST(IND0163 AS CHAR)) = '')
```
* **Interpretação:** A variável `IND0163` deve estar obrigatoriamente preenchida quando o indivíduo for um visitante de acordo com o cruzamento condicional `IND0040 = '2'` (Não-residente) e `IND0050 = '1'` (Presente).

---

### 14. Variáveis principais de salto no módulo indivíduo
As variáveis estruturais que comandam as rotas de pulos do questionário são:
* `STATUS`
* `INACOL`
* `IND0030` (Sexo)
* `IND0040` (Condição de residência)
* `IND0050` (Condição de presença/visitante)
* `IDADE_INDIVIDUO_EM_ANOS`
* `IND0350` até `IND0370`, `IND0380`, `IND0390` (Atividade Econômica)
* `IND0480`, `IND0490`, `IND0511`, `IND0512` (Fecundidade)

---

### 15. Regras de visitantes
As variáveis `IND0163`, `IND0164` e `IND0165` são de aplicação exclusiva para a população flutuante de visitantes.
* **Condição de ativação do universo:**
```sql
STATUS = 1 AND INACOL = 0 AND TRIM(CAST(IND0040 AS CHAR)) = '2' AND TRIM(CAST(IND0050 AS CHAR)) = '1'
```
Quando esta condição for verdadeira, as respectivas variáveis não podem estar em branco ou nulas.

---

### 16. Regras de atividade econômica
A variável `IND0350` corresponde à pergunta **IN-80** (Trabalhou pelo menos 1 hora na última semana). A regra geral de aplicação acordada determina: aplicar a todas as pessoas de **5 anos ou mais** em alojamentos particulares.
* **Expressão lógica de falha:**
```sql
STATUS = 1 
AND INACOL = 0 
AND CAST(IDADE_INDIVIDUO_EM_ANOS AS DECIMAL(10,2)) >= 5 
AND (IND0350 IS NULL OR TRIM(CAST(IND0350 AS CHAR)) = '')
```

---

### 17. Condição de ocupado / trabalhando
Uma pessoa é classificada e considerada como ocupada/trabalhando na força de trabalho quando qualquer uma das seguintes condições lógicas alternativas for verdadeira:
```sql
IND0350 = 1 OR IND0361 = 1 OR IND0362 = 1 OR IND0363 = 1 OR IND0364 = 1 
OR IND0365 = 1 OR IND0366 = 1 OR IND0367 = 1 OR IND0368 = 1 OR IND0370 <= 8
```
Esta macrocondição deve ser consistentemente replicada nos cálculos e tabulações derivados da força de trabalho.

---

### 18. Sequência condicional de atividade econômica
As variáveis de `IND0361` a `IND0368` formam uma cascata hierárquica de perguntas de saltos. A pergunta subsequente só é exigida quando todas as anteriores indicam respostas estritamente negativas (`'2'`).

* **Exemplo de falha na exigência da variável `IND0368`:**
```sql
STATUS = 1 AND INACOL = 0 AND CAST(IDADE_INDIVIDUO_EM_ANOS AS DECIMAL(10,2)) >= 5
AND TRIM(CAST(IND0350 AS CHAR)) = '2'
AND TRIM(CAST(IND0361 AS CHAR)) = '2'
AND TRIM(CAST(IND0362 AS CHAR)) = '2'
AND TRIM(CAST(IND0363 AS CHAR)) = '2'
AND TRIM(CAST(IND0364 AS CHAR)) = '2'
AND TRIM(CAST(IND0365 AS CHAR)) = '2'
AND TRIM(CAST(IND0366 AS CHAR)) = '2'
AND TRIM(CAST(IND0367 AS CHAR)) = '2'
AND (IND0368 IS NULL OR TRIM(CAST(IND0368 AS CHAR)) = '')
```

---

### 19. Regra de preenchimento fora do universo
Ocorre quando uma variável possui conteúdo preenchido, mas a sua condição metodológica de entrada no universo avalia como falsa.
* **Exemplo para a variável `IND0364`:**
```sql
STATUS = 1 AND INACOL = 0 
AND NOT (CAST(IDADE_INDIVIDUO_EM_ANOS AS DECIMAL(10,2)) >= 5 
         AND TRIM(CAST(IND0350 AS CHAR)) = '2' 
         AND TRIM(CAST(IND0361 AS CHAR)) = '2' 
         AND TRIM(CAST(IND0362 AS CHAR)) = '2' 
         AND TRIM(CAST(IND0363 AS CHAR)) = '2')
AND IND0364 IS NOT NULL AND TRIM(CAST(IND0364 AS CHAR)) <> ''
```
* **Ação recomendada:** `Revisar em gabinete`

---

### 20. Regras de valor inválido
Verificam se o código numérico injetado na base de dados colide com as opções permitidas catalogadas no dicionário de dados.
* **Exemplo para a variável IN-80 (`IND0350`):**
```sql
STATUS = 1 AND INACOL = 0 
AND IND0350 IS NOT NULL AND TRIM(CAST(IND0350 AS CHAR)) <> ''
AND TRIM(CAST(IND0350 AS CHAR)) NOT IN ('1', '2')
```
* **Mensagem:** `IN-80 (Trabalhou pelo menos 1 hora) com valor inválido.`  
* **Ação:** `Corrigir`

---

### 21. Regras de fecundidade
* **Universo geral de aplicação:** Mulheres com idade declarada de **12 anos ou mais** residentes em alojamentos particulares.
```sql
STATUS = 1 AND INACOL = 0 AND TRIM(CAST(IND0030 AS CHAR)) = '2' AND CAST(IDADE_INDIVIDUO_EM_ANOS AS DECIMAL(10,2)) >= 12
```
* **Variáveis chaves:** `IND0480` (Indicativo de filho nascido vivo), `IND0490` (Total de filhos nascidos vivos), `IND0511` (Filhos homens ainda vivos), `IND0512=(Filhas mulheres ainda vivas).

#### Regra de Consistência Interna de Fecundidade:
```sql
STATUS = 1 AND INACOL = 0 AND TRIM(CAST(IND0030 AS CHAR)) = '2' 
AND CAST(IDADE_INDIVIDUO_EM_ANOS AS DECIMAL(10,2)) >= 12
AND CAST(IND0511 AS DECIMAL(10,2)) + CAST(IND0512 AS DECIMAL(10,2)) > CAST(IND0490 AS DECIMAL(10,2))
```
* **Mensagem:** `IN-113 (Filhos ainda vivos) maior que IN-111 (Total de filhos nascidos vivos).`  
* **Ação:** `Corrigir`

---

### 22. Regras de combinação suspeita / plausibilidade
Identificam registros teoricamente possíveis, mas estatisticamente atípicos e implausíveis. Não representam necessariamente erros lógicos absolutos, mas exigem averiguação.

* **Exemplo:** Mulher na faixa etária de 20 a 24 anos com histórico superior a 5 filhos nascidos vivos.
```sql
STATUS = 1 AND INACOL = 0 AND TRIM(CAST(IND0030 AS CHAR)) = '2'
AND CAST(IDADE_INDIVIDUO_EM_ANOS AS DECIMAL(10,2)) BETWEEN 20 AND 24
AND CAST(IND0490 AS DECIMAL(10,2)) > 5
```
* **Mensagem:** `IN-111 (Total de filhos nascidos vivos) elevado para a idade da mulher. Verificar.`  
* **Ação:** `Verificar no terreno`.  
* **Criticidade:** `3`.

---

### 23. Regras de agregado, emigração e mortalidade
Regras complexas que cruzam dados entre tabelas relacionais de cabeçalho e detalhe através do operador `EXISTS`.

#### Exemplo Conceitual:
```sql
STATUS = 1 
AND TRIM(CAST(AFF001 AS CHAR)) = '2' 
AND EXISTS (
  SELECT 1 
  FROM agregado_emigracao ae 
  WHERE ae.AFA000 = agregado.ID
)
```
* **Interpretação:** O agregado familiar declarou formalmente na pesquisa que não possui histórico de emigrantes, contudo possui registros detalhados de indivíduos populando a tabela filha `agregado_emigracao`. Estas regras de relacionamento devem rodar diretamente no servidor MySQL.

---

### 24. Regras transversais entre tabelas
Validam a integridade referencial do banco. Devem utilizar obrigatoriamente o prefixo **TRV**.

*Exemplo de registro órfão na tabela de indivíduos:*
```sql
STATUS = 1 
AND ID_AGREGADO_DERIVADO IS NOT NULL 
AND ID_AGREGADO_DERIVADO NOT IN (SELECT ID FROM agregado)
```
* **Ação:** `Corrigir em gabinete / suporte técnico`.  
* **Criticidade:** `5`.

---

### 25. Alojamentos coletivos
Para registros identificados em alojamentos coletivos (**INACOL = 1**), o mapeamento de variáveis é diferenciado e utiliza o prefixo **INU**.

* **Variáveis operacionais padrão:** `INU000`, `INU004`, `INU005`, `ALA007`, `ALA006`, `ALA005`, `EDXPT`, `EDYPT`.
* **Join canônico para coletivos:** O relacionamento pula a tabela de agregados familiares:
```text
individuo ──> alojamento ──> edificio
```
```sql
substr(individuo.id, 1, 22) = alojamento.id
alojamento.id_ponto = edificio.id_ponto
```

---

### 26. Relatórios HTML de coletivos
Para a extração de sumários estatísticos e relatórios de monitoramento de alojamentos coletivos, a quebra de agregação espacial do R deve ser parametrizada por `COD_DR` e `ID_ALOJAMENTO_DERIVADO`.

**Fórmulas de derivação de chaves no R:**
```r
ID_ALOJAMENTO_DERIVADO = substr(as.character(ID), 1, 22)
COD_DR = substr(ID_ALOJAMENTO_DERIVADO, 1, 7)
```
As variáveis mandatórias para exibição são: `INU000`, `INU004`, `INU005`, `ALA007`, `ALA006`, `ALA005`.

---

### 27. Mensagens para campo
As notificações destinadas à equipe de supervisão de campo devem usar a coluna `QUESTION` extraída do dicionário descritivo (e não a codificação técnica interna do banco), de forma a coincidir com os textos impressos e manuais do Agente Recenseador (AR).

* **Padrão de Formatação:** `[question] ([descrição]) [problema].`
* **Exemplos Corretos:**
  - `IN-03 (Sexo) não preenchido.`
  - `IN-04 (Condição de residência) não preenchida.`
  - `IN-111 (Total de filhos nascidos vivos) elevado para a idade da mulher. Verificar.`

> 🚫 **Proibição:** Evitar expor em campo mensagens que usem apenas nomes de variáveis do banco, como `IND0030 não preenchido`.

---

### 28. Ação recomendada

| Tipo de ocorrência detectada | Ação recomendada atribuída |
| :--- | :--- |
| Falha de preenchimento obrigatório | **Corrigir** |
| Valor inválido / fora do dicionário | **Corrigir** |
| Caso suspeito / quebra de plausibilidade | **Verificar no terreno** |
| Erro estrutural / chave primária órfã | **Corrigir em gabinete / suporte técnico** |
| Preenchimento fora do universo de saltos | **Revisar em gabinete** |
| Alerta sem necessidade de intervenção | **Monitorar** |

---

### 29. Criticidade

| Criticidade | Classificação | Interpretação Metodológica |
| :---: | :--- | :--- |
| **5** | Crítica Máxima | Variável estrutural essencial ausente ou inválida; inconsistência lógica matematicamente impossível. |
| **4** | Alta | Variáveis de alto impacto para indicadores demográficos ou fluxos centrais. |
| **3** | Média | Casos suspeitos ou quebras de plausibilidade que exigem confirmação em campo. |
| **2** | Baixa | Problemas secundários ou desvios de menor impacto analítico. |
| **1** | Informativa | Alertas gerados para fins exclusivos de monitoramento operacional. |

*A criticidade máxima (**5**) inclui obrigatoriamente: ID em branco, Sexo em branco, Idade em branco, Relação de Parentesco em branco, Condição de Residência em branco e inconsistências estruturais impossíveis.*

---

### 30. Estratégia recomendada de aplicação das regras
Considerando que a infraestrutura de dados opera em rede remota e que as estações de trabalho de análise local possuem restrições de memória RAM, a estratégia otimizada determina o **processamento de regras diretamente no servidor MySQL**.

O RStudio deve atuar como a central de inteligência para:
1. Construir e encapsular as queries SQL dinâmicas de validação.
2. Desparachar as consultas em lote para o motor do servidor.
3. Capturar exclusivamente os registros de falha ou as tabelas longas consolidadas.

---

### 31. Estratégia SQL eficiente
Para maximizar a performance do banco e poupar IOPS, a aplicação das regras do catálogo deve ser estruturada como uma tabela longa de falhas agregada por blocos lógicos através de operadores `UNION ALL`:

```sql
SELECT 
    ID AS ID_REGISTRO, 
    'IND00001' AS ID_REGRA, 
    'IN-03 (Sexo) não preenchido.' AS MENSAGEM_FALHA, 
    'Corrigir' AS ACAO_RECOMENDADA, 
    5 AS CRITICIDADE
FROM individuo
WHERE STATUS = 1 AND INACOL = 0 
  AND (IND0030 IS NULL OR TRIM(CAST(IND0030 AS CHAR)) = '')

UNION ALL

SELECT 
    ID AS ID_REGISTRO, 
    'IND00002' AS ID_REGRA, 
    'IN-04 (Condição de residência) não preenchida.' AS MENSAGEM_FALHA, 
    'Corrigir' AS ACAO_RECOMENDADA, 
    5 AS CRITICIDADE
FROM individuo
WHERE STATUS = 1 AND INACOL = 0 
  AND (IND0040 IS NULL OR TRIM(CAST(IND0040 AS CHAR)) = '');
```

---

### 32. Uso do RStudio com DBI
Exemplo de implementação padronizada da execução segura através de drivers eficientes no R:

```r
library(DBI)
library(RMariaDB)

# Inicialização da conexão com o banco de produção
conexao <- dbConnect(
  RMariaDB::MariaDB(),
  user     = "ruser",
  password = "Stats!2025RGPH",
  dbname   = "gbrgphsar",
  host     = "192.168.1.158",
  port     = 3306
)

# Envio do bloco UNION ALL e captura das falhas
falhas <- dbGetQuery(conexao, sql_falhas)

# Desconexão síncrona obrigatória
dbDisconnect(conexao)
```
*Para volumes massivos de retorno, substituir `dbGetQuery()` pela combinação robusta de cursores: `dbSendQuery()` + `dbFetch(n = 50000)`.*

---

### 33. Restrições de acesso ao banco
O perfil de usuário alocado para a equipe de análise estatística possui **direitos restritos de leitura (Read-Only)**. 
* ❌ **Comandos expressamente bloqueados:** `CREATE TABLE`, `CREATE TEMPORARY TABLE`, `INSERT`, `UPDATE`, `DELETE`, `CREATE INDEX`.
* **Comandos permitidos:** `SELECT`, `UNION ALL`, `GROUP BY`, `GROUP_CONCAT`, `JOIN`, `LEFT JOIN`, `EXISTS`, `NOT EXISTS`, `WITH` (Common Table Expressions).

---

### 34. Cuidados com performance
* Evitar a aplicação excessiva de funções modificadoras sobre colunas que possuam índices físicos no banco (ex: `TRIM(CAST(campo AS CHAR))`), pois isso anula a eficiência dos índices do MySQL e força o *Full Table Scan*. 
* O uso de coerções genéricas textuais deve ser mantido unicamente para colunas que comprovadamente sofrem com problemas crônicos de mistura de tipos de dados na origem (espaços, nulos, brancos). Quando houver estrita segurança de tipo, preferir buscas nativas estruturadas: `campo = 1`.

---

### 35. Recomendações gerais ao Codex
1. **Não apagar registros:** Preservar o universo original da coleta intacto.
2. **Não corrigir valores automaticamente:** Registrar a inconsistência na tabela de movimentos ou longa de falhas, delegando a ação corretiva para a triagem.
3. **Sempre preservar variáveis originais:** Criar colunas de marcação ou tabelas adjacentes para auditoria.
4. **Gerar tabela longa de falhas:** Estrutura atômica ideal para tabulações e indicadores de qualidade.
5. **Aplicar STATUS = 1 como filtro geral inicial:** Isolar questionários pendentes ou incompletos.
6. **Separar INACOL = 0 e INACOL = 1:** Evitar misturar fluxos lógicos particulares e coletivos.
7. **Não fazer join de coletivos passando por agregado:** Conectar indivíduos coletivos diretamente ao alojamento.
8. **Usar question do dicionário nas mensagens de campo:** Facilitar a comunicação direta com os supervisores.
9. **Usar IDs de regra padronizados AAA99999:** Garantir a organização sistemática e indexação do catálogo.
10. **Preferir processamento SQL no servidor para grandes bases:** Otimizar a entrega dos microdados e mitigar gargalos locais.
11. **Evitar sqldf para bases grandes:** Prevenir a sobrecarga de cópias locais ocultas in-memory para SQLite temporário.
12. **Tratar IDs como texto:** Blindar o sistema contra a perda dos zeros significativos à esquerda.
13. **Documentar regras aplicadas e o total de falhas por regra:** Viabilizar o controle estatístico de qualidade do censo.
