# 04_MODULO_AGREGADO.md – Módulo Agregado


> Base de conhecimento RGPH4 para agentes de código.  
> Esta documentação consolida decisões técnicas, metodológicas e operacionais construídas na conversa sobre tratamento, validação, plausibilidade, hierarquia e aplicação de regras do RGPH4.  
> Convenção: manter todos os identificadores como texto; preservar valores originais; registrar falhas sem corrigir automaticamente.


## 1. Universo

O módulo agregado representa agregados familiares em alojamentos particulares. Aplicar regras inicialmente para:

```sql
STATUS = 1
```

Relacionamento:

```sql
agregado.ID_ALOJAMENTO = alojamento.ID
agregado.ID_PONTO = edificio.ID_PONTO
```

## 2. Variáveis principais discutidas

```text
ID
ID_PONTO
ID_ALOJAMENTO
STATUS
COD_DR
AFA001, AFA002
AFB001...AFB010
AFC004, AFC005, AFC006
AFD001...AFD019
AFF001, AFF002
AFG001
MOB001
```

Variáveis abertas:

```text
AFC004A
AFC005A
AFC006A
EMA005
EMA006
EMA008A
```

## 3. Regras de preenchimento universal

Variáveis sem salto anterior e aplicáveis a todos os agregados completos devem ser obrigatórias quando:

```sql
STATUS = 1
```

Exemplo conceitual:

```text
AF-01 é aplicada a todos os agregados.
```

Logo:

```sql
STATUS = 1
AND (AFA001 IS NULL OR TRIM(CAST(AFA001 AS CHAR)) = '')
```

## 4. Emigração

A tabela `agregado_emigracao` liga-se ao agregado por chave do agregado. Foram discutidas regras usando `EXISTS`.

Exemplo lógico:

```sql
STATUS = 1
AND TRIM(CAST(AFF001 AS CHAR)) = '2'
AND EXISTS (
  SELECT 1
  FROM agregado_emigracao ae
  WHERE ae.AFA000 = agregado.ID
)
```

Interpretação: o agregado declarou que não possui emigrante, mas existe registro detalhado em `agregado_emigracao`.

## 5. Mortalidade

A tabela `agregado_mortalidade` liga-se ao agregado. Exemplo discutido:

```sql
STATUS = 1
AND TRIM(CAST(AFG001 AS CHAR)) = '2'
AND EXISTS (
  SELECT 1
  FROM agregado_mortalidade am
  WHERE am.AFA000 = agregado.ID
)
```

Interpretação: há registro detalhado de mortalidade, mas o agregado declarou que não houve óbito.

## 6. Regras exemplificadas

### AGR00026

Ideia exemplificada: quantidade declarada de emigrantes deve ser compatível com a quantidade de registros detalhados em `agregado_emigracao`.

```sql
STATUS = 1
AND COALESCE(CAST(NULLIF(TRIM(CAST(AFF002 AS CHAR)), '') AS UNSIGNED), -999999)
<>
(
  SELECT COUNT(*)
  FROM agregado_emigracao ae
  WHERE CAST(ae.AFA000 AS CHAR) = CAST(agregado.ID AS CHAR)
)
```

### AGR00029

Agregado declarou não ter mortalidade, mas existe registro detalhado:

```sql
STATUS = 1
AND TRIM(CAST(AFG001 AS CHAR)) = '2'
AND EXISTS (
  SELECT 1
  FROM agregado_mortalidade am
  WHERE CAST(am.AFA000 AS CHAR) = CAST(agregado.ID AS CHAR)
)
```

## 7. Join com indivíduo

Para indivíduos particulares, a relação é:

```sql
SUBSTRING(individuo.ID, 1, 24) = agregado.ID
```

Não usar apenas `ID_PONTO`, pois isso pode multiplicar registros quando há mais de um agregado no mesmo ponto.

## 8. Cálculo por DR

Foi discutido cálculo de quantidade de pessoas e agregados por DR.

Pessoas devem excluir visitantes em alojamento particular quando solicitado:

```sql
NOT (INACOL = 0 AND IND0040 = 2)
```

A média de pessoas por agregado:

```text
MEDIA_PESSOAS_POR_AGREGADO = QTD_PESSOAS / QTD_AGREGADOS
```

Para cartografia, a média de moradores por agregado deve ser:

```text
TOTAL / numero_Agregado
```

Foi observada a necessidade de confirmar a direção da razão quando a formulação inicial mencionou `numero_Agregado/TOTAL`.
