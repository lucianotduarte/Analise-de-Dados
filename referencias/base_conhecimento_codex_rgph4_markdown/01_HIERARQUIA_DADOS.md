# 01_HIERARQUIA_DADOS.md – Hierarquia, Chaves e Joins


> Base de conhecimento RGPH4 para agentes de código.  
> Esta documentação consolida decisões técnicas, metodológicas e operacionais construídas na conversa sobre tratamento, validação, plausibilidade, hierarquia e aplicação de regras do RGPH4.  
> Convenção: manter todos os identificadores como texto; preservar valores originais; registrar falhas sem corrigir automaticamente.


## 1. Estrutura hierárquica

A hierarquia principal é:

```text
Edifício
  ↓
Alojamento
  ↓
Agregado
  ↓
Indivíduo
```

Essa hierarquia deve ser preservada em todos os joins. Não se deve juntar todos os níveis apenas por `ID_PONTO`, porque `ID_PONTO` identifica o ponto/edifício, mas não separa alojamentos, agregados e indivíduos dentro do mesmo ponto.

## 2. Tabelas principais

### 2.1 `edificio`

Chaves conhecidas:

```text
id
id_ponto
```

Conceito importante:

```text
ED_COD_GEO_FIXO = ID_PONTO = ID do edifício
```

### 2.2 `alojamento`

Chaves conhecidas:

```text
id
id_ponto
```

Interpretação:

```text
id        = ID do alojamento
id_ponto  = ID do edifício/ponto
```

### 2.3 `agregado`

Chaves conhecidas:

```text
id
id_ponto
id_alojamento
```

Interpretação:

```text
id             = ID do agregado
id_alojamento  = ID do alojamento superior
id_ponto       = ID do edifício/ponto
```

### 2.4 `individuo`

Chaves conhecidas:

```text
id
id_ponto
```

A tabela de indivíduo não tem, originalmente, `id_agregado` nem `id_alojamento` separados. Esses campos devem ser derivados do `id`.

## 3. Estrutura dos identificadores

Exemplo de ID do indivíduo:

```text
10510361007002092740010105
```

Interpretação adotada:

```text
posições 1 a 19  = ID do edifício / ID_PONTO
posições 1 a 22  = ID do alojamento
posições 1 a 24  = ID do agregado
posições 25 a 26 = número do indivíduo
```

Em R:

```r
ID_EDIFICIO_DERIVADO   <- substr(ID, 1, 19)
ID_ALOJAMENTO_DERIVADO <- substr(ID, 1, 22)
ID_AGREGADO_DERIVADO   <- substr(ID, 1, 24)
ID_INDIVIDUO_DERIVADO  <- ID
```

Em SQL/MySQL:

```sql
SUBSTRING(ID, 1, 19) AS ID_EDIFICIO_DERIVADO,
SUBSTRING(ID, 1, 22) AS ID_ALOJAMENTO_DERIVADO,
SUBSTRING(ID, 1, 24) AS ID_AGREGADO_DERIVADO,
ID AS ID_INDIVIDUO_DERIVADO
```

Em `sqldf`/SQLite usar `SUBSTR`:

```sql
SUBSTR(ID, 1, 19)
```

## 4. Cardinalidades

```text
1 edifício → N alojamentos
1 alojamento → N agregados, no caso de particulares
1 agregado → N indivíduos
1 alojamento coletivo → N indivíduos INU, sem necessariamente passar por agregado
```

Para indivíduos em alojamentos coletivos, não usar a tabela `agregado` como nível intermediário.

## 5. Joins recomendados

### 5.1 Base de indivíduos particulares

Universo:

```sql
INACOL = 0
```

Join:

```sql
FROM individuo i
LEFT JOIN agregado a
  ON SUBSTRING(i.ID, 1, 24) = a.ID
LEFT JOIN alojamento al
  ON a.ID_ALOJAMENTO = al.ID
LEFT JOIN edificio e
  ON al.ID_PONTO = e.ID_PONTO
WHERE i.INACOL = 0
```

### 5.2 Base de indivíduos coletivos

Universo:

```sql
INACOL = 1
```

Join correto:

```sql
FROM individuo i
LEFT JOIN alojamento al
  ON SUBSTRING(i.ID, 1, 22) = al.ID
LEFT JOIN edificio e
  ON al.ID_PONTO = e.ID_PONTO
WHERE i.INACOL = 1
```

Esse ponto foi validado após o diagnóstico mostrar que coletivos quase não encontravam agregado.

### 5.3 Base de alojamentos

Para alertas operacionais de alojamento, como vazios ou comparação com cartografia, a base deve ficar no nível do alojamento:

```sql
FROM alojamento al
LEFT JOIN edificio e
  ON al.ID_PONTO = e.ID_PONTO
```

## 6. Problemas identificados

### 6.1 Join errado para coletivos

Foi testado o join:

```sql
individuo → agregado → alojamento → edificio
WHERE INACOL = 1
```

Diagnóstico:

```text
Total de indivíduos: 4275
Indivíduos sem agregado correspondente: 4225
Indivíduos sem alojamento correspondente: 4225
Indivíduos sem edifício correspondente: 4225
```

Interpretação: para `INACOL = 1`, a tabela `agregado` não deve ser usada. O join correto é indivíduo → alojamento → edifício.

### 6.2 Uso incorreto de `WHERE` antes do `LEFT JOIN`

SQL incorreto:

```sql
FROM individuo i WHERE i.INACOL=1
LEFT JOIN agregado a ...
```

SQL correto:

```sql
FROM individuo i
LEFT JOIN ...
WHERE i.INACOL = 1
```

### 6.3 `CAST` torna a consulta lenta

Foi decidido retirar `CAST` em joins quando as colunas já estão coerentes como texto. Para performance, é preferível converter os dados antes ou garantir tipos no banco.

### 6.4 Erros de digitação em nomes de colunas

Exemplo de erro:

```r
ID_ALOJAMNETO_DERIVADO
```

Correto:

```r
ID_ALOJAMENTO_DERIVADO
```

Esse erro causou:

```text
replacement has 0 rows, data has 4275
```

## 7. Cuidados permanentes

- Tratar IDs como texto.
- Não usar `ID_PONTO` como chave universal da cadeia.
- Para coletivos, não passar por `agregado`.
- Validar correspondências com diagnósticos após cada join.
- Evitar `CAST` repetido em grandes consultas.
- Se usar `sqldf`, lembrar que SQLite usa `SUBSTR`, não necessariamente `SUBSTRING`.
