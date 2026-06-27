# RGPH4_CONTEXT.md – Contexto Principal do Projeto RGPH4


> Base de conhecimento RGPH4 para agentes de código.  
> Esta documentação consolida decisões técnicas, metodológicas e operacionais construídas na conversa sobre tratamento, validação, plausibilidade, hierarquia e aplicação de regras do RGPH4.  
> Convenção: manter todos os identificadores como texto; preservar valores originais; registrar falhas sem corrigir automaticamente.


## 1. Visão geral do projeto

O RGPH4 é o IV Recenseamento Geral da População e Habitação da Guiné-Bissau. O projeto utiliza coleta digital CAPI, bases SQL, georreferenciamento, QRCode/autocolantes e estrutura hierárquica de questionários.

O trabalho de tratamento de dados discutido nesta base tem como objetivo:

- validar bases brutas;
- aplicar regras de preenchimento, universo e salto;
- identificar valores inválidos;
- identificar inconsistências entre variáveis;
- identificar combinações suspeitas e casos de plausibilidade;
- identificar falhas de cobertura e alertas operacionais;
- gerar saídas para controle de qualidade, revisão em gabinete, verificação no terreno e dashboards.

O projeto usa módulos principais:

```text
edificio
alojamento
agregado
individuo
agregado_emigracao
agregado_mortalidade
estrutura/cartografia
indicadores
utilizacao/paradata
```

## 2. Estrutura dos módulos

A estrutura principal é hierárquica:

```text
Edifício
  ↓
Alojamento
  ↓
Agregado
  ↓
Indivíduo
```

Módulos auxiliares ligados ao agregado:

```text
Agregado
  ↓
Agregado_emigracao
Agregado_mortalidade
```

Módulos auxiliares ligados à operação:

```text
estrutura/cartografia
indicadores
utilizacao
```

## 3. Estrutura das bases

As bases discutidas incluem tabelas SQL e RDS/CSV/XLSX derivados para validação. Uma base pode existir como:

- tabela original no MySQL;
- dataframe em R;
- RDS de validação;
- CSV/XLSX de relatório;
- base marcada com falhas;
- tabela longa de falhas.

A regra geral adotada é preservar as bases brutas e produzir bases derivadas marcadas.

## 4. Conceitos fundamentais

### 4.1 Status do questionário

Todas as tabelas têm coluna `STATUS`.

```text
0 = não iniciado
1 = completo/finalizado
2 = incompleto
3 = incompleto
4 = questionário de indivíduo apenas com lista de indivíduos completa
```

A aplicação inicial de regras deve usar:

```sql
STATUS = 1
```

Os demais status serão tratados posteriormente.

### 4.2 Indivíduo particular versus coletivo

A tabela `individuo` contém pessoas em alojamentos particulares e coletivos. A distinção é feita por `INACOL`:

```text
INACOL = 0 → alojamento particular
INACOL = 1 → alojamento coletivo
```

Variáveis de indivíduos em particulares têm prefixo `IND`. Aplicar quando:

```sql
STATUS = 1 AND INACOL = 0
```

Variáveis de indivíduos em coletivos têm prefixo `INU`. Aplicar quando:

```sql
STATUS = 1 AND INACOL = 1
```

### 4.3 Question versus variável técnica

A coluna `question` do dicionário contém o identificador usado no app e no manual do AR, como:

```text
IN-03 = Sexo
IN-81.04 = item específico de atividade econômica
```

Mensagens para campo devem usar `question` e descrição, não apenas a variável técnica.

Exemplo:

```text
IN-03 (Sexo) não preenchido.
```

## 5. Convenções adotadas

### 5.1 IDs de regras

Formato:

```text
AAA99999
```

Prefixos:

```text
EDI = edifício
ALO = alojamento
AGR = agregado
IND = indivíduo em alojamento particular
INU = indivíduo em alojamento coletivo
EMI = emigração
MOR = mortalidade
UTI = utilização/paradata
EST = estrutura/cartografia
TRV = regras transversais
```

### 5.2 Tipos de regra

```text
Estrutural / chave de identificação
Completude obrigatória
Completude obrigatória condicional
Valor inválido
Preenchimento fora do universo
Consistência entre variáveis
Combinação suspeita / plausibilidade
Alerta operacional / verificação de terreno
Integridade relacional entre tabelas
```

### 5.3 Saídas de validação

A validação deve gerar:

1. Base marcada, com todas as variáveis originais + colunas de falha.
2. Tabela longa de falhas, com uma linha por falha.
3. Resumos por regra, tipo, módulo, criticidade, DR e outros recortes.

Colunas adicionadas à base marcada:

```text
REGRAS_FALHADAS
MENSAGENS_FALHA
ACOES_RECOMENDADAS
CRITICIDADES
```

Se houver mais de uma falha no mesmo registro, concatenar usando ` | `.

## 6. Decisões metodológicas importantes

- Regras são aplicadas sobre bases brutas.
- Nenhuma regra deve corrigir valor automaticamente.
- Todas as falhas devem ser registradas.
- Inicialmente aplicar apenas `STATUS = 1`.
- Indivíduo particular e coletivo devem ser separados por `INACOL`.
- Coletivos não passam pela tabela `agregado` no join hierárquico.
- IDs devem ser tratados como texto.
- `ID_PONTO` não deve ser chave universal para toda a cadeia.
- O processamento pesado deve ser feito no MySQL, não no notebook, quando possível.
- `sqldf` é aceitável para protótipos pequenos, mas deve ser evitado para grandes volumes.

## 7. Resumo dos pipelines

### 7.1 Pipeline de regras e plausibilidade

```text
20/20b/20c/20d → 21 → 22/22b → 23/24/25/26/27
```

### 7.2 Pipeline recomendado para aplicação final das regras

```text
1. Ler catálogo de regras validado.
2. Gerar SQL por módulo/tabela.
3. Cada regra vira SELECT de falhas.
4. Unir SELECTs com UNION ALL.
5. Produzir tabela longa de falhas.
6. Agregar por registro quando necessário.
7. Criar base marcada ou extrair apenas registros com falha.
8. Gerar relatórios e resumos.
```

### 7.3 Pipeline de dashboards e Shiny

Os scripts do app Shiny foram divididos em blocos, com `00_config...`, scripts de funções, UI e server. Devem aplicar filtros metodológicos definidos: `STATUS = 1`, `INACOL = 0` para `IND`, `IND0040 = 1` para residentes quando o indicador for de população residente.

## 8. Glossário

| Termo | Definição |
|---|---|
| AR | Agente Recenseador. |
| DR | Distrito de Recenseamento. |
| ZC | Zona de Controle. |
| STATUS | Estado de preenchimento do questionário. |
| INACOL | Indicador de alojamento coletivo. |
| IND | Prefixo de variáveis de indivíduo em alojamento particular. |
| INU | Prefixo de variáveis de indivíduo em alojamento coletivo. |
| Question | Código usado no app/manual, como IN-03. |
| Universo | Condição que torna uma variável aplicável. |
| Salto | Regra de fluxo que pula perguntas. |
| Não resposta | Campo aplicável, mas sem valor respondido. |
| Não se aplica | Campo não aplicável por universo/salto. |
| Falha | Erro ou ausência de informação que deve ser corrigida ou verificada. |
| Caso suspeito | Situação possível, mas pouco provável. |
