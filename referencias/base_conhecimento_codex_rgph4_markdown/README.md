# Base de Conhecimento Codex – RGPH4


> Base de conhecimento RGPH4 para agentes de código.  
> Esta documentação consolida decisões técnicas, metodológicas e operacionais construídas na conversa sobre tratamento, validação, plausibilidade, hierarquia e aplicação de regras do RGPH4.  
> Convenção: manter todos os identificadores como texto; preservar valores originais; registrar falhas sem corrigir automaticamente.


## Objetivo

Esta pasta contém uma documentação estruturada para apoiar agentes de código, como Codex, Claude Code, Cursor, Windsurf, Cline e outros, na implementação, revisão e manutenção dos scripts de tratamento de dados do **IV Recenseamento Geral da População e Habitação da Guiné-Bissau – RGPH4**.

A documentação foi criada para que um agente consiga compreender:

- a estrutura dos módulos e bases;
- os relacionamentos hierárquicos entre `edificio`, `alojamento`, `agregado` e `individuo`;
- as chaves existentes e derivadas;
- a lógica dos universos de aplicação;
- as regras de salto e preenchimento;
- as regras de plausibilidade, consistência e integridade;
- as convenções de recodificação;
- as decisões metodológicas adotadas;
- a lógica dos pipelines de validação e plausibilidade;
- as estratégias de processamento no R, SQL/MySQL e Shiny.

## Como utilizar esta base

1. Leia primeiro `RGPH4_CONTEXT.md` para entender o contexto geral.
2. Leia `01_HIERARQUIA_DADOS.md` antes de implementar qualquer join.
3. Para regras do módulo indivíduo, leia cuidadosamente `05_MODULO_INDIVIDUO.md`, `10_REGRAS_UNIVERSO.md`, `11_REGRAS_SALTO.md` e `12_REGRAS_PLAUSIBILIDADE.md`.
4. Para manutenção dos scripts, consulte `20_PIPELINE_VALIDACAO.md`.
5. Para regras de recodificação, não resposta e não se aplica, consulte `30_DICIONARIO_VARIAVEIS.md`.
6. Para decisões de projeto que não devem ser alteradas sem revisão metodológica, consulte `DECISOES_METODOLOGICAS.md`.
7. Para lógica de extração das regras dos XMLs, consulte `REGRAS_EXTRAIDAS_XML.md`.

## Arquivos

| Arquivo | Finalidade |
|---|---|
| `RGPH4_CONTEXT.md` | Documento central com visão geral do projeto, módulos, convenções e glossário. |
| `01_HIERARQUIA_DADOS.md` | Estrutura hierárquica, chaves, substrings, joins e problemas conhecidos. |
| `02_MODULO_EDIFICIO.md` | Regras e estrutura do módulo edifício. |
| `03_MODULO_ALOJAMENTO.md` | Regras e estrutura do módulo alojamento. |
| `04_MODULO_AGREGADO.md` | Regras e estrutura do módulo agregado, emigração e mortalidade. |
| `05_MODULO_INDIVIDUO.md` | Documento detalhado sobre indivíduo, educação, migração, trabalho, fecundidade, coletivos etc. |
| `10_REGRAS_UNIVERSO.md` | Como interpretar universo, XML, TRUE, VISITA, entrada e missing. |
| `11_REGRAS_SALTO.md` | Diferença entre salto e universo; aplicação dos saltos. |
| `12_REGRAS_PLAUSIBILIDADE.md` | Regras de plausibilidade, coerência, consistência, distribuição e espacialidade. |
| `20_PIPELINE_VALIDACAO.md` | Scripts 20 a 27 e dependências. |
| `30_DICIONARIO_VARIAVEIS.md` | Tipos, códigos, não resposta, não se aplica, recodificação e dicionário. |
| `DECISOES_METODOLOGICAS.md` | Registro estruturado das decisões tomadas. |
| `REGRAS_EXTRAIDAS_XML.md` | Parsing dos XMLs, universos candidatos e ajustes. |

## Princípios permanentes

- Nunca apagar registros durante a validação.
- Nunca corrigir automaticamente valores brutos.
- Registrar todas as falhas encontradas.
- Trabalhar inicialmente com `STATUS = 1`.
- Separar `INACOL = 0` e `INACOL = 1`.
- Usar `question` do dicionário nas mensagens de campo.
- Tratar todos os IDs como texto.
- Processar no MySQL sempre que possível para poupar memória local.
- Produzir sempre uma tabela longa de falhas além da base marcada.
