from pathlib import Path
from lxml import etree
import collections
import csv
import json
import re
import openpyxl


BASE_DIR = Path(__file__).resolve().parent
ANALISE_DIR = BASE_DIR.parents[1]
REFERENCIAS_DIR = ANALISE_DIR / "referencias"
REFERENCIAS_XML_DIR = REFERENCIAS_DIR / "xml"
REFERENCIAS_REGRAS_DIR = REFERENCIAS_DIR / "regras"
OUTPUT_DIR = ANALISE_DIR / "Outputs" / "output_validacao_regras" / "analise_xml_regras"

ARQUIVO_REGRAS_FINAL = (
    REFERENCIAS_REGRAS_DIR / "regras final.xlsx"
    if (REFERENCIAS_REGRAS_DIR / "regras final.xlsx").exists()
    else REFERENCIAS_DIR / "regras final.xlsx"
)
XMLS_QUESTIONARIOS = sorted(REFERENCIAS_XML_DIR.glob("rgphgb_*.xml"))
if not XMLS_QUESTIONARIOS:
    XMLS_QUESTIONARIOS = sorted(REFERENCIAS_DIR.glob("rgphgb_*.xml"))


def garantir_pasta(path):
    path.mkdir(parents=True, exist_ok=True)


def escrever_csv(path, rows, fieldnames):
    garantir_pasta(path.parent)
    with path.open("w", newline="", encoding="utf-8-sig") as f:
        writer = csv.DictWriter(f, fieldnames=fieldnames, delimiter=";")
        writer.writeheader()
        for row in rows:
            writer.writerow({k: row.get(k, "") for k in fieldnames})


def normalizar_modulo(nome_xml):
    return nome_xml.replace("rgphgb_", "").replace(".xml", "")


def xml_parser():
    return etree.XMLParser(recover=True, encoding="utf-8", remove_comments=False)


def texto_atributo(elem, nome):
    valor = elem.get(nome)
    if valor is None:
        return ""
    return str(valor).strip()


def split_targets(target):
    return [x.strip() for x in str(target or "").split(",") if x.strip()]


def extrair_variaveis_expr(expr):
    return sorted(set(re.findall(r"\[([A-Za-z0-9_]+)\]", str(expr or ""))))


def extrair_dominios_da_expressao_sql(expr):
    expr = str(expr or "")
    not_in = re.search(r"NOT\s+IN\s*\(([^)]*)\)", expr, flags=re.I)
    if not_in:
        return sorted(set(re.findall(r"'([^']*)'", not_in.group(1))))

    ne_vals = re.findall(r"TRIM\(CAST\(\w+\s+AS\s+TEXT\)\)\s*<>\s*'([^']*)'", expr, flags=re.I)
    if ne_vals:
        return sorted(set(ne_vals))

    return []


def carregar_regras_planilha():
    wb = openpyxl.load_workbook(ARQUIVO_REGRAS_FINAL, data_only=True, read_only=True)
    ws = wb.active
    headers = [cell.value for cell in next(ws.iter_rows(min_row=1, max_row=1))]
    rows = []
    for raw in ws.iter_rows(min_row=2, values_only=True):
        row = dict(zip(headers, raw))
        row["ID_REGRA"] = str(row.get("ID_REGRA") or "")
        row["TABELA"] = str(row.get("TABELA") or "").strip().lower()
        row["VARIAVEL_TECNICA"] = str(row.get("VARIAVEL_TECNICA") or "").strip()
        row["TIPO_REGRA"] = str(row.get("TIPO_REGRA") or "").strip()
        row["EXPRESSAO_LOGICA_FALHA_CASO_SUSPEITO"] = str(row.get("EXPRESSAO_LOGICA_FALHA_CASO_SUSPEITO") or "")
        rows.append(row)
    return rows


def extrair_xmls():
    variaveis = []
    qitems = []
    eventos = []
    acoes = []
    dominios = collections.defaultdict(lambda: collections.defaultdict(set))
    qitem_para_var = {}

    for xml_path in XMLS_QUESTIONARIOS:
        modulo = normalizar_modulo(xml_path.name)
        root = etree.parse(str(xml_path), xml_parser()).getroot()

        for var in root.xpath(".//dictionary//var"):
            variaveis.append({
                "modulo": modulo,
                "variavel": texto_atributo(var, "id"),
                "question": texto_atributo(var, "question"),
                "descricao": texto_atributo(var, "description"),
                "tipo_xml": texto_atributo(var, "type"),
                "tamanho_xml": texto_atributo(var, "size"),
                "decimal_xml": texto_atributo(var, "decimal"),
                "ordem_xml": texto_atributo(var, "order"),
                "arquivo_xml": xml_path.name,
            })

        for question in root.xpath(".//question"):
            question_id = texto_atributo(question, "id")
            question_label = texto_atributo(question, "label")
            question_title = texto_atributo(question, "title")
            question_var = texto_atributo(question, "var")
            question_next = texto_atributo(question, "next")

            for qitem in question.xpath("./qitem"):
                qitem_id = texto_atributo(qitem, "id")
                qitem_var = texto_atributo(qitem, "var") or question_var
                qitem_value = texto_atributo(qitem, "value")
                qitem_type = texto_atributo(qitem, "type")
                if qitem_id and qitem_var:
                    qitem_para_var[(modulo, qitem_id)] = qitem_var

                qitems.append({
                    "modulo": modulo,
                    "question_id": question_id,
                    "question_label": question_label,
                    "question_title": question_title,
                    "question_var": question_var,
                    "question_next": question_next,
                    "qitem_id": qitem_id,
                    "qitem_type": qitem_type,
                    "qitem_var": qitem_var,
                    "qitem_value": qitem_value,
                    "qitem_label": texto_atributo(qitem, "label"),
                    "qitem_title": texto_atributo(qitem, "title"),
                    "visible_inicial": texto_atributo(qitem, "visible"),
                    "optional_inicial": texto_atributo(qitem, "optional"),
                    "arquivo_xml": xml_path.name,
                })

                if qitem_var and qitem_value and qitem_type in {"radio", "check"} and "," not in qitem_value and "[" not in qitem_value:
                    dominios[modulo][qitem_var].add(qitem_value)

                for combo in qitem.xpath("./combooption"):
                    valor_combo = texto_atributo(combo, "value")
                    if qitem_var and valor_combo:
                        dominios[modulo][qitem_var].add(valor_combo)

        for event in root.xpath(".//event"):
            eventos.append({
                "modulo": modulo,
                "event_type": texto_atributo(event, "type"),
                "parent_tag": event.getparent().tag if event.getparent() is not None else "",
                "parent_id": texto_atributo(event.getparent(), "id") if event.getparent() is not None else "",
                "parent_var": texto_atributo(event.getparent(), "var") if event.getparent() is not None else "",
                "arquivo_xml": xml_path.name,
            })

        for action in root.xpath(".//do"):
            acoes.append({
                "modulo": modulo,
                "action": texto_atributo(action, "action"),
                "target": texto_atributo(action, "target"),
                "value": texto_atributo(action, "value"),
                "variable": texto_atributo(action, "variable"),
                "prefix": texto_atributo(action, "prefix"),
                "config": texto_atributo(action, "config"),
                "arquivo_xml": xml_path.name,
            })

    return variaveis, qitems, eventos, acoes, dominios, qitem_para_var


def extrair_regras_preenchimento_xml(qitem_para_var):
    regras = []

    for xml_path in XMLS_QUESTIONARIOS:
        modulo = normalizar_modulo(xml_path.name)
        root = etree.parse(str(xml_path), xml_parser()).getroot()

        for iff in root.xpath(".//if"):
            expr = texto_atributo(iff, "expression")
            variaveis_expr = ", ".join(extrair_variaveis_expr(expr))

            for action in iff.xpath('.//do[@action="setoptional"]'):
                if texto_atributo(action, "value").lower() != "false":
                    continue

                for target in split_targets(texto_atributo(action, "target")):
                    regras.append({
                        "modulo": modulo,
                        "tipo_regra_xml": "preenchimento_obrigatorio_condicional",
                        "variavel_alvo": qitem_para_var.get((modulo, target), ""),
                        "qitem_alvo": target,
                        "condicao_xml": expr,
                        "variaveis_condicao": variaveis_expr,
                        "acao_xml": "setoptional=false",
                        "arquivo_xml": xml_path.name,
                    })

            for action in iff.xpath('.//do[@action="hide_clear"]'):
                for target in split_targets(texto_atributo(action, "target")):
                    regras.append({
                        "modulo": modulo,
                        "tipo_regra_xml": "fora_do_fluxo_deve_limpar",
                        "variavel_alvo": qitem_para_var.get((modulo, target), ""),
                        "qitem_alvo": target,
                        "condicao_xml": expr,
                        "variaveis_condicao": variaveis_expr,
                        "acao_xml": "hide_clear",
                        "arquivo_xml": xml_path.name,
                    })

        for action in root.xpath('.//qitem/event/do[@action="hide_clear"]'):
            event = action.getparent()
            qitem = event.getparent() if event is not None else None
            for target in split_targets(texto_atributo(action, "target")):
                regras.append({
                    "modulo": modulo,
                    "tipo_regra_xml": "fora_do_fluxo_ao_desmarcar",
                    "variavel_alvo": qitem_para_var.get((modulo, target), ""),
                    "qitem_alvo": target,
                    "condicao_xml": f"unselect de {texto_atributo(qitem, 'id')}" if qitem is not None else "unselect",
                    "variaveis_condicao": texto_atributo(qitem, "var") if qitem is not None else "",
                    "acao_xml": "hide_clear",
                    "arquivo_xml": xml_path.name,
                })

    return regras


def comparar_planilha_xml(regras_planilha, dominios, regras_xml):
    comparacao = []
    xml_obrigatorias = collections.defaultdict(list)
    for regra in regras_xml:
        if regra["tipo_regra_xml"] == "preenchimento_obrigatorio_condicional" and regra["variavel_alvo"]:
            xml_obrigatorias[(regra["modulo"], regra["variavel_alvo"])].append(regra)

    for regra in regras_planilha:
        tabela = regra["TABELA"]
        variavel = regra["VARIAVEL_TECNICA"]
        tipo = regra["TIPO_REGRA"]
        expr = regra["EXPRESSAO_LOGICA_FALHA_CASO_SUSPEITO"]
        status = "nao_avaliado"
        detalhe = ""
        dominio_planilha = extrair_dominios_da_expressao_sql(expr)
        dominio_xml = sorted(dominios.get(tabela, {}).get(variavel, set()))

        if tipo == "Valor inválido":
            if "códigos_válidos_do_dicionário" in expr or "codigos_validos_do_dicionario" in expr:
                status = "precisa_revisao_manual"
                detalhe = "expressao contem placeholder de dominio"
            elif dominio_planilha and dominio_xml and set(dominio_planilha) == set(dominio_xml):
                status = "coerente_com_xml"
                detalhe = "dominio da planilha bate com qitems/combooptions do XML"
            elif dominio_planilha and dominio_xml:
                status = "diverge_do_xml"
                detalhe = "dominio da planilha difere do dominio XML"
            elif dominio_planilha and not dominio_xml:
                status = "sem_dominio_xml_extraido"
                detalhe = "dominio nao foi identificado em radio/check/combooption"
            else:
                status = "precisa_revisao_manual"
                detalhe = "nao foi possivel extrair dominio da expressao"

        elif "Completude" in tipo:
            if (tabela, variavel) in xml_obrigatorias:
                status = "possui_obrigatoriedade_xml"
                detalhe = "ha setoptional=false para a variavel no XML"
            else:
                status = "sem_obrigatoriedade_xml_direta"
                detalhe = "nao foi encontrado setoptional=false direto para a variavel"

        elif "fora do universo" in tipo.lower():
            status = "comparar_com_hide_clear"
            detalhe = "regra deve ser comparada com visible/show/hide_clear"

        comparacao.append({
            "ID_REGRA": regra["ID_REGRA"],
            "TABELA": tabela,
            "VARIAVEL_TECNICA": variavel,
            "TIPO_REGRA": tipo,
            "STATUS_COMPARACAO_XML": status,
            "DETALHE_COMPARACAO": detalhe,
            "DOMINIO_PLANILHA": "|".join(dominio_planilha),
            "DOMINIO_XML": "|".join(dominio_xml),
            "EXPRESSAO_PLANILHA": expr,
        })

    return comparacao


def main():
    garantir_pasta(OUTPUT_DIR)
    regras_planilha = carregar_regras_planilha()
    variaveis, qitems, eventos, acoes, dominios, qitem_para_var = extrair_xmls()
    regras_xml = extrair_regras_preenchimento_xml(qitem_para_var)
    comparacao = comparar_planilha_xml(regras_planilha, dominios, regras_xml)

    dominio_rows = []
    for modulo, por_var in sorted(dominios.items()):
        for variavel, valores in sorted(por_var.items()):
            dominio_rows.append({
                "modulo": modulo,
                "variavel": variavel,
                "dominio_xml": "|".join(sorted(valores)),
                "qtd_valores": len(valores),
            })

    resumo = [
        {"indicador": "arquivos_xml", "valor": len(XMLS_QUESTIONARIOS)},
        {"indicador": "variaveis_xml", "valor": len(variaveis)},
        {"indicador": "qitems_xml", "valor": len(qitems)},
        {"indicador": "eventos_xml", "valor": len(eventos)},
        {"indicador": "acoes_xml", "valor": len(acoes)},
        {"indicador": "variaveis_com_dominio_xml", "valor": len(dominio_rows)},
        {"indicador": "regras_preenchimento_xml", "valor": len(regras_xml)},
        {"indicador": "regras_planilha", "valor": len(regras_planilha)},
    ]

    status_counts = collections.Counter(row["STATUS_COMPARACAO_XML"] for row in comparacao)
    for status, total in sorted(status_counts.items()):
        resumo.append({"indicador": f"comparacao_{status}", "valor": total})

    escrever_csv(OUTPUT_DIR / "xml_variaveis.csv", variaveis, [
        "modulo", "variavel", "question", "descricao", "tipo_xml", "tamanho_xml",
        "decimal_xml", "ordem_xml", "arquivo_xml"
    ])
    escrever_csv(OUTPUT_DIR / "xml_qitems.csv", qitems, [
        "modulo", "question_id", "question_label", "question_title", "question_var",
        "question_next", "qitem_id", "qitem_type", "qitem_var", "qitem_value",
        "qitem_label", "qitem_title", "visible_inicial", "optional_inicial", "arquivo_xml"
    ])
    escrever_csv(OUTPUT_DIR / "xml_acoes.csv", acoes, [
        "modulo", "action", "target", "value", "variable", "prefix", "config", "arquivo_xml"
    ])
    escrever_csv(OUTPUT_DIR / "xml_dominios.csv", dominio_rows, [
        "modulo", "variavel", "dominio_xml", "qtd_valores"
    ])
    escrever_csv(OUTPUT_DIR / "xml_regras_preenchimento.csv", regras_xml, [
        "modulo", "tipo_regra_xml", "variavel_alvo", "qitem_alvo", "condicao_xml",
        "variaveis_condicao", "acao_xml", "arquivo_xml"
    ])
    escrever_csv(OUTPUT_DIR / "comparacao_regras_final_vs_xml.csv", comparacao, [
        "ID_REGRA", "TABELA", "VARIAVEL_TECNICA", "TIPO_REGRA", "STATUS_COMPARACAO_XML",
        "DETALHE_COMPARACAO", "DOMINIO_PLANILHA", "DOMINIO_XML", "EXPRESSAO_PLANILHA"
    ])
    escrever_csv(OUTPUT_DIR / "resumo_analise_xml_regras.csv", resumo, ["indicador", "valor"])

    print(f"Analise concluida: {OUTPUT_DIR}")
    for item in resumo:
        print(f"{item['indicador']}: {item['valor']}")


if __name__ == "__main__":
    main()
