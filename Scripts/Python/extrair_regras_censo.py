import xml.etree.ElementTree as ET
import pandas as pd
import os

def extrair_regras_xml(xml_path):
    tree = ET.parse(xml_path)
    root = tree.getroot()
    
    regras = []

    # Iterar sobre todos os blocos (para capturar a regra pai)
    for block in root.findall('.//block'):
        block_id = block.get('id', 'sem_id')
        
        # Tenta encontrar uma condição de preenchimento do bloco (o "Pai")
        # Ajuste o xpath caso o seu XML tenha namespace
        block_if = block.find('./if')
        cond_pai = block_if.get('expression') if block_if is not None else "TRUE"
        
        # Iterar sobre as questões dentro deste bloco
        for question in block.findall('.//question'):
            var_id = question.get('var')
            if not var_id: continue
            
            # Condição da própria pergunta (o "Filho")
            question_if = question.find('./if')
            cond_filho = question_if.get('expression') if question_if is not None else "TRUE"
            
            # Capturar eventos de salto (jumps) que funcionam como filtros
            event = question.find('./event')
            jump_dest = ""
            if event is not None:
                jump_dest = event.get('next', '')

            # Armazenar a regra consolidada
            regras.append({
                'variavel': var_id,
                'bloco_origem': block_id,
                'condicao_pai': cond_pai,
                'condicao_propria': cond_filho,
                'regra_final': f"({cond_pai}) AND ({cond_filho})",
                'salto_proximo': jump_dest
            })
            
    return pd.DataFrame(regras)

# --- Configuração ---
# Ajuste o caminho do seu arquivo XML aqui
caminho_xml = r"C:\Users\AI-TIC--03\Documents\Guine Buissau\Análise de dados\Documentação\XML\rgphgb_individuo.xml"
caminho_saida = r"C:\Users\AI-TIC--03\Documents\Guine Buissau\Análise de dados\output_plausibilidade_rgph4\01_regras_e_dicionarios\regras_individuo_processadas.csv"

# Execução
if os.path.exists(caminho_xml):
    df = extrair_regras_xml(caminho_xml)
    
    # Exportar para CSV
    df.to_csv(caminho_saida, index=False, sep=';', encoding='utf-8-sig')
    print(f"Sucesso! Regras extraídas para {len(df)} variáveis.")
    print(df.head())
else:
    print("Erro: Arquivo XML não encontrado.")