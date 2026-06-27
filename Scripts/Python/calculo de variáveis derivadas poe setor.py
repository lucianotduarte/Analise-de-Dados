from qgis.core import QgsField, edit
from qgis.PyQt.QtCore import QVariant

layer = iface.activeLayer()

layer.dataProvider().addAttributes([
    QgsField("Razao_POP", QVariant.Double),
    QgsField("Razao_AGR", QVariant.Double),
    QgsField("DIF_MMA", QVariant.Double)
])

layer.updateFields()

with edit(layer):
    for feat in layer.getFeatures():
        feat["Razao_POP"] = feat["entra qgis_Pessoas"] / feat["entra qgis_Pessoas Cart"]
        feat["Razao_AGR"] = feat["entra qgis_Agregados"] / feat["entra qgis_Agregados_Cart"]
        feat["DIF_MMA"] = feat["entra qgis_MMA_C"] - feat["entra qgis_MMA"]

        layer.updateFeature(feat)

layer.triggerRepaint()

print("Cálculo concluído.")