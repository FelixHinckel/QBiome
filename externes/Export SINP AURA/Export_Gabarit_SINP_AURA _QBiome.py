"""
Export Gabarit SINP AURA - QBiome
=================================
Script PyQGIS autonome à glisser dans la Toolbox QGIS (Scripts).
Lance une boîte de dialogue Qt permettant de sélectionner les couches
à exporter (Faune, Flore P, Flore L, Flore S) et de produire un CSV
au format du gabarit SINP AURA (70 colonnes Saisie_observations).

Département et commune résolus via WFS IGN Géoplateforme (bbox locale).

Version du module : voir EXPORT_VERSION (format <version QBiome>.<révision>).
"""

import os
import urllib.request
import urllib.parse
import json
import tempfile

from qgis.PyQt.QtWidgets import (
    QDialog, QVBoxLayout, QHBoxLayout, QGridLayout,
    QLabel, QLineEdit, QPushButton, QCheckBox,
    QGroupBox, QFileDialog, QMessageBox, QFrame,
    QRadioButton, QProgressBar, QApplication
)
from qgis.PyQt.QtCore import Qt
from qgis.PyQt.QtGui import QFont
from qgis.core import (
    QgsProject, QgsProcessingFeatureSourceDefinition,
    QgsVectorLayer, QgsRectangle, QgsCoordinateReferenceSystem
)
import processing


# Version de QBiome pour laquelle ce script a été écrit et testé
QBIOME_VERSION = "1.1 Anemone Palmata"

# Version du module d'export : <version QBiome>.<révision du module>
# (1.1.0 = première version du module pour QBiome 1.1 ; incrémenter le dernier chiffre à chaque modification)
EXPORT_VERSION = "1.1.1"


# ══════════════════════════════════════════════════════════════════════
# UTILITAIRES
# ══════════════════════════════════════════════════════════════════════

def get_layer_info(name):
    layers = QgsProject.instance().mapLayersByName(name)
    if not layers:
        return None, 0, 0
    l = layers[0]
    return l, l.featureCount(), l.selectedFeatureCount()


def get_communes_layer(layer_names, margin_m=2000, feedback_fn=None):
    """
    Charge les communes intersectant l'emprise des couches via WFS IGN.
    Retourne une QgsVectorLayer en mémoire (EPSG:2154) ou None si échec.
    """
    combined = QgsRectangle()
    for name in layer_names:
        layers = QgsProject.instance().mapLayersByName(name)
        if layers and layers[0].featureCount() > 0:
            combined.combineExtentWith(layers[0].extent())
    if combined.isEmpty():
        return None

    if feedback_fn:
        feedback_fn("Chargement des communes (WFS IGN)…")

    params = {
        "SERVICE": "WFS",
        "VERSION": "2.0.0",
        "REQUEST": "GetFeature",
        "TYPENAMES": "ADMINEXPRESS-COG-CARTO.LATEST:commune",
        "OUTPUTFORMAT": "application/json",
        "BBOX": (
            f"{combined.xMinimum()-margin_m},{combined.yMinimum()-margin_m},"
            f"{combined.xMaximum()+margin_m},{combined.yMaximum()+margin_m},EPSG:2154"
        ),
    }
    url = "https://data.geopf.fr/wfs/ows?" + urllib.parse.urlencode(params)

    try:
        with urllib.request.urlopen(url, timeout=15) as resp:
            geojson_str = resp.read().decode("utf-8")
    except Exception as e:
        if feedback_fn:
            feedback_fn(f"⚠ WFS IGN indisponible : {e}")
        return None

    data = json.loads(geojson_str)
    if not data.get("features"):
        return None

    if feedback_fn:
        feedback_fn(f"  → {len(data['features'])} commune(s) chargée(s)")

    # GeoJSON → fichier temp → couche OGR
    tmp_path = os.path.join(tempfile.gettempdir(), "communes_sinp_aura_tmp.geojson")
    with open(tmp_path, "w", encoding="utf-8") as f:
        json.dump(data, f)

    layer = QgsVectorLayer(tmp_path, "communes_sinp_aura", "ogr")
    if not layer.isValid():
        return None

    # Reprojeter en EPSG:2154
    result = processing.run("native:reprojectlayer", {
        "INPUT": layer,
        "TARGET_CRS": QgsCoordinateReferenceSystem("EPSG:2154"),
        "OUTPUT": "TEMPORARY_OUTPUT"
    })["OUTPUT"]

    del layer
    try:
        os.remove(tmp_path)
    except Exception:
        pass

    QgsProject.instance().addMapLayer(result, False)
    return result


# ══════════════════════════════════════════════════════════════════════
# MAPPINGS GABARIT SINP AURA
# ══════════════════════════════════════════════════════════════════════

def _expr(e):     return {"expression": e, "type": 10, "type_name": "text"}
def _expr_int(e): return {"expression": e, "type": 2,  "type_name": "integer"}
def _expr_dbl(e): return {"expression": e, "type": 6,  "type_name": "double precision"}
def _fixed(v):
    """Valeur texte fixe ; les apostrophes sont doublées pour l'expression QGIS."""
    return _expr("'" + str(v).replace("'", "''") + "'")
def _null():      return _expr("NULL")

# Les uuid QBiome sont préfixés par la couche : Faune{xxxxxxxx-...}, FloreP{...}
# → id_sinp_observation : UUID seul (format SINP)
# → identifiant_observation : identifiant QBiome complet (traçabilité)
UUID_PATTERN = "'[0-9a-fA-F]{8}-[0-9a-fA-F]{4}-[0-9a-fA-F]{4}-[0-9a-fA-F]{4}-[0-9a-fA-F]{12}'"
UUID_EXPR = f"regexp_substr(\"uuid\", {UUID_PATTERN})"

# Nouvel UUID (sans accolades), généré à chaque export pour chaque observation hors relevé
NOUVEL_UUID = "regexp_replace(uuid(), '[{}]', '')"

# ── Relevés (id_sinp_releve, code_perso_releve) ─────────────────────────────
# Faune : le passage est identifié par le couple Protocole (uuid) + Passage (numéro)
FAUNE_EN_PASSAGE = '"Protocole" IS NOT NULL AND "Passage" IS NOT NULL'
_FILTRE_PASSAGE = "\"Protocole\" = attribute(@parent, 'Protocole') AND \"Passage\" = attribute(@parent, 'Passage')"


def _passage_attr(champ):
    return f"aggregate('Passage', 'max', \"{champ}\", filter:={_FILTRE_PASSAGE})"


ID_SINP_RELEVE_FAUNE = (
    f"CASE WHEN {FAUNE_EN_PASSAGE} "
    f"THEN coalesce(regexp_substr({_passage_attr('uuid')}, {UUID_PATTERN}), {NOUVEL_UUID}) "
    f"ELSE {NOUVEL_UUID} END"
)
CODE_PERSO_RELEVE_FAUNE = f"CASE WHEN {FAUNE_EN_PASSAGE} THEN {_passage_attr('Nom')} END"

# Flore P : "Releve" contient l'uuid du relevé (Releve{…})
ID_SINP_RELEVE_FLORE_P = f"coalesce(regexp_substr(\"Releve\", {UUID_PATTERN}), {NOUVEL_UUID})"
CODE_PERSO_RELEVE_FLORE_P = "attribute(get_feature('Relevé', 'uuid', \"Releve\"), 'Nom')"


# Valeurs exportées : libellés des listes du gabarit SINP AURA (colonne « libellé »
# de Nomenclatures_observations), sauf abondance_phyto qui attend les codes.

# Unité QBiome → objet_denombrement (libellé)
OBJET_DENOMBREMENT_FLORE = """CASE
  WHEN "Unite" IN ('Pied','Individu','Rosette','Buisson','Carpophore') THEN 'Individu'
  WHEN "Unite" = 'Inflorescence' THEN 'Hampe florale'
  WHEN "Unite" IN ('Tige','Fronde') THEN 'Tige'
  WHEN "Unite" = 'Touffe' THEN 'Touffe'
  WHEN "Unite" = 'm²' THEN 'Surface'
  ELSE 'Ne Sait Pas'
END"""

# Méthode d'observation (faune) : stade, code atlas, comportement, puis protocole
METHODE_OBSERVATION_FAUNE = """CASE
  WHEN "Stade" = 'Exuvie' THEN 'Exuvie'
  WHEN "Stade" = 'Nid' OR "Atlas" = '11' THEN 'Nid/Gîte'
  WHEN "Stade" = 'Mue' THEN 'Mues'
  WHEN "Comp" IN ('Chant', 'Cri', 'Stridule') OR "Atlas" IN ('2', '7') THEN 'Entendu'
  WHEN "Comp" = 'Crottes' THEN 'Fèces/Guano/Epreintes'
  WHEN "Comp" = 'Restes alimentaires' THEN 'Restes de repas'
  WHEN "Comp" = 'Terrier' THEN 'Galerie/terrier'
  WHEN "Comp" IN ('Empreintes', 'Coulée') THEN 'Empreintes'
  WHEN "Comp" IN ('Trou émergence', 'Indice de présence') THEN 'Autre'
  WHEN attribute(get_feature('Protocole', 'uuid', "Protocole"), 'Type') = 'Enregistreur chiro' THEN 'Ultrasons'
  ELSE 'Vu'
END"""

# Statut biologique (faune) : atlas probable/certain, comportement, migration, puis atlas possible
STATUT_BIOLOGIQUE_FAUNE = """CASE
  WHEN "Atlas" IN ('3','4','5','6','7','8','9','10','11','12','13','14','15','16','40','50') THEN 'Reproduction'
  WHEN "Comp" IN ('Nidification', 'Accouplement', 'En ponte') THEN 'Reproduction'
  WHEN "Migr" = 'Oui' OR "Comp" = 'En migration' THEN 'Halte migratoire'
  WHEN "Comp" IN ('Alimentation', 'Chasse', 'En chasse', 'Butine') THEN 'Chasse / alimentation'
  WHEN "Atlas" IN ('1','2','30') THEN 'Non Déterminé'
  ELSE 'Non renseigné'
END"""

# Statut biologique (flore) : phénologie
STATUT_BIOLOGIQUE_FLORE = """CASE
  WHEN "Phen" IN ('Végétatif', 'Bourgeons') THEN 'Végétatif'
  WHEN "Phen" IN ('En fleur', 'En fruit') THEN 'Reproduction'
  ELSE 'Non renseigné'
END"""

# Stade de vie : codes INPN de la table Stade → libellés du gabarit (nomenclature complète)
STADE_VIE_LIBELLES = {
    0: "Inconnu", 1: "Indéterminé", 2: "Adulte", 3: "Juvénile", 4: "Immature",
    5: "Sub-adulte", 6: "Larve", 7: "Chenille", 8: "Têtard", 9: "Œuf", 10: "Mue",
    11: "Exuvie", 12: "Chrysalide", 13: "Nymphe", 14: "Pupe", 15: "Imago",
    16: "Sub-imago", 17: "Alevin", 18: "Germination", 19: "Fané", 20: "Graine",
    21: "Thalle, protothalle", 22: "Tubercule", 23: "Bulbe", 24: "Rhizome",
    25: "Emergent", 26: "Post-Larve", 27: "Fruit", 103: "Plantule", 106: "En bouton",
    107: "Début de floraison", 108: "Pleine floraison", 110: "Début de fructification",
    111: "Pleine fructification", 112: "Sénescent", 113: "Mort",
    114: "Fin de fructification", 115: "Sporulant", 116: "Débourrant",
    117: "Stade végétatif",
}


def _code_to_label_expr(mapping, code_expr):
    """Expression QGIS : map_get(map('code','libellé',…), to_string(to_int(code)))."""
    pairs = ", ".join(
        "'{}','{}'".format(k, v.replace("'", "''")) for k, v in mapping.items()
    )
    return f"map_get(map({pairs}), to_string(to_int({code_expr})))"


STADE_VIE_FAUNE = _code_to_label_expr(
    STADE_VIE_LIBELLES,
    "attribute(get_feature('Stade', 'Stade', \"Stade\"), 'INPN')",
)

# Comportement : codes INPN de la table Comportement → libellés du gabarit
COMPORTEMENT_LIBELLES = {
    0: "Inconnu", 1: "Non renseigné", 2: "Echouage", 3: "Dortoir", 4: "Migration",
    5: "Construction de toile", 6: "Halte migratoire", 7: "Swarming",
    8: "Chasse/alimentation", 9: "Hivernage", 10: "Passage en vol", 11: "Erratique",
    12: "Sédentaire", 13: "Estivage", 14: "Nourrissage des jeunes", 15: "Posé",
    16: "Déplacement", 17: "Repos", 18: "Chant", 19: "Accouplement",
    20: "Cœur copulatoire", 21: "Tandem", 22: "Territorial", 23: "Pond",
}

COMPORTEMENT_FAUNE = _code_to_label_expr(
    COMPORTEMENT_LIBELLES,
    "attribute(get_feature('Comportement', 'Comportement', \"Comp\"), 'INPN')",
)

# Stade de vie (flore) : phénologie → stades CBN
STADE_VIE_FLORE = """CASE
  WHEN "Phen" = 'Végétatif' THEN 'Stade végétatif'
  WHEN "Phen" = 'En fleur' THEN 'Pleine floraison'
  WHEN "Phen" = 'En fruit' THEN 'Pleine fructification'
  WHEN "Phen" = 'Bourgeons' THEN 'En bouton'
  WHEN "Phen" = 'Sec' THEN 'Fané'
  ELSE NULL
END"""

# Indice d'abondance-dominance : '+' → 'P' (peu abondant), '0' hors liste du gabarit → NULL
ABONDANCE_PHYTO = """CASE
  WHEN "Rec_ph" = '+' THEN 'P'
  WHEN "Rec_ph" = '0' THEN NULL
  ELSE "Rec_ph"
END"""


def _override(mapping, name, expression, ftype=None):
    """Remplace l'expression (et éventuellement le type) d'un champ du mapping."""
    for e in mapping:
        if e["name"] == name:
            e["expression"] = expression
            if ftype is not None:
                e["type"] = ftype
            break
    return mapping


def build_mapping_faune(jdd, communes_id=None):
    dept_expr = (f"array_first(overlay_intersects('{communes_id}', \"code_insee_du_departement\"))"
                 if communes_id else "NULL")
    com_expr  = (f"array_first(overlay_intersects('{communes_id}', \"code_insee\"))"
                 if communes_id else "NULL")
    return [
        {**_fixed(jdd),    "name": "nom_jdd"},
        {**_expr(ID_SINP_RELEVE_FAUNE), "name": "id_sinp_releve"},
        {**_null(),        "name": "identifiant_releve"},
        {**_expr(CODE_PERSO_RELEVE_FAUNE), "name": "code_perso_releve"},
        {**_expr(UUID_EXPR), "name": "id_sinp_observation"},
        {**_expr('"uuid"'), "name": "identifiant_observation"},
        {**_expr(dept_expr),"name": "departement"},
        {**_expr(com_expr), "name": "commune"},
        {**_null(),        "name": "lieu_dit"},
        {**_fixed("RGF93/Lambert-93"), "name": "sys_coord"},
        {**_expr("'2154'"),"name": "SRID"},
        {**_expr("geom_to_wkt($geometry)"), "name": "localisation_wkt"},
        {**_expr_dbl("CASE WHEN geometry_type($geometry)='Point' THEN x($geometry) ELSE NULL END"), "name": "coord_x"},
        {**_expr_dbl("CASE WHEN geometry_type($geometry)='Point' THEN y($geometry) ELSE NULL END"), "name": "coord_y"},
        {**_expr_dbl('"Precis"'), "name": "precision"},
        {**_fixed("Stationnel"), "name": "nature_objet"},
        {**_expr_dbl('"Alt"'), "name": "alti_min"},
        {**_expr_dbl('"Alt"'), "name": "alti_max"},
        {**_null(),        "name": "pente"},
        {**_null(),        "name": "exposition"},
        {**_null(),        "name": "comm_geol"},
        {**_null(),        "name": "milieu"},
        {**_expr('"Obs"'), "name": "observateurs"},
        {**_expr("format_date(\"Date\",'yyyy-MM-dd')"), "name": "date_debut"},
        {**_expr("format_date(\"Date\",'yyyy-MM-dd')"), "name": "date_fin"},
        {**_null(),        "name": "comm_context"},
        {**_expr(f"CASE WHEN {FAUNE_EN_PASSAGE} THEN 'Passage' ELSE 'Observations' END"), "name": "type_regroupement"},
        {**_null(),        "name": "meth_regroupement"},
        {**_expr_dbl("NULL"), "name": "surface"},
        {**_null(),        "name": "strate_vegetation"},
        {**_null(),        "name": "hauteur_strate"},
        {**_null(),        "name": "recouvrement_strate"},
        {**_null(),        "name": "cdhab"},
        {**_null(),        "name": "cdhab_v"},
        {**_null(),        "name": "code_eur"},
        {**_null(),        "name": "code_eunis"},
        {**_null(),        "name": "code_cahab"},
        {**_null(),        "name": "code_cb"},
        {**_null(),        "name": "id_microhab"},
        {**_fixed("Animalia"), "name": "regne"},
        {**_expr("attribute(get_feature('Liste','Nom',\"Nom\"),'LB_NOM')"), "name": "nom_cite"},
        {**_expr("attribute(get_feature('Liste','Nom',\"Nom\"),'CD_REF')"),    "name": "cd_nom"},
        {**_null(),        "name": "abondance_phyto"},
        {**_null(),        "name": "sociabilite"},
        {**_expr("CASE WHEN \"Sexe\" IN ('Mâle','Femelle','Indéterminé') THEN \"Sexe\" ELSE 'Inconnu' END"), "name": "sexe"},
        {**_fixed("Sauvage"), "name": "naturalite"},
        {**_expr('"Com"'), "name": "comm_description"},
        {**_fixed("Présent"), "name": "statut_observation"},
        {**_fixed("Individu"), "name": "objet_denombrement"},
        {**_fixed("Compté"), "name": "type_denombrement"},
        {**_expr_int('"Nombre"'), "name": "nombre_min"},
        {**_expr_int('"Nombre"'), "name": "nombre_max"},
        {**_fixed("Terrain"), "name": "statut_source"},
        {**_null(),        "name": "reference_biblio"},
        {**_null(),        "name": "page"},
        {**_fixed("Non"),  "name": "preuve_existence"},
        {**_null(),        "name": "preuve_numerique"},
        {**_null(),        "name": "preuve_non_numerique"},
        {**_null(),        "name": "nom_collection"},
        {**_null(),        "name": "ref_collection"},
        {**_expr('"Obs"'), "name": "determinateur"},
        {**_expr("CASE WHEN \"Doute\"='Oui' THEN 'Douteux' ELSE 'Certain - très probable' END"), "name": "niv_val"},
        {**_null(),        "name": "niveau_diffusion"},
        {**_null(),        "name": "floutage_dee"},
        {**_expr(METHODE_OBSERVATION_FAUNE), "name": "methode_observation"},
        {**_expr("CASE WHEN \"Comp\"='Mort' THEN 'Trouvé mort' ELSE 'Observé vivant' END"), "name": "etat_biologique"},
        {**_expr(STATUT_BIOLOGIQUE_FAUNE), "name": "statut_biologique"},
        {**_expr(STADE_VIE_FAUNE), "name": "stade_vie"},
        {**_null(),        "name": "methode_determination"},
        {**_expr(COMPORTEMENT_FAUNE), "name": "comportement"},
    ]


def build_mapping_flore(jdd, communes_id=None, type_regroupement_expr=None):
    dept_expr = (f"array_first(overlay_intersects('{communes_id}', \"code_insee_du_departement\"))"
                 if communes_id else "NULL")
    com_expr  = (f"array_first(overlay_intersects('{communes_id}', \"code_insee\"))"
                 if communes_id else "NULL")
    trg = type_regroupement_expr or "CASE WHEN \"Releve\" IS NOT NULL AND \"Releve\" != '' THEN 'Relevé' ELSE 'Observations' END"
    return [
        {**_fixed(jdd),    "name": "nom_jdd"},
        {**_expr(NOUVEL_UUID), "name": "id_sinp_releve"},
        {**_null(),        "name": "identifiant_releve"},
        {**_null(),        "name": "code_perso_releve"},
        {**_expr(UUID_EXPR), "name": "id_sinp_observation"},
        {**_expr('"uuid"'), "name": "identifiant_observation"},
        {**_expr(dept_expr),"name": "departement"},
        {**_expr(com_expr), "name": "commune"},
        {**_null(),        "name": "lieu_dit"},
        {**_fixed("RGF93/Lambert-93"), "name": "sys_coord"},
        {**_expr("'2154'"),"name": "SRID"},
        {**_expr("geom_to_wkt($geometry)"), "name": "localisation_wkt"},
        {**_expr_dbl("CASE WHEN geometry_type($geometry)='Point' THEN x($geometry) ELSE NULL END"), "name": "coord_x"},
        {**_expr_dbl("CASE WHEN geometry_type($geometry)='Point' THEN y($geometry) ELSE NULL END"), "name": "coord_y"},
        {**_expr_dbl('"Precis"'), "name": "precision"},
        {**_fixed("Stationnel"), "name": "nature_objet"},
        {**_expr_dbl('"Alt"'), "name": "alti_min"},
        {**_expr_dbl('"Alt"'), "name": "alti_max"},
        {**_null(),        "name": "pente"},
        {**_null(),        "name": "exposition"},
        {**_null(),        "name": "comm_geol"},
        {**_expr("attribute(get_feature('Typologie','uuid',\"Hab\"),'Nom')"), "name": "milieu"},
        {**_expr('"Obs"'), "name": "observateurs"},
        {**_expr("format_date(\"Date\",'yyyy-MM-dd')"), "name": "date_debut"},
        {**_expr("format_date(\"Date\",'yyyy-MM-dd')"), "name": "date_fin"},
        {**_null(),        "name": "comm_context"},
        {**_expr(trg),     "name": "type_regroupement"},
        {**_null(),        "name": "meth_regroupement"},
        {**_expr_dbl("NULL"), "name": "surface"},
        {**_null(),        "name": "strate_vegetation"},
        {**_null(),        "name": "hauteur_strate"},
        {**_null(),        "name": "recouvrement_strate"},
        {**_null(),        "name": "cdhab"},
        {**_null(),        "name": "cdhab_v"},
        {**_null(),        "name": "code_eur"},
        {**_null(),        "name": "code_eunis"},
        {**_null(),        "name": "code_cahab"},
        {**_null(),        "name": "code_cb"},
        {**_null(),        "name": "id_microhab"},
        {**_fixed("Plantae"), "name": "regne"},
        {**_expr("attribute(get_feature('Liste','Nom',\"Nom\"),'LB_NOM')"), "name": "nom_cite"},
        {**_expr("attribute(get_feature('Liste','Nom',\"Nom\"),'CD_REF')"),    "name": "cd_nom"},
        {**_expr(ABONDANCE_PHYTO), "name": "abondance_phyto"},
        {**_null(),        "name": "sociabilite"},
        {**_null(),        "name": "sexe"},
        {**_fixed("Sauvage"), "name": "naturalite"},
        {**_expr('"Com"'), "name": "comm_description"},
        {**_fixed("Présent"), "name": "statut_observation"},
        {**_expr(OBJET_DENOMBREMENT_FLORE), "name": "objet_denombrement"},
        {**_expr("CASE WHEN \"Den\"='Précis' THEN 'Compté' WHEN \"Den\"='Estimé' THEN 'Estimé' ELSE 'Ne sait pas' END"), "name": "type_denombrement"},
        {**_expr_int('"Nombre"'), "name": "nombre_min"},
        {**_expr_int('"Nombre"'), "name": "nombre_max"},
        {**_fixed("Terrain"), "name": "statut_source"},
        {**_null(),        "name": "reference_biblio"},
        {**_null(),        "name": "page"},
        {**_fixed("Non"),  "name": "preuve_existence"},
        {**_null(),        "name": "preuve_numerique"},
        {**_null(),        "name": "preuve_non_numerique"},
        {**_null(),        "name": "nom_collection"},
        {**_null(),        "name": "ref_collection"},
        {**_expr('"Obs"'), "name": "determinateur"},
        {**_expr("CASE WHEN \"Doute\"='Oui' THEN 'Douteux' ELSE 'Certain - très probable' END"), "name": "niv_val"},
        {**_null(),        "name": "niveau_diffusion"},
        {**_null(),        "name": "floutage_dee"},
        {**_fixed("Vu"),   "name": "methode_observation"},
        {**_fixed("Observé vivant"), "name": "etat_biologique"},
        {**_expr(STATUT_BIOLOGIQUE_FLORE), "name": "statut_biologique"},
        {**_expr(STADE_VIE_FLORE), "name": "stade_vie"},
        {**_null(),        "name": "methode_determination"},
        {**_null(),        "name": "comportement"},
    ]


def build_mapping_flore_p(jdd, communes_id=None):
    mapping = build_mapping_flore(jdd, communes_id)
    _override(mapping, "id_sinp_releve", ID_SINP_RELEVE_FLORE_P)
    _override(mapping, "code_perso_releve", CODE_PERSO_RELEVE_FLORE_P)
    return mapping


def build_mapping_flore_l(jdd, communes_id=None):
    mapping = build_mapping_flore(jdd, communes_id, "'Observations'")
    _override(mapping, "abondance_phyto", "NULL")   # Rec_ph renseigné seulement en Flore P
    return mapping


def build_mapping_flore_s(jdd, communes_id=None):
    mapping = build_mapping_flore(jdd, communes_id, "'Observations'")
    _override(mapping, "surface", '"Surface"', 6)
    _override(mapping, "abondance_phyto", "NULL")   # Rec_ph renseigné seulement en Flore P
    return mapping


# ══════════════════════════════════════════════════════════════════════
# LOGIQUE D'EXPORT
# ══════════════════════════════════════════════════════════════════════

def get_processing_input(layer, only_selected):
    if only_selected and layer.selectedFeatureCount() > 0:
        return QgsProcessingFeatureSourceDefinition(layer.id(), True)
    return layer


def refactor_layer(layer, only_selected, mapping, feedback_fn=None):
    if feedback_fn:
        feedback_fn(f"Traitement de {layer.name()}…")
    inp = get_processing_input(layer, only_selected)
    result = processing.run("native:refactorfields", {
        "INPUT": inp,
        "FIELDS_MAPPING": mapping,
        "OUTPUT": "TEMPORARY_OUTPUT"
    })["OUTPUT"]
    table = processing.run("native:dropgeometries", {
        "INPUT": result,
        "OUTPUT": "TEMPORARY_OUTPUT"
    })["OUTPUT"]
    if feedback_fn:
        feedback_fn(f"Traitement de {layer.name()}… {table.featureCount()} entité(s)")
    return table


def merge_and_export(tables, output_path, feedback_fn=None):
    if feedback_fn:
        feedback_fn("Fusion et export CSV…")
    merged = tables[0] if len(tables) == 1 else processing.run("native:mergevectorlayers", {
        "LAYERS": tables, "CRS": None, "OUTPUT": "TEMPORARY_OUTPUT"
    })["OUTPUT"]
    # Supprimer les champs parasites ajoutés par mergevectorlayers
    if len(tables) > 1:
        fields_to_drop = [
            merged.fields().indexFromName(n)
            for n in ("layer", "path")
            if merged.fields().indexFromName(n) >= 0
        ]
        if fields_to_drop:
            merged = processing.run("native:deletecolumn", {
                "INPUT": merged,
                "COLUMN": ["layer", "path"],
                "OUTPUT": "TEMPORARY_OUTPUT"
            })["OUTPUT"]

    processing.run("native:savefeatures", {
        "INPUT": merged,
        "OUTPUT": output_path,
        "LAYER_OPTIONS": "SEPARATOR=SEMICOLON"
    })
    return merged.featureCount()


def run_export(params, feedback_fn=None):
    """
    params = {
        'jdd'          : str
        'layers'       : list[str]
        'only_selected': bool
        'output'       : str
    }
    """
    tables, errors = [], []
    communes_layer = None
    communes_id = None

    # Chargement WFS communes
    try:
        communes_layer = get_communes_layer(params["layers"], feedback_fn=feedback_fn)
        if communes_layer:
            communes_id = communes_layer.id()
        else:
            errors.append("WFS IGN indisponible — département/commune non renseignés.")
    except Exception as e:
        errors.append(f"WFS IGN erreur : {e}")

    mapping_builders = {
        "Faune":   lambda: build_mapping_faune(params["jdd"], communes_id),
        "Flore P": lambda: build_mapping_flore_p(params["jdd"], communes_id),
        "Flore L": lambda: build_mapping_flore_l(params["jdd"], communes_id),
        "Flore S": lambda: build_mapping_flore_s(params["jdd"], communes_id),
    }

    for layer_name in params["layers"]:
        layers = QgsProject.instance().mapLayersByName(layer_name)
        if not layers:
            errors.append(f"Couche introuvable : {layer_name}"); continue
        builder = mapping_builders.get(layer_name)
        if not builder:
            errors.append(f"Pas de mapping pour : {layer_name}"); continue
        try:
            table = refactor_layer(layers[0], params["only_selected"], builder(), feedback_fn)
            if table.featureCount() > 0:
                tables.append(table)
            elif feedback_fn:
                feedback_fn(f"⚠ {layer_name} : aucune entité, ignorée.")
        except Exception as e:
            errors.append(f"Erreur sur {layer_name} : {e}")

    # Nettoyage couche communes temporaire
    if communes_layer:
        QgsProject.instance().removeMapLayer(communes_id)

    if not tables:
        return False, "Aucune entité à exporter.", errors

    total = merge_and_export(tables, params["output"], feedback_fn)
    return True, total, errors


# ══════════════════════════════════════════════════════════════════════
# BOÎTE DE DIALOGUE
# ══════════════════════════════════════════════════════════════════════

class ExportSinpAuraDialog(QDialog):

    LAYER_DEFS = [
        ("Faune",   "Faune"),
        ("Flore P", "Flore P"),
        ("Flore L", "Flore L"),
        ("Flore S", "Flore S"),
    ]

    def __init__(self, parent=None):
        super().__init__(parent)
        self.setWindowTitle("Export Gabarit SINP AURA")
        self.setMinimumWidth(440)
        self.setModal(True)
        self._project_dir = QgsProject.instance().absolutePath()
        self._build_ui()

    def _build_ui(self):
        root = QVBoxLayout(self)
        root.setSpacing(14)
        root.setContentsMargins(16, 16, 16, 16)

        lay_title = QHBoxLayout()
        lay_title.setSpacing(8)
        title = QLabel("Export Gabarit SINP AURA")
        f = QFont(); f.setPointSize(13); f.setBold(True); title.setFont(f)
        lbl_export_version = QLabel(f"v{EXPORT_VERSION}")
        lbl_export_version.setStyleSheet("color: gray; font-size: 8pt;")
        lay_title.addWidget(title, 0, Qt.AlignBottom)
        lay_title.addWidget(lbl_export_version, 0, Qt.AlignBottom)
        lay_title.addStretch()
        root.addLayout(lay_title)
        sep = QFrame(); sep.setFrameShape(QFrame.HLine); sep.setFrameShadow(QFrame.Sunken)
        root.addWidget(sep)

        grp_jdd = QGroupBox("Jeu de données")
        lay_jdd = QVBoxLayout(grp_jdd)
        lay_jdd.addWidget(QLabel("Nom du jeu de données :"))
        self.input_jdd = QLineEdit()
        self.input_jdd.setPlaceholderText("Ex : Inventaire_Faune_Flore_2025")
        self.input_jdd.textChanged.connect(self._validate)
        lay_jdd.addWidget(self.input_jdd)
        root.addWidget(grp_jdd)

        grp_layers = QGroupBox("Couches à exporter")
        lay_layers = QGridLayout(grp_layers)
        lay_layers.setColumnStretch(1, 1)
        lay_layers.setHorizontalSpacing(12)
        lay_layers.setVerticalSpacing(8)
        for col, txt in enumerate(["", "Couche", "Total", "Sélection"]):
            lbl = QLabel(f"<b>{txt}</b>")
            lbl.setAlignment(Qt.AlignLeft if col == 1 else Qt.AlignCenter)
            lay_layers.addWidget(lbl, 0, col)

        self.checkboxes, self.layer_infos = {}, {}
        for row, (key, name) in enumerate(self.LAYER_DEFS, start=1):
            layer, total, selected = get_layer_info(name)
            available = layer is not None
            self.layer_infos[key] = (layer, total, selected)
            cb = QCheckBox(); cb.setChecked(available); cb.setEnabled(available)
            cb.stateChanged.connect(self._validate); self.checkboxes[key] = cb
            ln = QLabel(name)
            lt = QLabel(str(total) if available else "—"); lt.setAlignment(Qt.AlignCenter)
            ls = QLabel(str(selected) if available else "—"); ls.setAlignment(Qt.AlignCenter)
            if available and selected == 0: ls.setStyleSheet("color: gray;")
            if not available:
                for w in (ln, lt, ls): w.setStyleSheet("color: gray;")
            lay_layers.addWidget(cb, row, 0, Qt.AlignCenter)
            lay_layers.addWidget(ln, row, 1)
            lay_layers.addWidget(lt, row, 2)
            lay_layers.addWidget(ls, row, 3)
        root.addWidget(grp_layers)

        grp_mode = QGroupBox("Mode d'export")
        lay_mode = QVBoxLayout(grp_mode)
        self.radio_all = QRadioButton("Toutes les entités")
        self.radio_sel = QRadioButton("Entités sélectionnées uniquement")
        self.radio_all.setChecked(True)
        self.radio_sel.setEnabled(any(s > 0 for _, (_, _, s) in self.layer_infos.items()))
        self.radio_all.toggled.connect(self._validate)
        lay_mode.addWidget(self.radio_all); lay_mode.addWidget(self.radio_sel)
        root.addWidget(grp_mode)

        grp_out = QGroupBox("Fichier de sortie")
        lay_out = QHBoxLayout(grp_out)
        self.input_path = QLineEdit()
        self.input_path.setPlaceholderText("Chemin du fichier CSV…")
        self.input_path.textChanged.connect(self._validate)
        btn_browse = QPushButton("…"); btn_browse.setFixedWidth(32)
        btn_browse.clicked.connect(self._browse)
        lay_out.addWidget(self.input_path); lay_out.addWidget(btn_browse)
        root.addWidget(grp_out)

        self.progress = QProgressBar(); self.progress.setRange(0, 0); self.progress.hide()
        root.addWidget(self.progress)
        self.lbl_status = QLabel(""); self.lbl_status.setAlignment(Qt.AlignCenter); self.lbl_status.hide()
        root.addWidget(self.lbl_status)

        lay_btn = QHBoxLayout(); lay_btn.addStretch()
        self.btn_cancel = QPushButton("Annuler"); self.btn_cancel.clicked.connect(self.reject)
        self.btn_ok = QPushButton("Exporter"); self.btn_ok.setEnabled(False)
        self.btn_ok.setDefault(True); self.btn_ok.clicked.connect(self._on_export)
        lay_btn.addWidget(self.btn_cancel); lay_btn.addWidget(self.btn_ok)
        root.addLayout(lay_btn)

        lbl_version = QLabel(f"QBiome {QBIOME_VERSION}")
        lbl_version.setAlignment(Qt.AlignCenter)
        lbl_version.setStyleSheet("color: gray; font-size: 8pt;")
        root.addWidget(lbl_version)

    def _browse(self):
        default = os.path.join(self._project_dir, "Export_SINP_AURA.csv")
        path, _ = QFileDialog.getSaveFileName(
            self, "Enregistrer le CSV", default, "Fichiers CSV (*.csv)"
        )
        if path:
            if not path.lower().endswith(".csv"): path += ".csv"
            self.input_path.setText(path)

    def _validate(self):
        jdd_ok    = bool(self.input_jdd.text().strip())
        path_ok   = bool(self.input_path.text().strip())
        layers_ok = any(cb.isChecked() for cb in self.checkboxes.values())
        sel_ok    = (not self.radio_sel.isChecked()) or any(
            self.layer_infos[k][2] > 0 for k, cb in self.checkboxes.items() if cb.isChecked())
        self.btn_ok.setEnabled(jdd_ok and path_ok and layers_ok and sel_ok)

    def _feedback(self, msg):
        self.lbl_status.setText(msg); QApplication.processEvents()

    def _on_export(self):
        self.btn_ok.setEnabled(False); self.btn_cancel.setEnabled(False)
        self.progress.show(); self.lbl_status.show()
        params = self.get_params()
        try:
            ok, result, errors = run_export(params, feedback_fn=self._feedback)
        except Exception as e:
            QMessageBox.critical(self, "Erreur", f"Erreur inattendue :\n{e}")
            self._reset_ui(); return
        self.progress.hide()
        if errors:
            QMessageBox.warning(self, "Avertissements", "\n".join(errors))
        if ok:
            self.lbl_status.setText(f"✓ {result} entité(s) exportée(s)")
            QMessageBox.information(
                self, "Export terminé",
                f"{result} entité(s) exportée(s) vers :\n{params['output']}\n\n"
                "Cet export a été réalisé automatiquement à partir des données QBiome. "
                "Il est important de vérifier les données et d'ajouter les informations absentes."
            )
            self.accept()
        else:
            QMessageBox.warning(self, "Export vide", result)
            self._reset_ui()

    def _reset_ui(self):
        self.btn_ok.setEnabled(True); self.btn_cancel.setEnabled(True)
        self.progress.hide(); self.lbl_status.hide()

    def get_params(self):
        return {
            "jdd":           self.input_jdd.text().strip(),
            "layers":        [k for k, cb in self.checkboxes.items() if cb.isChecked()],
            "only_selected": self.radio_sel.isChecked(),
            "output":        self.input_path.text().strip(),
        }


# ══════════════════════════════════════════════════════════════════════
# POINT D'ENTRÉE
# ══════════════════════════════════════════════════════════════════════

dlg = ExportSinpAuraDialog()
dlg.show()