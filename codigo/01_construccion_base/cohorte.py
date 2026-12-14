"""
Fase 1 — Construcción de la cohorte analítica.
Reperfusión del ACV isquémico en la red pública chilena, GRD FONASA 2019–2025.

Entrada: anual/i63_{año}.parquet, anual/enlace_{año}.parquet, anual/cortes_{año}.csv
         (generados por extraer.py desde las bases GRD públicas de FONASA).
Salida:  out/base_analitica_acv_2019_2025.csv, out/flujo_cohorte.csv

Decisiones de diseño:
 D1 Se incluyen ingresos por traslado; egresos enlazables del mismo paciente se fusionan en un episodio.
 D2 Outlier superior = estada > P75 + 1,5·RIC del GRD en el año (todos los egresos de la base).
 D3 Edad ≥18 exacta en 2019–2024; en 2025 (solo tramos de 5 años) se exige tramo ≥20.
 D4 Edad en el modelo como grupos: <45, 45–54, 55–64, 65–74, 75–84, ≥85.
 D5 Macrozonas: Norte (Arica–Coquimbo), Centro (Valparaíso, O'Higgins, Maule), Metropolitana,
    Sur (Ñuble–Los Lagos), Austral (Aysén, Magallanes). Asignadas por servicio de salud de residencia.
 D6 Charlson (Quan 2005) sin enfermedad cerebrovascular ni hemiplejia.
 D9 subregistro_tl_hosp marca hospital-años con >=100 episodios y trombólisis <2% (sensibilidad).
"""
import pandas as pd, numpy as np, re, os
# Carpeta de trabajo: variable de entorno GRD_WORK (por defecto ./work)
WORK = os.environ.get('GRD_WORK', 'work')
A = os.path.join(WORK, 'anual') + '/'; O = os.path.join(WORK, 'out') + '/'
os.makedirs(O, exist_ok=True)
YEARS = range(2019, 2026)
PC = [f'PROCEDIMIENTO{i}' for i in range(1, 31)]
DX2 = [f'DIAGNOSTICO{i}' for i in range(2, 36)]
flujo = []
def paso(t, n, nota=''): flujo.append({'paso': t, 'n': int(n), 'nota': nota}); print(f'{t:70s} {n:>9,}')

# ---------- 0. Totales ----------
tot = {y: len(pd.read_parquet(A + f'enlace_{y}.parquet', columns=['anio'])) for y in YEARS}
paso('Egresos totales en bases GRD 2019–2025', sum(tot.values()), '; '.join(f'{y}: {n}' for y, n in tot.items()))

s = pd.concat([pd.read_parquet(A + f'i63_{y}.parquet') for y in YEARS], ignore_index=True)
s['anio'] = s.anio.astype(int)
s['row'] = np.arange(len(s))
paso('Diagnóstico principal I63', len(s))

s = s[s.DIAGNOSTICO1 != 'I63.6']
paso('Excluye I63.6 (trombosis venosa cerebral)', len(s))

# ---------- Edad ----------
fi = pd.to_datetime(s.FECHA_INGRESO, errors='coerce'); fn = pd.to_datetime(s.FECHA_NACIMIENTO, errors='coerce')
s['edad'] = np.floor((fi - fn).dt.days / 365.25)
s.loc[(s.edad < 0) | (s.edad > 110), 'edad'] = np.nan
tr_low = pd.to_numeric(s.TRAMO_EDAD.str.extract(r'\[(\d+)')[0], errors='coerce')
s['tramo_inf'] = np.where(s.anio == 2025, tr_low, np.floor(s.edad / 5) * 5)
adulto = np.where(s.anio == 2025, s.tramo_inf >= 20, s.edad >= 18)
n_sin_edad = int(s.tramo_inf.isna().sum())
s = s[adulto]
paso('Edad ≥18 años (2025: tramo ≥20)', len(s), f'excluye menores y {n_sin_edad} sin edad válida')
s['grupo_edad'] = pd.cut(s.tramo_inf, [0, 45, 55, 65, 75, 85, 200], right=False,
                         labels=['<45', '45-54', '55-64', '65-74', '75-84', '>=85']).astype(str)

# ---------- Residencia ----------
s = s[~s.SERVICIO_SALUD.isin(['', 'IGNORADO', 'DESCONOCIDO', 'NO APLICA'])]
paso('Servicio de salud de residencia conocido', len(s))
s = s[s.SEXO.isin(['HOMBRE', 'MUJER'])]
paso('Sexo registrado (hombre/mujer)', len(s))

# ---------- Enlace de episodios (D1) ----------
e = pd.concat([pd.read_parquet(A + f'enlace_{y}.parquet') for y in YEARS], ignore_index=True)
e['anio'] = e.anio.astype(int)
e['nac'] = np.where(e.FECHA_NACIMIENTO != '', e.FECHA_NACIMIENTO, 'T' + e.TRAMO_EDAD)
e['esquema'] = np.where(e.anio >= 2024, 'B', 'A')   # 2024+ usa ID_BENEFICIARIO
e['key'] = e.esquema + '|' + e.CIP_ENCRIPTADO + '|' + e.SEXO + '|' + e.nac
e['fi'] = pd.to_datetime(e.FECHA_INGRESO, errors='coerce'); e['fa'] = pd.to_datetime(e.FECHAALTA, errors='coerce')
e['eid'] = np.arange(len(e))
s['nac'] = np.where(s.FECHA_NACIMIENTO != '', s.FECHA_NACIMIENTO, 'T' + s.TRAMO_EDAD)
s['key'] = np.where(s.anio >= 2024, 'B', 'A') + '|' + s.CIP_ENCRIPTADO + '|' + s.SEXO + '|' + s.nac
s['fi'] = pd.to_datetime(s.FECHA_INGRESO, errors='coerce'); s['fa'] = pd.to_datetime(s.FECHAALTA, errors='coerce')
# eficiencia: solo interesan egresos de pacientes presentes en la cohorte (no cambia el resultado)
e = e[e.key.isin(set(s.key))].copy()
# id del egreso de cohorte dentro de la tabla de enlace (para saber si un receptor está en la cohorte)
s = s.merge(e[['key', 'COD_HOSPITAL', 'FECHA_INGRESO', 'FECHAALTA', 'eid']].drop_duplicates(['key', 'COD_HOSPITAL', 'FECHA_INGRESO', 'FECHAALTA']),
            on=['key', 'COD_HOSPITAL', 'FECHA_INGRESO', 'FECHAALTA'], how='left')
ek = e[e.CIP_ENCRIPTADO != ''][['key', 'COD_HOSPITAL', 'fi', 'fa', 'TIPOALTA', 'tl', 'tbx', 'eid']]

def siguiente(cur):
    """cur: DataFrame con key, COD_HOSPITAL, fa. Devuelve el egreso receptor más cercano (ingreso a ±1 día del alta, otro hospital)."""
    m = cur.merge(ek, on='key', suffixes=('', '_r'))
    m = m[(m.COD_HOSPITAL_r != m.COD_HOSPITAL)]
    m['dd'] = (m.fi - m.fa).dt.days
    m = m[m.dd.between(-1, 1)]
    m['add'] = m.dd.abs()
    return m.sort_values('add').drop_duplicates('origen')

s['der'] = s.TIPOALTA.str.contains('OTRO HOSPITAL', na=False)
ep = s[['row', 'key', 'COD_HOSPITAL', 'fa', 'tl', 'tbx', 'TIPOALTA', 'der']].copy()
ep['tl_ep'] = ep.tl; ep['tbx_ep'] = ep.tbx; ep['fa_ep'] = ep.fa
ep['fallecido_ep'] = ep.TIPOALTA.eq('FALLECIDO'); ep['n_egresos'] = 1
ep['hosp_tbx'] = np.where(ep.tbx, ep.COD_HOSPITAL, '')
absorbidos = set()
cur = ep[ep.der][['row', 'key', 'COD_HOSPITAL', 'fa']].rename(columns={'row': 'origen'})
for salto in range(3):
    if cur.empty: break
    m = siguiente(cur)
    absorbidos |= set(m.eid)
    g = m.set_index('origen')
    ep = ep.set_index('row')
    ep.loc[g.index, 'tl_ep'] |= g.tl.values
    ep.loc[g.index, 'tbx_ep'] |= g.tbx.values
    ep.loc[g.index, 'fa_ep'] = np.maximum(ep.loc[g.index, 'fa_ep'].values, g.fa_r.values)
    ep.loc[g.index, 'fallecido_ep'] |= g.TIPOALTA.eq('FALLECIDO').values
    ep.loc[g.index, 'n_egresos'] += 1
    nt = g.index[g.tbx.values & (ep.loc[g.index, 'hosp_tbx'].values == '')]
    ep.loc[nt, 'hosp_tbx'] = g.loc[nt, 'COD_HOSPITAL_r'].values
    ep = ep.reset_index()
    # continuar la cadena si el receptor también derivó
    nxt = g[g.TIPOALTA.str.contains('OTRO HOSPITAL', na=False)].reset_index()
    cur = nxt[['origen', 'key', 'COD_HOSPITAL_r', 'fa_r']].rename(columns={'COD_HOSPITAL_r': 'COD_HOSPITAL', 'fa_r': 'fa'})
    print(f'  salto {salto+1}: {len(g):,} egresos receptores enlazados')

s = s.merge(ep[['row', 'tl_ep', 'tbx_ep', 'fa_ep', 'fallecido_ep', 'n_egresos', 'hosp_tbx']], on='row')
n_der = int(s.der.sum()); n_enl = int((s.n_egresos > 1).sum())
rec_en_cohorte = s.eid.isin(absorbidos)
s = s[~rec_en_cohorte]
paso('Fusión de egresos del mismo episodio (receptor de traslado enlazado)', len(s),
     f'{int(rec_en_cohorte.sum())} egresos I63 receptores fusionados con su egreso índice; '
     f'{n_enl} de {n_der} derivaciones a otro hospital enlazadas')

# ---------- Variables ----------
s['traslado_ingreso'] = s.TIPO_PROCEDENCIA.isin(['OTROS HOSPITALES DE LA RED', 'OTROS HOSPITALES RED NACIONAL']).astype(int)
def reperf(tl, tbx): return np.select([tbx, tl], ['trombectomia', 'solo_trombolisis'], 'sin_reperfusion')
s['reperfusion'] = reperf(s.tl_ep, s.tbx_ep)               # análisis principal (episodio)
s['reperfusion_indice'] = reperf(s.tl, s.tbx)              # sensibilidad sin ingreso por traslado (solo egreso índice)

SS_REG = {'ARICA': 'Arica y Parinacota', 'IQUIQUE': 'Tarapacá', 'ANTOFAGASTA': 'Antofagasta', 'ATACAMA': 'Atacama',
          'COQUIMBO': 'Coquimbo', 'ACONCAGUA': 'Valparaíso', 'VALPARAISO SAN ANTONIO': 'Valparaíso',
          'VIÑA DEL MAR QUILLOTA': 'Valparaíso', 'LIBERTADOR B. O HIGGINS': "O'Higgins", 'DEL MAULE': 'Maule',
          'ÑUBLE': 'Ñuble', 'CONCEPCIÓN': 'Biobío', 'TALCAHUANO': 'Biobío', 'BIOBIO': 'Biobío', 'ARAUCO': 'Biobío',
          'ARAUCANÍA NORTE': 'La Araucanía', 'ARAUCANÍA SUR': 'La Araucanía', 'VALDIVIA': 'Los Ríos',
          'OSORNO': 'Los Lagos', 'DEL RELONCAVÍ': 'Los Lagos', 'CHILOÉ': 'Los Lagos', 'AYSEN': 'Aysén',
          'MAGALLANES': 'Magallanes', 'METROPOLITANO NORTE': 'Metropolitana', 'METROPOLITANO OCCIDENTE': 'Metropolitana',
          'METROPOLITANO CENTRAL': 'Metropolitana', 'METROPOLITANO ORIENTE': 'Metropolitana', 'METROPOLITANO SUR': 'Metropolitana',
          'METROPOLITANO SURORIENTE': 'Metropolitana'}
REG_MZ = {'Arica y Parinacota': 'Norte', 'Tarapacá': 'Norte', 'Antofagasta': 'Norte', 'Atacama': 'Norte', 'Coquimbo': 'Norte',
          'Valparaíso': 'Centro', "O'Higgins": 'Centro', 'Maule': 'Centro', 'Metropolitana': 'Metropolitana',
          'Ñuble': 'Sur', 'Biobío': 'Sur', 'La Araucanía': 'Sur', 'Los Ríos': 'Sur', 'Los Lagos': 'Sur',
          'Aysén': 'Austral', 'Magallanes': 'Austral'}
assert s.SERVICIO_SALUD.isin(SS_REG.keys()).all(), set(s.SERVICIO_SALUD) - set(SS_REG)
s['region_res'] = s.SERVICIO_SALUD.map(SS_REG); s['macrozona'] = s.region_res.map(REG_MZ)

# ---------- Charlson (Quan 2005, CIE-10) sin dominios que pueden reflejar el ACV índice ----------
Q = {  # dominio: (peso, prefijos)
 'iam': (1, 'I21 I22 I252'), 'icc': (1, 'I099 I110 I130 I132 I255 I420 I425 I426 I427 I428 I429 I43 I50 P290'),
 'vascular_perif': (1, 'I70 I71 I731 I738 I739 I771 I790 I792 K551 K558 K559 Z958 Z959'),
 'demencia': (1, 'F00 F01 F02 F03 F051 G30 G311'),
 'epoc': (1, 'I278 I279 J40 J41 J42 J43 J44 J45 J46 J47 J60 J61 J62 J63 J64 J65 J66 J67 J684 J701 J703'),
 'reumatologica': (1, 'M05 M06 M315 M32 M33 M34 M351 M353 M360'), 'ulcera_peptica': (1, 'K25 K26 K27 K28'),
 'hepatica_leve': (1, 'B18 K700 K701 K702 K703 K709 K713 K714 K715 K717 K73 K74 K760 K762 K763 K764 K768 K769 Z944'),
 'dm_sin_comp': (1, ' '.join(f'E1{d}{k}' for d in range(5) for k in '01689')),
 'dm_con_comp': (2, ' '.join(f'E1{d}{k}' for d in range(5) for k in '23457')),
 'renal': (2, 'I120 I131 N032 N033 N034 N035 N036 N037 N052 N053 N054 N055 N056 N057 N18 N19 N250 Z490 Z491 Z492 Z940 Z992'),
 'cancer': (2, ' '.join([f'C{i:02d}' for i in list(range(0, 27)) + list(range(30, 35)) + list(range(37, 42)) + [43] +
                        list(range(45, 59)) + list(range(60, 77)) + list(range(81, 86)) + [88] + list(range(90, 98))])),
 'hepatica_grave': (3, 'I850 I859 I864 I982 K704 K711 K721 K729 K765 K766 K767'),
 'metastasis': (6, 'C77 C78 C79 C80'), 'vih': (6, 'B20 B21 B22 B24')}
D = s[DX2].apply(lambda c: c.str.replace('.', '', regex=False).str.upper())
for dom, (w, pref) in Q.items():
    rx = '^(' + '|'.join(pref.split()) + ')'
    s['ch_' + dom] = D.apply(lambda c: c.str.match(rx, na=False)).any(axis=1).astype(int)
s.loc[s.ch_hepatica_grave == 1, 'ch_hepatica_leve'] = 0
s.loc[s.ch_dm_con_comp == 1, 'ch_dm_sin_comp'] = 0
s.loc[s.ch_metastasis == 1, 'ch_cancer'] = 0
s['charlson'] = sum(s['ch_' + d] * w for d, (w, _) in Q.items())
s['charlson_cat'] = pd.cut(s.charlson, [-1, 0, 1, 2, 99], labels=['0', '1', '2', '>=3']).astype(str)

# ---------- Estada y outlier (D2) ----------
s['estada_indice'] = (s.fa - s.fi).dt.days
s['estada_episodio'] = (s.fa_ep - s.fi).dt.days
cortes = pd.concat([pd.read_csv(A + f'cortes_{y}.csv', dtype={'IR_29301_COD_GRD': str}) for y in YEARS])
s = s.merge(cortes[['IR_29301_COD_GRD', 'anio', 'corte_outlier']], on=['IR_29301_COD_GRD', 'anio'], how='left')
s['outlier_sup'] = np.where(s.estada_indice.notna() & s.corte_outlier.notna(), (s.estada_indice > s.corte_outlier).astype(float), np.nan)

# ---------- Salida ----------
s = s.sort_values(['anio', 'COD_HOSPITAL', 'fi']).reset_index(drop=True)
s['id_episodio'] = np.arange(1, len(s) + 1)
out = pd.DataFrame({
 'id_episodio': s.id_episodio, 'anio': s.anio, 'cod_hospital_indice': s.COD_HOSPITAL, 'cod_hospital_trombectomia': s.hosp_tbx,
 'sexo': s.SEXO.str.lower(), 'edad': s.edad.astype('Int64'), 'grupo_edad': s.grupo_edad,
 'servicio_salud_res': s.SERVICIO_SALUD, 'region_res': s.region_res, 'macrozona': s.macrozona,
 'comuna_res': s.COMUNA.replace('', pd.NA), 'diag_principal': s.DIAGNOSTICO1,
 'tipo_ingreso': s.TIPO_INGRESO, 'tipo_procedencia': s.TIPO_PROCEDENCIA, 'traslado_ingreso': s.traslado_ingreso,
 'n_egresos_episodio': s.n_egresos, 'trombolisis': s.tl_ep.astype(int), 'trombectomia': s.tbx_ep.astype(int),
 'reperfusion': s.reperfusion, 'reperfusion_indice': s.reperfusion_indice,
 'charlson': s.charlson, 'charlson_cat': s.charlson_cat,
 **{('ch_' + d): s['ch_' + d] for d in Q},
 'fallecido': s.fallecido_ep.astype(int), 'tipo_alta_indice': s.TIPOALTA,
 'estada_indice': s.estada_indice.astype('Int64'), 'estada_episodio': s.estada_episodio.astype('Int64'),
 'grd_indice': s.IR_29301_COD_GRD, 'corte_outlier_grd': s.corte_outlier, 'outlier_sup': s.outlier_sup.astype('Int64')})
# ---------- Marca de probable subregistro de 99.10 (hospital-año con >=100 episodios y trombólisis <2%) ----------
g = out.groupby(['cod_hospital_indice', 'anio']).agg(n=('id_episodio', 'size'), tl=('trombolisis', 'mean')).reset_index()
g['subregistro_tl_hosp'] = ((g.n >= 100) & (g.tl < 0.02)).astype(int)
out = out.merge(g[['cod_hospital_indice', 'anio', 'subregistro_tl_hosp']], on=['cod_hospital_indice', 'anio'], how='left').sort_values('id_episodio')
out.to_csv(O + 'base_analitica_acv_2019_2025.csv', index=False, encoding='utf-8')
paso('Episodios en la base analítica (análisis principal)', len(out))
paso('  Sensibilidad: sin ingreso por traslado', int((out.traslado_ingreso == 0).sum()))
pd.DataFrame(flujo).to_csv(O + 'flujo_cohorte.csv', index=False)
s[['id_episodio', 'eid', 'row']].to_parquet(os.path.join(WORK, 'map_ids.parquet'))
