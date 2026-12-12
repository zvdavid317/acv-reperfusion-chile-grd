"""
Revisión RChNP, punto 4d — clasificación errónea del denominador (solo descriptivo).
Reescrito por Claude según los criterios del autor; el script original del autor no llegó al chat.

Uso: python3 rev_4d_I64_I65_I66.py <carpeta_salida> <GRD_PUBLICO_2019.txt> ... <GRD_PUBLICO_2025.txt>

Por año, cuenta egresos (unidad = egreso; traslados NO se fusionan) con diagnóstico principal:
  I64, I65.x, I66.x y, como referencia, I63.x excepto I63.6.
Regla de edad de la cohorte: >=18 años exactos en 2019–2024 (FECHA_INGRESO − FECHA_NACIMIENTO);
  en 2025 (sin fecha de nacimiento) tramo de edad con límite inferior >=20.
Informa cuántos tienen 99.10 o 39.74 en PROCEDIMIENTO1–30.

Ajustes de lectura (no cambian criterios): archivos en UTF-8/UTF-16/Latin-1; fechas año-mes-día o
día-mes-año (2023 en adelante); fechas "DESCONOCIDO" = sin edad; líneas mal formadas se omiten.
"""
import sys, os, re
import pandas as pd, numpy as np

out_dir = sys.argv[1]; files = sys.argv[2:]
os.makedirs(out_dir, exist_ok=True)
PC = [f'PROCEDIMIENTO{i}' for i in range(1, 31)]

def encoding(f):
    b = open(f, 'rb').read(4)
    if b[:2] in (b'\xff\xfe', b'\xfe\xff'): return 'utf-16'
    try:
        with open(f, encoding='utf-8-sig') as h:
            for _ in range(50000): h.readline()
        return 'utf-8-sig'
    except UnicodeDecodeError:
        return 'latin-1'

def fecha(x):
    a = pd.to_datetime(x, format='%Y-%m-%d', errors='coerce')
    b = pd.to_datetime(x, format='%d-%m-%Y', errors='coerce')
    return a.fillna(b)

filas = []; notas = []
for f in files:
    enc = encoding(f)
    head = open(f, encoding=enc).readline().strip().split('|')
    head = [c.strip() for c in head]
    usar = [c for c in ['DIAGNOSTICO1', 'FECHA_NACIMIENTO', 'FECHA_INGRESO', 'FECHAALTA', 'TRAMO_EDAD'] + PC if c in head]
    d = pd.read_csv(f, sep='|', dtype=str, encoding=enc, keep_default_na=False, usecols=usar, on_bad_lines='skip')
    d.columns = [c.strip() for c in d.columns]
    for c in d.columns: d[c] = d[c].str.strip()
    # año: el del archivo (año de egreso de la base)
    m = re.search(r'(20\d\d)', os.path.basename(f)); anio = int(m.group(1))
    dx = d.DIAGNOSTICO1
    grupo = np.select([dx.str.startswith('I63') & (dx != 'I63.6'), dx.str.startswith('I64'),
                       dx.str.startswith('I65'), dx.str.startswith('I66')],
                      ['I63 sin I63.6 (referencia)', 'I64', 'I65', 'I66'], '')
    d = d[grupo != ''].copy(); d['grupo'] = grupo[grupo != '']
    if 'FECHA_NACIMIENTO' in d and (d.FECHA_NACIMIENTO != '').any():
        edad = (fecha(d.FECHA_INGRESO) - fecha(d.FECHA_NACIMIENTO)).dt.days / 365.25
        d['adulto'] = edad >= 18
        d['sin_edad'] = edad.isna()
    else:
        lo = pd.to_numeric(d.TRAMO_EDAD.str.extract(r'(\d+)')[0], errors='coerce')
        d['adulto'] = lo >= 20
        d['sin_edad'] = lo.isna()
        notas.append(f'{anio}: sin FECHA_NACIMIENTO; se usa TRAMO_EDAD >= 20.')
    P = d[PC]
    d['tl'] = (P == '99.10').any(axis=1); d['tbx'] = (P == '39.74').any(axis=1)
    d['alguno'] = d.tl | d.tbx
    for g, x in d.groupby('grupo'):
        a = x[x.adulto]
        filas.append({'anio': anio, 'diagnostico': g, 'egresos_todas_edades': len(x),
                      'egresos_sin_edad_valida': int(x.sin_edad.sum()), 'egresos_adultos': len(a),
                      'con_99.10': int(a.tl.sum()), 'con_39.74': int(a.tbx.sum()),
                      'con_99.10_o_39.74': int(a.alguno.sum())})
    print(anio, enc, 'listo')

t = pd.DataFrame(filas)
orden = ['I63 sin I63.6 (referencia)', 'I64', 'I65', 'I66']
# subtotal I64–I66
sub = t[t.diagnostico.isin(['I64', 'I65', 'I66'])].groupby('anio').sum(numeric_only=True).reset_index()
sub['diagnostico'] = 'I64 + I65 + I66'
t = pd.concat([t, sub])
tot = t.groupby('diagnostico').sum(numeric_only=True).reset_index(); tot['anio'] = '2019–2025'
t = pd.concat([t.astype({'anio': str}), tot])
t['diagnostico'] = pd.Categorical(t.diagnostico, orden + ['I64 + I65 + I66'], ordered=True)
t['_o'] = t.anio.eq('2019–2025').astype(int)
t = t.sort_values(['diagnostico', '_o', 'anio']).drop(columns='_o')
t['pct_99.10_o_39.74'] = (100 * t['con_99.10_o_39.74'] / t.egresos_adultos).round(2)
cols = ['diagnostico', 'anio', 'egresos_todas_edades', 'egresos_sin_edad_valida', 'egresos_adultos',
        'con_99.10', 'con_39.74', 'con_99.10_o_39.74', 'pct_99.10_o_39.74']
t = t[cols]
t.to_csv(os.path.join(out_dir, 'cifras_4d_I64_I65_I66.csv'), index=False, encoding='utf-8')

ref = t[(t.diagnostico == 'I63 sin I63.6 (referencia)') & (t.anio == '2019–2025')].iloc[0]
with open(os.path.join(out_dir, 'cifras_4d_I64_I65_I66.txt'), 'w', encoding='utf-8') as h:
    h.write('Revisión RChNP 4d. Egresos con diagnóstico principal I64, I65, I66 (y I63 sin I63.6 de referencia),\n')
    h.write('bases GRD FONASA 2019–2025. Unidad: egreso (traslados no fusionados). Adultos: >=18 años (2025: tramo >=20).\n')
    h.write('99.10 / 39.74 buscados en PROCEDIMIENTO1–30, solo entre adultos.\n\n')
    h.write(t.to_string(index=False)); h.write('\n\n')
    mil = lambda n: f'{int(n):,}'.replace(',', '.')
    h.write(f"Control: I63 sin I63.6, todas las edades, 2019–2025 = {mil(ref.egresos_todas_edades)} "
            f"(diagrama de flujo, antes del filtro de edad: 86.897); adultos = {mil(ref.egresos_adultos)} "
            f"(diagrama de flujo, después del filtro de edad: 86.765).\n")
    for n in notas: h.write('Nota: ' + n + '\n')
print(t.to_string(index=False))
