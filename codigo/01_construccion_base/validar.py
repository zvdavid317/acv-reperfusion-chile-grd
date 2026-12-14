import pandas as pd, numpy as np, os
# GRD_WORK: carpeta de trabajo (por defecto ./work). GRD_TABLA_MAESTRA: ruta de Tablas_maestras_bases_GRD.xlsx (FONASA)
WORK=os.environ.get('GRD_WORK','work'); O=os.path.join(WORK,'out')+'/'
TABLA_MAESTRA=os.environ.get('GRD_TABLA_MAESTRA','Tablas_maestras_bases_GRD.xlsx')
h=pd.read_excel(TABLA_MAESTRA,sheet_name='Hospitales');h.columns=['cod','nom'];h.cod=h.cod.astype(str);H=dict(zip(h.cod,h.nom))
H.setdefault('200717','[código no listado en tabla maestra; pacientes de Padre Las Casas/Temuco]')
b=pd.read_csv(O+'base_analitica_acv_2019_2025.csv',dtype=str,low_memory=False)
for c in ['anio','trombolisis','trombectomia']: b[c]=b[c].astype(int)
# A. Por hospital índice: volumen I63, 99.10
A=b.groupby(['cod_hospital_indice','anio']).agg(n_i63=('id_episodio','size'),trombolisis=('trombolisis','sum')).reset_index()
# B. 39.74 por hospital donde se realizó
B=b[b.trombectomia==1].groupby(['cod_hospital_trombectomia','anio']).size().rename('trombectomias').reset_index().rename(columns={'cod_hospital_trombectomia':'cod_hospital_indice'})
V=A.merge(B,how='outer',on=['cod_hospital_indice','anio']).fillna(0)
V=V.rename(columns={'cod_hospital_indice':'cod_hospital'}); V['hospital']=V.cod_hospital.map(H)
V['pct_trombolisis']=(100*V.trombolisis/V.n_i63.replace(0,np.nan)).round(1)
wide=V.pivot_table(index=['cod_hospital','hospital'],columns='anio',values=['n_i63','trombolisis','trombectomias'],fill_value=0,aggfunc='sum')
wide.columns=[f'{a}_{y}' for a,y in wide.columns]; wide=wide.reset_index()
# Señales
sig=[]
for _,r in V.iterrows():
    if r.n_i63>=100 and r.trombolisis==0: sig.append((r.cod_hospital,r.hospital,r.anio,'≥100 egresos I63 y ninguna trombólisis registrada (posible subregistro de 99.10)'))
    if r.n_i63>=100 and 0<r.pct_trombolisis<2: sig.append((r.cod_hospital,r.hospital,r.anio,f'trombólisis {r.pct_trombolisis}% con {int(r.n_i63)} egresos I63 (muy baja)'))
    if r.n_i63>=50 and r.pct_trombolisis>25: sig.append((r.cod_hospital,r.hospital,r.anio,f'trombólisis {r.pct_trombolisis}% (muy alta)'))
tb=V.pivot_table(index=['cod_hospital','hospital'],columns='anio',values='trombectomias',fill_value=0)
for (c,n),row in tb.iterrows():
    tot=row.sum()
    if 0<tot<5: sig.append((c,n,'2019–2025',f'{int(tot)} trombectomías en todo el período (actividad esporádica: revisar si es centro con angiógrafo)'))
    for y in range(2020,2026):
        a,bb=row.get(y-1,0),row.get(y,0)
        if a>=10 and bb<=a*0.4: sig.append((c,n,y,f'trombectomías caen de {int(a)} a {int(bb)}'))
        if a>=5 and bb>=a*2.5: sig.append((c,n,y,f'trombectomías suben de {int(a)} a {int(bb)}'))
S=pd.DataFrame(sig,columns=['cod_hospital','hospital','anio','señal'])
# C. Códigos alternativos (I63 adultos, todos los egresos, por año) desde los anuales
pc=[f'PROCEDIMIENTO{i}' for i in range(1,31)]
alt={'39.74':'Trombectomía (desenlace)','99.10':'Trombolítico (desenlace)','39.72':'Reparación endovascular oclusión cabeza/cuello','39.79':'Otra reparación endovascular con injerto','00.62':'Angioplastia intracraneal','00.65':'Stent intracraneal','17.54':'Aterectomía intracraneal','39.50':'Angioplastia vaso no coronario','38.01':'Incisión vaso intracraneal (embolectomía abierta)','99.29':'Otra sustancia inyectada'}
rows=[]
for y in range(2019,2026):
    s=pd.read_parquet(os.path.join(WORK,'anual',f'i63_{y}.parquet')); s=s[s.DIAGNOSTICO1!='I63.6']
    P=s[pc]; tbx=(P=='39.74').any(axis=1)
    for c,dsc in alt.items():
        m=(P==c).any(axis=1)
        rows.append({'codigo':c,'descripcion':dsc,'anio':y,'egresos':int(m.sum()),'sin_39.74':int((m&~tbx).sum())})
C=pd.DataFrame(rows).pivot_table(index=['codigo','descripcion'],columns='anio',values=['egresos','sin_39.74']); C.columns=[f'{a}_{y}' for a,y in C.columns]; C=C.reset_index()
with pd.ExcelWriter(O+'validacion_codigos.xlsx') as w:
    wide.sort_values('n_i63_2025',ascending=False).to_excel(w,sheet_name='por_hospital',index=False)
    S.sort_values(['cod_hospital','anio']).to_excel(w,sheet_name='senales',index=False)
    C.to_excel(w,sheet_name='codigos_alternativos',index=False)
print(S.sort_values(['cod_hospital','anio']).to_string())
print(C[['codigo']+[c for c in C.columns if c.startswith('sin_')]].to_string())
