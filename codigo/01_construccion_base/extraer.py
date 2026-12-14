"""Extracción anual GRD: subconjunto I63, tabla de enlace y cortes de outlier por GRD."""
import pandas as pd, numpy as np, sys, os
# Carpetas de trabajo: variables de entorno GRD_WORK y GRD_RAW (por defecto ./work y ./raw)
WORK=os.environ.get('GRD_WORK','work'); RAW=os.environ.get('GRD_RAW','raw')
f, yr = sys.argv[1], sys.argv[2]
out=os.path.join(WORK,'anual')+'/'; os.makedirs(out,exist_ok=True)
b=open(f,'rb').read(4)
enc='utf-16' if b[:2] in (b'\xff\xfe',b'\xfe\xff') else 'utf-8-sig'
d=pd.read_csv(f,sep='|',dtype=str,encoding=enc,keep_default_na=False,on_bad_lines='warn')
ref=open(os.path.join(RAW,'2019','GRD_PUBLICO_2019.txt'),encoding='utf-8').readline().strip().split('|')
cols=[c.strip() for c in d.columns]; print('codificación',enc,'| n col',d.shape[1],'| faltan vs 2019:',[c for c in ref if c not in cols and c!='CIP_ENCRIPTADO'],'| nuevas:',[c for c in cols if c not in ref and c!='ID_BENEFICIARIO'])
d.columns=[c.strip() for c in d.columns]; d=d.rename(columns={'ID_BENEFICIARIO':'CIP_ENCRIPTADO'})
for c in d.columns: d[c]=d[c].str.strip()
pc=[c for c in d.columns if c.startswith('PROCEDIMIENTO') and c[13:].isdigit()]
P=d[pc]
d['tl']=(P=='99.10').any(axis=1); d['tbx']=(P=='39.74').any(axis=1)
def iso(x):
    a=pd.to_datetime(x,format='%Y-%m-%d',errors='coerce')
    b=pd.to_datetime(x,format='%d-%m-%Y',errors='coerce')
    return a.fillna(b)
if 'FECHA_NACIMIENTO' not in d.columns: d['FECHA_NACIMIENTO']=''
if 'TRAMO_EDAD' not in d.columns: d['TRAMO_EDAD']=''
if 'COMUNA' not in d.columns: d['COMUNA']=''
for c in ['FECHA_NACIMIENTO','FECHA_INGRESO','FECHAALTA']:
    v=iso(d[c]); bad=((d[c]!='')&v.isna()).sum()
    if bad: print('fechas no interpretables en',c,':',bad)
    d[c]=v.dt.strftime('%Y-%m-%d').fillna('')
fi=pd.to_datetime(d.FECHA_INGRESO,errors='coerce'); fa=pd.to_datetime(d.FECHAALTA,errors='coerce')
d['estada']=(fa-fi).dt.days
# cortes outlier por GRD (todos los egresos del año)
g=d[d.estada.notna()].groupby('IR_29301_COD_GRD').estada
cut=(g.quantile(.75)+1.5*(g.quantile(.75)-g.quantile(.25))).rename('corte_outlier').reset_index()
cut['n_grd']=g.size().values; cut['anio']=yr
cut.to_csv(out+f'cortes_{yr}.csv',index=False)
# tabla de enlace (todos los egresos, columnas mínimas)
d[['COD_HOSPITAL','CIP_ENCRIPTADO','FECHA_NACIMIENTO','SEXO','TRAMO_EDAD','FECHA_INGRESO','FECHAALTA','DIAGNOSTICO1','TIPO_PROCEDENCIA','TIPOALTA','tl','tbx']].assign(anio=yr).to_parquet(out+f'enlace_{yr}.parquet')
# subconjunto I63 completo
s=d[d.DIAGNOSTICO1.str.startswith('I63')].copy(); s['anio']=yr
s.to_parquet(out+f'i63_{yr}.parquet')
alt=['99.29','39.72','39.79','00.62','00.65','17.54','39.50','38.01']
print(yr,'egresos',len(d),'| hosp',d.COD_HOSPITAL.nunique(),'| I63',len(s),'| campos proc',len(pc),
      '| 99.10',int(s.tl.sum()),'| 39.74',int(s.tbx.sum()),'|',{a:int((s[pc]==a).any(axis=1).sum()) for a in alt})
