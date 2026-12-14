import pandas as pd, os, matplotlib; matplotlib.use('Agg')
O=os.path.join(os.environ.get('GRD_WORK','work'),'out')+'/'  # GRD_WORK: carpeta de trabajo (por defecto ./work)
import matplotlib.pyplot as plt
from matplotlib.patches import FancyBboxPatch
f=pd.read_csv(O+'flujo_cohorte.csv'); n=dict(zip(f.paso,f.n))
v=list(f.n)
def fmt(x): return f'{x:,}'.replace(',','.')
main=[('Egresos en bases GRD FONASA\n2019–2025',v[0]),('Diagnóstico principal I63',v[1]),('Elegibles',v[5]),('Episodios analizados\n(análisis principal)',v[6])]
side=[(0.5,['Otros diagnósticos principales: '+fmt(v[0]-v[1])]),
      (1.5,['I63.6 trombosis venosa: '+fmt(v[1]-v[2]),'Edad <18 años (2025: tramo <20): '+fmt(v[2]-v[3]),
            'Servicio de salud de residencia desconocido: '+fmt(v[3]-v[4]),'Sexo no registrado: '+fmt(v[4]-v[5])]),
      (2.5,['Egresos receptores de traslado fusionados','con su egreso índice: '+fmt(v[5]-v[6])])]
fig,ax=plt.subplots(figsize=(9,7.2)); ax.set_xlim(0,12); ax.set_ylim(-0.6,4.2); ax.axis('off')
ys=[3.8,2.6,1.4,0.2]; X=0.3; W=5.0
for (t,val),y in zip(main,ys):
    ax.add_patch(FancyBboxPatch((X,y-0.3),W,0.6,boxstyle='square,pad=0',fc='white',ec='black',lw=1))
    ax.text(X+W/2,y,f'{t}\nn = {fmt(val)}',ha='center',va='center',fontsize=9)
for a,b in zip(ys[:-1],ys[1:]): ax.annotate('',xy=(X+W/2,b+0.3),xytext=(X+W/2,a-0.3),arrowprops=dict(arrowstyle='-|>',lw=1,color='black'))
for (pos,lines),ya,yb in zip(side,ys[:-1],ys[1:]):
    ym=(ya+yb)/2; h=0.16*len(lines)+0.16
    ax.add_patch(FancyBboxPatch((6.0,ym-h/2),5.8,h,boxstyle='square,pad=0',fc='white',ec='black',lw=1))
    ax.text(6.15,ym,'Excluidos:\n'+'\n'.join(lines) if pos<2.5 else '\n'.join(lines),ha='left',va='center',fontsize=8)
    ax.plot([X+W/2,6.0],[ym,ym],color='black',lw=1)
ax.text(X+W/2,-0.45,f'Análisis de sensibilidad, excluye ingresos por traslado: n = {fmt(v[8])}',ha='center',va='center',fontsize=8,style='italic')
plt.savefig(O+'diagrama_flujo_cohorte.png',dpi=300,bbox_inches='tight'); plt.savefig(O+'diagrama_flujo_cohorte.pdf',bbox_inches='tight')
