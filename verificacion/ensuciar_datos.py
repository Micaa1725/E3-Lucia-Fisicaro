# Genera una copia "sucia" de la base (mismos datos, otros formatos y orden) para probar que la herramienta da las mismas cifras.
# Uso: python verificacion/ensuciar_datos.py <carpeta_datos> <carpeta_copia_sucia>   (no modifica la carpeta de datos)
import random, os, shutil, sys
random.seed(7); src=sys.argv[1]; dst=sys.argv[2]   # uso: python ensuciar_datos.py <carpeta_datos> <carpeta_copia_sucia>
shutil.rmtree(dst, ignore_errors=True); os.makedirs(dst)
def rd(f): return open(os.path.join(src,f),encoding='utf-8').read().splitlines()
def wr(f, lines, bom=False, crlf=False):
    t=('\r\n' if crlf else '\n').join(lines)+('\r\n' if crlf else '\n')
    open(os.path.join(dst,f),'w',encoding='utf-8',newline='').write(('﻿' if bom else '')+t)
def shuf(lines): h,b=lines[0],lines[1:]; random.shuffle(b); return [h]+b
# precios: desordenar, tickers minúscula con espacios en algunas filas, CRLF
s=shuf(rd('precios_SCL.csv')); s=[s[0]]+[ (l.split(';')[0]+';'+(' '+l.split(';')[1].lower()+' ' if i%7==0 else l.split(';')[1])+';'+';'.join(l.split(';')[2:])) for i,l in enumerate(s[1:])]
wr('precios_SCL.csv', s, bom=True, crlf=True)
n=shuf(rd('precios_NYC.csv')); wr('precios_NYC.csv', n, crlf=True)
# maestro con ; y BOM, mayúsculas en encabezado
m=rd('maestro_emisores.csv'); wr('maestro_emisores.csv', [m[0].upper().replace(',',';')]+[l.replace(',',';') for l in shuf(m)[1:]], bom=True)
# eventos: fechas dd/mm/aaaa, tipo en minúscula, separador ;, decimal coma
e=rd('eventos_corporativos.csv'); out=['ticker;fecha;tipo;valor']
for l in shuf(e)[1:]:
    t,f,ti,v=l.split(','); y,mo,d=f.split('-'); out.append(f"{t.lower()};{d}/{mo}/{y};{ti.lower()};{v.replace('.',',')}")
wr('eventos_corporativos.csv', out)
# salidas con , y punto decimal
sa=rd('salidas_de_bolsa.csv'); wr('salidas_de_bolsa.csv', [l.replace(',','.').replace(';',',') for l in shuf(sa)])
# tipo de cambio desordenado, CRLF
wr('tipo_cambio.csv', shuf(rd('tipo_cambio.csv')), crlf=True)
# tbill: fechas ISO, desordenado, "." y vacíos
tb=rd('tbill_3m.csv'); out=['DATE,DTB3']
for l in shuf(tb)[1:]:
    f,v=l.split(','); mo,d,y=f.split('/'); out.append(f"{y}-{mo}-{d},{v}")
wr('tbill_3m.csv', out, bom=True)
# tasas: separador ; y coma decimal, filas desordenadas (la línea de comentario queda arriba)
ta=rd('tasas_mercado.csv'); body=ta[2:]; random.shuffle(body)
wr('tasas_mercado.csv', [ta[0], ta[1].replace(',',';')]+[l.replace(',',';').replace('.',',') for l in body])
# bonos desordenados, fechas dd/mm/aaaa
b=rd('bonos_fondo.csv'); out=[b[0]]
for l in shuf(b)[1:]:
    p=l.split(','); y,mo,d=p[4].split('-'); p[4]=f"{d}/{mo}/{y}"; out.append(','.join(p))
wr('bonos_fondo.csv', out)
# carteras: desordenadas, ; y coma decimal
c=rd('carteras_E3.csv'); wr('carteras_E3.csv', ['rut;id;peso']+[l.split(',')[0]+';'+l.split(',')[1]+';'+l.split(',')[2].replace('.',',') for l in shuf(c)[1:]])
# parámetros: separador ; y coma decimal, fechas dd-mm-aaaa
for f in ['parametros_riesgo.csv','parametros_D5.csv','parametros_D6.csv']:
    h,v=rd(f); vals=[]
    for x in v.split(','):
        if len(x)==10 and x[4]=='-': y,mo,d=x.split('-'); x=f"{d}-{mo}-{y}"
        vals.append(x.replace('.',','))
    wr(f,[h.replace(',',';'),';'.join(vals)])
print('ok')
