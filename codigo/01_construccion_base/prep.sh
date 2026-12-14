#!/bin/bash
# uso: prep.sh <archivo_comprimido> <año>
# Carpetas de trabajo (variables de entorno): GRD_RAW (por defecto ./raw) y GRD_WORK (por defecto ./work).
set -e
AQUI="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
RAW="$(mkdir -p "${GRD_RAW:-raw}" && cd "${GRD_RAW:-raw}" && pwd)"
WORK="$(mkdir -p "${GRD_WORK:-work}" && cd "${GRD_WORK:-work}" && pwd)"
ARCH="$(cd "$(dirname "$1")" && pwd)/$(basename "$1")"
y=$2; dir=$RAW/$y; mkdir -p $dir; cd $dir
cp "$ARCH" .; unar -q -f "$(basename "$ARCH")" >/dev/null
f=$(ls -S *.txt *.csv 2>/dev/null | head -1); echo "archivo: $f"; file "$f"
if file "$f" | grep -q ISO-8859; then iconv -f latin1 -t utf8 "$f" | tr -d "\r" > grd${y}_utf8.txt; rm "$f"; f=grd${y}_utf8.txt; fi
if file "$f" | grep -q UTF-16; then iconv -f UTF-16 -t UTF-8 "$f" | sed 's/^\xEF\xBB\xBF//' | tr -d '\r' > grd${y}_utf8.txt; rm "$f"; f=grd${y}_utf8.txt; fi
awk -F'|' 'NR>1 && NF!=129{c[NF]++} END{for(k in c) print "líneas con",k,"campos:",c[k]}' "$f"
rm -f "$(basename "$ARCH")"
GRD_RAW="$RAW" GRD_WORK="$WORK" python3 -I "$AQUI/extraer.py" "$dir/$f" $y 2>&1 | grep -v 'd=pd.read_csv'
