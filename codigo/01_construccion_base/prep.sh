#!/bin/bash
# uso: prep.sh <archivo_comprimido> <año>
set -e
y=$2; dir=/home/claude/raw/$y; mkdir -p $dir; cd $dir
cp "$1" .; unar -q -f "$(basename "$1")" >/dev/null
f=$(ls -S *.txt *.csv 2>/dev/null | head -1); echo "archivo: $f"; file "$f"
if file "$f" | grep -q ISO-8859; then iconv -f latin1 -t utf8 "$f" | tr -d "\r" > grd${y}_utf8.txt; rm "$f"; f=grd${y}_utf8.txt; fi
if file "$f" | grep -q UTF-16; then iconv -f UTF-16 -t UTF-8 "$f" | sed 's/^\xEF\xBB\xBF//' | tr -d '\r' > grd${y}_utf8.txt; rm "$f"; f=grd${y}_utf8.txt; fi
awk -F'|' 'NR>1 && NF!=129{c[NF]++} END{for(k in c) print "líneas con",k,"campos:",c[k]}' "$f"
rm -f "$(basename "$1")"
cd /home/claude/work && python3 -I extraer.py "$dir/$f" $y 2>&1 | grep -v 'd=pd.read_csv'
