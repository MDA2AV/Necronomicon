#!/bin/sh
# Instructions per request under callgrind, against HttpArena's json profile
# (its corpus and data/dataset.json), from the repo root where cobc, valgrind
# and python3 are - the necro-dev image, with HttpArena mounted at $HTTPARENA:
#
#   docker run --rm --cpuset-cpus=0 -v "$PWD":/w -v ~/HttpArena:/ha:ro -w /w \
#     -e HTTPARENA=/ha necro-dev sh tests/json/callgrind.sh
#
# Each number is the difference between a run of COUNT requests and a run of
# one, divided by COUNT - 1: start-up and the file read are left out.
set -e
HA=${HTTPARENA:-/home/diogo/Desktop/Socket/HttpArena}
sh tests/json/build.sh
B=tests/json/build/bench
mkdir -p $B
python3 - "$HA" "$B" <<'PY'
import importlib.util, random, sys
ha, out = sys.argv[1], sys.argv[2]
spec = importlib.util.spec_from_file_location("json_bodies", f"{ha}/scripts/json_bodies.py")
b = importlib.util.module_from_spec(spec); spec.loader.exec_module(b)
rng = random.Random(7)
for i in (2, 11, 22, 25, 34, 45):              # 4, 13 and 24 KiB bodies
    k, doc, body = b.split(b.fill(b.request(i), rng))
    open(f"{out}/c{i:04d}.json", "wb").write(body)
    open(f"{out}/c{i:04d}.k", "w").write(str(k))
open(f"{out}/big128k.json", "wb").write(b.encode(b.document(rng, size=131072)))
open(f"{out}/big128k.k", "w").write("123456789")
PY
T=tests/json/build/njtool
ir() { valgrind --tool=callgrind --callgrind-out-file=/tmp/cg.out "$@" > /dev/null 2>/tmp/cg.err; grep -a "Collected" /tmp/cg.err | awk '{print $4}'; }
per() { a=$(ir "$@" 1); z=$(ir "$@" $COUNT); echo $(( (z - a) / (COUNT - 1) )); }
for f in c0002 c0011 c0022 c0025 c0034 c0045 big128k; do
  k=$(cat $B/$f.k); COUNT=201; [ $f = big128k ] && COUNT=21
  echo "$f $(stat -c %s $B/$f.json) bytes: parse $(per $T --parse $B/$f.json)," \
       "reorder $(per $T --reorder $B/$f.json $k), parse+reorder+write $(per $T --bench $B/$f.json $k)"
done
COUNT=1001
for n in 25 40 50; do echo "dataset, $n items: $(per $T --dataset $HA/data/dataset.json $n) per write"; done
