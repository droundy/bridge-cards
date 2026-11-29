#!/bin/bash
# contest/hour.sh SEED OUTDIR: one training hour of Desktop's entry.  Run it as
#   timeout 3600 contest/hour.sh SEED OUTDIR
# from the top of the repository, with the test binary built beforehand by
#   cargo test -p robot --release --no-run
# It trains 4 learners of the v2-trumps-history shape from the trainer's own seeded random
# start (no reference model, no start file) for TRAIN seconds, then writes to OUTDIR the
# average of its snapshots over the last 3000 rounds of the learner that did best in the learners' own
# tournaments, as OUTDIR/model-v2-trumps-history.txt.  OUTDIR/log.txt is the training log.
set -u
SEED=$1; OUT=$2; TRAIN=${TRAIN:-3520}
BIN=${BIN:-$(ls -t $PWD/target/release/build/robot/*/out/robot-* $PWD/target/release/deps/robot-* 2>/dev/null | grep -v '\.d$' | head -1)}
mkdir -p "$OUT"; OUT=$(cd "$OUT" && pwd); rm -rf "$OUT/snapshots" "$OUT/log.txt"
cd robot
env PLAY_SELF_CHECKPOINT="$OUT/checkpoint.bin" PLAY_SELF_SNAPSHOTS="$OUT/snapshots" \
  PLAY_SELF_ROUNDS=10000000 PLAY_THREADS=16 PLAY_SELF_LEARNERS=4 \
  PLAY_SELF_SHAPES=v2-trumps-history,v2-trumps-history,v2-trumps-history,v2-trumps-history \
  PLAY_SELF_UNITS=fitted PLAY_SELF_PLAYOUT_DEALS=0 PLAY_SELF_PLAYOUTS=1 \
  PLAY_SELF_TEMPERATURE=${TEMPERATURE:-0.1} PLAY_SELF_RATE=${RATE:-0.015} \
  PLAY_SELF_REPORT=100 PLAY_SELF_ROUND_ROBIN=1 PLAY_SELF_WILDCARDS=4 \
  PLAY_SELF_DEALS=128 PLAY_SELF_POOL=128 PLAY_SELF_FRESH=128 PLAY_SELF_DECAY=0.01 \
  PLAY_SELF_PAST=0.2 PLAY_SELF_RANDOM=0.05 PLAY_SELF_SNAPSHOT=100 PLAY_SELF_TOURNAMENT=200 \
  PLAY_SELF_ROBOT_EVERY=100000000 PLAY_SELF_SEED="$SEED" \
  timeout "$TRAIN" "$BIN" learn_the_free_energy --ignored --exact --nocapture \
  ai::fitted_play::tests::learn_the_free_energy > "$OUT/log.txt" 2>&1
# the last round with a snapshot of every learner
LAST=$(ls "$OUT/snapshots" | sed -n 's/^round-\([0-9]*\)-learner-4-.*/\1/p' | sort -n | tail -1)
LAST=$((10#$LAST)); FROM=$((LAST>3000 ? LAST-3000 : 0))
# the learner with the most tricks in the learners' tournaments over the last 2000 rounds
BEST=$(awk -v last="$LAST" '/tournament of the learners/ {
    r=$2+0; sub(/:$/,"",r); if (r < last-2000) next
    n=split($0, a, "more than the others: "); split(a[2], v, ", ")
    for (i=1;i<=4;i++) s[i]+=v[i]
  } END { b=1; for (i=2;i<=4;i++) if (s[i]>s[b]) b=i; print b }' "$OUT/log.txt")
BEST=${BEST:-1}
PLAY_AVERAGE="$OUT/model-v2-trumps-history.txt" PLAY_SELF_SNAPSHOTS="$OUT/snapshots" PLAY_LEARNER=$BEST \
  PLAY_FROM=$FROM PLAY_TO=$LAST PLAY_THREADS=16 \
  "$BIN" averaged_snapshots --ignored --exact --nocapture ai::fitted_play::tests::averaged_snapshots \
  > "$OUT/average.txt" 2>&1
echo "learner $BEST, snapshots $FROM..$LAST" >> "$OUT/average.txt"
