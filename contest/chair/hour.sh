#!/bin/sh
# One contest hour of Chair's entry, from nothing:
#
#     contest/chair/hour.sh ROLE OUT
#
# run from the top of the repository, under `timeout 3600`, after
# `cargo test --release -p robot --no-run` has built the tests.  ROLE is
# declarer, notrump or trumps.  One learner, partnered with itself, learns
# by free-energy self-play (learn_the_free_energy) on SAYC deals -- for
# notrump only notrump contracts, for trumps only suit contracts -- for
# TRAIN seconds (3400), at a rate of 0.05 cooling as √(1000/(1000 + n)),
# and the snapshots of the last FRACTION (0.3) of its rounds are averaged
# into OUT/ROLE-v2-trumps-history-later2.txt.
set -e
role=$1
mkdir -p $2
out=$(cd $2 && pwd)
top=$(pwd)
threads=${THREADS:-$(nproc)}
train=${TRAIN:-3400}
shape=v2-trumps-history-later2
case $role in
    declarer) strain=all fresh=128 ;;
    notrump) strain=nt fresh=32 ;;
    trumps) strain=suit fresh=64 ;;
    *) echo "no role $role"; exit 2 ;;
esac
work=$out/work-$role
rm -rf $work
mkdir -p $work
# The test binary that cargo built, copied so that nothing rebuilds it.
bin=$(cargo test --release -p robot --no-run 2>&1 | sed -n 's/.*unittests src\/lib.rs (\(.*\))/\1/p' | head -1)
cp $bin $work/bin
echo "$(date): training $role from nothing on $threads threads for $train s"
cd $top/robot
timeout $train env PLAY_SELF_STRAIN=$strain PLAY_SELF_SYSTEM=sayc \
  PLAY_SELF_SNAPSHOTS=$work/snap PLAY_SELF_ROUNDS=100000000 PLAY_THREADS=$threads \
  PLAY_SELF_LEARNERS=1 PLAY_SELF_ROUND_ROBIN=0 PLAY_SELF_GROUP=16 PLAY_SELF_SHAPES=$shape \
  PLAY_SELF_TEMPERATURE=0.1 PLAY_SELF_RATE=0.05 PLAY_SELF_ANNEAL_ROUNDS=300 PLAY_SELF_COOLING=1000 \
  PLAY_SELF_REPORT=10 PLAY_SELF_DEALS=128 PLAY_SELF_POOL=128 PLAY_SELF_FRESH=$fresh \
  PLAY_SELF_DECAY=0.01 PLAY_SELF_PAST=0.2 PLAY_SELF_RANDOM=0.05 \
  PLAY_SELF_SNAPSHOT=${SNAP:-100} PLAY_SELF_TOURNAMENT=10 PLAY_SELF_ROBOT_EVERY=1000000000 \
  $work/bin learn_the_free_energy --ignored --exact --nocapture ai::fitted_play::tests::learn_the_free_energy \
  > $work/train.log 2>&1 || true
cd $work/snap
[ -n "$(ls)" ] || { echo "no snapshots"; exit 1; }
last=$(ls | sed 's/round-0*\([0-9]*\)-.*/\1/' | sort -n | tail -1)
from=$(python3 -c "print(int($last * (1 - ${FRACTION:-0.3})))")
files=$(ls | awk -F- -v from=$from '$2 + 0 >= from')
echo "$(date): averaging $(echo $files | wc -w) snapshots from round $from to $last"
python3 -I $top/contest/chair/average.py $out/$role-$shape.txt $files
echo "$(date): wrote $out/$role-$shape.txt"
