#!/bin/sh
# The entry "leads" of the fast-training contest (see robot::contest).
#
#   ./contest-leads.sh build      # before the hours: builds the trainer and the player
#   ./contest-leads.sh declarer   # the first hour
#   ./contest-leads.sh notrump    # the second, with the declarer's model frozen
#   ./contest-leads.sh trumps     # the third, with the declarer's model frozen
#
# Each hour is `contest_hour` in robot/src/ai/fitted_play.rs: it collects a
# corpus of its own kind of situation, valued double dummy, and fits the act
# tables to it, all within the hour, from nothing.  Each leaves exactly one
# file target/contest/leads/KIND-act-*.txt, for
#
#   target/release/contest-player DECLARER NOTRUMP TRUMPS
set -e
cd "$(dirname "$0")"
dir=target/contest/leads
trainer=target/contest/leads-trainer
seconds=${LEADS_SECONDS:-3570}

hour() {
    kind=$1
    seed=$2
    shapes=$3
    penalties=$4
    players=$5
    mkdir -p "$dir"
    exec env CONTEST_KIND="$kind" CONTEST_SEED="$seed" CONTEST_SECONDS="$seconds" \
        CONTEST_SHAPES="$shapes" CONTEST_PENALTIES="$penalties" CONTEST_PLAYERS="$players" \
        CONTEST_DIR="$dir" "$trainer" --ignored --exact --nocapture ai::fitted_play::tests::contest_hour
}

# The one file that an hour of `kind` left.
model() {
    set -- "$dir/$1"-act-*.txt
    if [ "$#" -ne 1 ] || [ ! -f "$1" ]; then
        echo "expected one model, found: $*" >&2
        exit 1
    fi
    echo "$1"
}

case "$1" in
build)
    bin=$(cargo test -p robot --release --lib --no-run --message-format=json \
        | grep '"executable":"[^"]' | grep '"kind":\["lib"\]' | sed 's/.*"executable":"\([^"]*\)".*/\1/' | tail -1)
    mkdir -p target/contest
    cp "$bin" "$trainer"
    cargo build -p robot --release --bin contest-player
    echo "built $trainer and target/release/contest-player"
    ;;
declarer)
    hour declarer 401 act-8 0.001 ""
    ;;
notrump)
    hour notrump 402 act-8 0.001 "declarer=$(model declarer)"
    ;;
trumps)
    hour trumps 403 act-8 0.001 "declarer=$(model declarer)"
    ;;
*)
    echo "usage: $0 build | declarer | notrump | trumps" >&2
    exit 2
    ;;
esac
