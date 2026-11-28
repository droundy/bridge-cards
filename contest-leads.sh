#!/bin/sh
# The entry "leads" of the fast-training contest (see robot::contest).
#
#   ./contest-leads.sh build      # before the hours: builds the trainer and the player
#   ./contest-leads.sh notrump    # the first hour: the defence of notrump
#   ./contest-leads.sh trumps     # the second: the defence of suit contracts
#   ./contest-leads.sh declarer   # the third, with both defences' models frozen
#
# Each hour is `contest_hour` in robot/src/ai/fitted_play.rs: it collects a
# corpus of its own kind of situation, valued double dummy, and fits the act
# tables to it, all within the hour, from nothing.  Each leaves exactly one
# file target/contest/leads/KIND-act-*.txt, for
#
#   target/release/contest-player DECLARER NOTRUMP TRUMPS
set -e
cd "$(dirname "$0")"
dir=${LEADS_DIR:-target/contest/leads}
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
        | grep '"executable":"[^"]*/robot-[0-9a-f]*"' | grep '"src_path":"[^"]*/robot/src/lib.rs"' \
        | sed 's/.*"executable":"\([^"]*\)".*/\1/' | tail -1)
    mkdir -p target/contest
    cp "$bin" "$trainer"
    cargo build -p robot --release --bin contest-player
    echo "built $trainer and target/release/contest-player"
    ;;
notrump)
    hour notrump 401 act-v8 0.0003,0.0001 ""
    ;;
trumps)
    hour trumps 402 act-v8 0.0003,0.0001 ""
    ;;
declarer)
    hour declarer 403 act-v8 0.0003,0.0001 "notrump=$(model notrump),trumps=$(model trumps)"
    ;;
*)
    echo "usage: $0 build | declarer | notrump | trumps" >&2
    exit 2
    ;;
esac
