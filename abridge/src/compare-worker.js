// Works out what other tables of robots do with a finished hand, away from
// the page, which stays free to play the next one meanwhile.
//
// It is sent {running} first, and then {game, seat, row, step}, and answers
// {game, html}, or {game, error}.  It answers with the player's own table
// first, and then again with the others once they are all done, so that the
// list, which is in order of score, does not move under the player's pointer
// meanwhile.
//
// `running` is the running score over the hands of the table, a blob that
// only the robot's wasm reads, which the page keeps for the tab.  The worker
// keeps the newest, so that two hands scored close together both count, and
// once a hand's tables are all done it sends {game, running} with that hand
// added, even if another hand is being asked about by then.
import init, { Comparison } from '/bridge_player.js';

const ready = init();
let comparison = null;
let compared = null;
// The row and step that were last asked for.
let shown = {};
// The running score's blob.
let running = '';

function show() {
    postMessage({ game: compared, html: comparison.html(shown.row, shown.step, running) });
}

// Lets the messages that have come meanwhile be answered.
function breathe() {
    return new Promise(function (done) { setTimeout(done); });
}

// Adds the other tables to the results of `game`, which `mine` compares, adds
// the hand to the running score, and shows them if the hand is still the one
// asked about.  Each hand has a comparison of its own until then, so that a
// hand that finishes meanwhile does not take the place of this one.
async function add_tables(mine, game) {
    try {
        do { await breathe(); } while (mine.another_table());
        running = mine.scored(running);
        postMessage({ game, running });
        if (mine === comparison) { show(); }
    } catch (error) {
        postMessage({ game, error: String(error) });
    }
}

onmessage = async function (event) {
    const { game, seat, row, step } = event.data;
    if (game === undefined) {
        running = event.data.running;
        return;
    }
    try {
        await ready;
        // Each click asks about the same hand, which is compared only once.
        const another = game !== compared;
        if (another) {
            comparison = Comparison.of(game, seat);
            compared = game;
        }
        shown = { row, step };
        show();
        if (another) { add_tables(comparison, game); }
    } catch (error) {
        postMessage({ game, error: String(error) });
    }
};
