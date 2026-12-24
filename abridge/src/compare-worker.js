// Works out what other tables of robots do with a finished hand, away from
// the page, which stays free to play the next one meanwhile.
//
// It is sent {game, seat, row, step}, and answers {game, html}, or
// {game, error}.  It answers with the player's own table first, and then again
// with the others once they are all done, so that the list, which is in order
// of score, does not move under the player's pointer meanwhile.  That second
// answer also has the player's score against the other tables, {matchpoints,
// top, imps}, which the page adds up over the hands of the table.  A hand that
// is no longer the one asked about, because another has finished meanwhile,
// still gets its score, as {game, score}.
import init, { Comparison } from '/robot.js';

const ready = init();
let comparison = null;
let compared = null;
// The row and step that were last asked for.
let shown = {};

function show(score) {
    postMessage({ game: compared, html: comparison.html(shown.row, shown.step), score });
}

// Lets the messages that have come meanwhile be answered.
function breathe() {
    return new Promise(function (done) { setTimeout(done); });
}

// Adds the other tables to the results of `game`, which `mine` compares, and
// shows them with its score, or sends only its score if another hand is being
// asked about by then.  Each hand has a comparison of its own until then, so
// that a hand that finishes meanwhile does not take the place of this one.
async function add_tables(mine, game) {
    try {
        do { await breathe(); } while (mine.another_table());
        const score = { matchpoints: mine.matchpoints(), top: mine.top(), imps: mine.imps() };
        if (mine === comparison) {
            show(score);
        } else {
            postMessage({ game, score });
            mine.free();
        }
    } catch (error) {
        postMessage({ game, error: String(error) });
    }
}

onmessage = async function (event) {
    const { game, seat, row, step } = event.data;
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
