// Works out what other tables of robots do with a finished hand, away from
// the page, which stays free to play the next one meanwhile.
//
// It is sent {game, seat, row, step}, and answers {game, html}, or
// {game, error}.  It answers with the player's own table first, and then again
// with the others once they are all done, so that the list, which is in order
// of score, does not move under the player's pointer meanwhile.  That second
// answer also has the player's score against the other tables, {matchpoints,
// top, imps}, which the page adds up over the hands of the table.
import init, { Comparison } from '/robot.js';

const ready = init();
let comparison = null;
let compared = null;
// The row and step that were last asked for.
let shown = {};
let adding = false;

function show(score) {
    postMessage({ game: compared, html: comparison.html(shown.row, shown.step), score });
}

// Lets the messages that have come meanwhile be answered.
function breathe() {
    return new Promise(function (done) { setTimeout(done); });
}

// Adds the other tables to the results, and shows them.
async function add_tables() {
    if (adding) { return; }
    adding = true;
    try {
        do { await breathe(); } while (comparison.another_table());
        show({ matchpoints: comparison.matchpoints(), top: comparison.top(), imps: comparison.imps() });
    } catch (error) {
        postMessage({ game: compared, error: String(error) });
    }
    adding = false;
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
        if (another) { add_tables(); }
    } catch (error) {
        postMessage({ game, error: String(error) });
    }
};
