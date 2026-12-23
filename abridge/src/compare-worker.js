// Works out what the robots would have done with a finished hand, away from
// the page, which stays free to play the next one meanwhile.
//
// It is sent {game, seat, row, step}, and answers {game, html}, or
// {game, error}.  It answers with the robots' results first, and then again
// as it adds other tables, a few at a time.
import init, { Comparison } from '/robot.js';

const ready = init();
let comparison = null;
let compared = null;
// The row and step that were last asked for.
let shown = {};
let adding = false;

function show() {
    postMessage({ game: compared, html: comparison.html(shown.row, shown.step) });
}

// Lets the messages that have come meanwhile be answered.
function breathe() {
    return new Promise(function (done) { setTimeout(done); });
}

// Adds the other tables to the results, showing them about twice a second.
async function add_tables() {
    if (adding) { return; }
    adding = true;
    try {
        let last_shown = Date.now();
        await breathe();
        let added = false;
        while (comparison.another_table()) {
            added = true;
            if (Date.now() - last_shown > 500) {
                show();
                last_shown = Date.now();
            }
            await breathe();
        }
        if (added) { show(); }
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
        if (game !== compared) {
            comparison = Comparison.of(game, seat);
            compared = game;
        }
        shown = { row, step };
        show();
        add_tables();
    } catch (error) {
        postMessage({ game, error: String(error) });
    }
};
