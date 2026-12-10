// Works out what the robots would have done with a finished hand, away from
// the page, which stays free to play the next one meanwhile.
//
// It is sent {deal, row, step}, with {game, seat} too to start on a hand, and
// answers {deal, html}, or {deal, error}.
import init, { Comparison } from '/robot.js';

const ready = init();
let comparison = null;
let compared = null;

onmessage = async function (event) {
    const { deal, game, seat, row, step } = event.data;
    try {
        await ready;
        if (game) {
            comparison = Comparison.of(game, seat);
            compared = deal;
        }
        if (!comparison || deal !== compared) {
            throw new Error('there is no finished hand to compare');
        }
        postMessage({ deal, html: comparison.html(row, step) });
    } catch (error) {
        postMessage({ deal, error: String(error) });
    }
};
