// Works out what the robots would have done with a finished hand, away from
// the page, which stays free to play the next one meanwhile.
//
// It is sent {game, seat, row, step}, and answers {game, html}, or
// {game, error}.
import init, { Comparison } from '/robot.js';

const ready = init();
let comparison = null;
let compared = null;

onmessage = async function (event) {
    const { game, seat, row, step } = event.data;
    try {
        await ready;
        // Each click asks about the same hand, which is compared only once.
        if (game !== compared) {
            comparison = Comparison.of(game, seat);
            compared = game;
        }
        postMessage({ game, html: comparison.html(row, step) });
    } catch (error) {
        postMessage({ game, error: String(error) });
    }
};
