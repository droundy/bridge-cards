// Writes the booklet on a bidding system (bridge-player's booklet.rs), in the
// robot's wasm, so that the server need not: it takes about a second.
//
// It is sent the system's slug, and answers {html}, or {error}.
import init, { booklet } from '/bridge_player.js';

const ready = init();

onmessage = async function (event) {
    try {
        await ready;
        const html = booklet(event.data);
        postMessage(html === undefined ? { error: 'There is no such system.' } : { html });
    } catch (error) {
        postMessage({ error: String(error) });
    }
};
