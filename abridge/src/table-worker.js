// Draws the table's page from what the player sees of it (bridge-player's page.rs),
// in the robot's wasm, so that the server need not: saying what the calls
// mean and giving the hint can take seconds when an auction is new.
//
// It is sent the server's message {"table": …} as it came, and answers
// {html}, or {error}, in the order it was sent them.
import init, { table_page } from '/bridge_player.js';

const ready = init();

onmessage = async function (event) {
    try {
        await ready;
        const html = table_page(event.data);
        postMessage(html === undefined ? { error: 'This is not a table.' } : { html });
    } catch (error) {
        postMessage({ error: String(error) });
    }
};
