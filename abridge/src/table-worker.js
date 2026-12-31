// Draws the table's page from what the player sees of it (bridge-player's page.rs),
// in the robot's wasm, so that the server need not: saying what the calls
// mean and giving the hint can take seconds when an auction is new.
//
// It is sent the server's message {"table": …} as it came, and answers
// with HTML, or undefined on failure, in the order it was sent them.
import init, { table_page } from '/bridge_player.js';

const ready = init();

onmessage = async function (event) {
    try {
        await ready;
        postMessage(table_page(event.data));
    } catch (error) {
        console.error(error);
        postMessage(undefined);
    }
};
