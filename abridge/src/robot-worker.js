// Plays for the seats that nobody is at, away from the page, so that the
// page, and any call on it, stays free while the robots think.
//
// It is started with the address of the table's robot websocket as its
// query, and plays until the page ends it.  The only thing it says is
// {ended: reason}, when it cannot go on: the robot could not be loaded, or
// the table has closed.
import init, { choose_play } from '/bridge_player.js';

// Each play takes at least this many ms, so that those at the table can
// follow what the robots do.
const MIN_PLAY_TIME = 1000;
// How long to wait before connecting again after the connection is lost.
const RETRY = 2000;

const url = decodeURIComponent(self.location.search.slice(1));

function connect() {
    const socket = new WebSocket(url);
    socket.onmessage = async function (event) {
        // The number of the question, which goes back with the answer, so
        // that the server can ignore answers to questions it asked before.
        const asked = JSON.parse(event.data).robot_asked;
        const start = performance.now();
        const action = choose_play(event.data);
        const took = performance.now() - start;
        if (took < MIN_PLAY_TIME) {
            await new Promise(r => setTimeout(r, MIN_PLAY_TIME - took));
        }
        if (socket.readyState === WebSocket.OPEN) {
            socket.send(JSON.stringify({ asked: asked, action: JSON.parse(action) }));
        }
    };
    socket.onclose = function (event) {
        if (event.code === 4000) {
            // The table closed for inactivity, so the robot's job is done.
            postMessage({ ended: event.reason });
        } else {
            setTimeout(connect, RETRY);
        }
    };
}

init().then(connect, error => {
    postMessage({ ended: 'The robots could not be loaded: ' + error });
});
