// Plays for the seats that nobody is at, away from the page, so that the
// page, and any call on it, stays free while the robots think.
//
// It is sent {start: url}, with the address of the table's robot websocket,
// or {stop: true}, and answers {state}, which is 'on' once the server has
// the robot, 'off' once it has stopped, 'closed' (with the {reason}) when
// the table has closed, and 'failed' (with {reason}) when the robot could
// not be loaded.
import init, { choose_play } from '/robot.js';

// Each play takes at least this many ms, so that those at the table can
// follow what the robots do.
const MIN_PLAY_TIME = 1000;
// How long to wait before connecting again after the connection is lost.
const RETRY = 2000;

const ready = init();
let url = null;
let ws = null;
let retry = null;

function say(state, reason) {
    postMessage({ state, reason });
}

onmessage = function (event) {
    if (event.data.start) {
        url = event.data.start;
        connect();
    } else if (event.data.stop) {
        url = null;
        clearTimeout(retry);
        if (ws) { ws.close(); }
        say('off');
    }
};

async function connect() {
    clearTimeout(retry);
    try {
        await ready;
    } catch (error) {
        url = null;
        return say('failed', String(error));
    }
    // It may have been stopped while it loaded, or asked to start twice.
    if (!url || ws) { return; }
    const socket = new WebSocket(url);
    ws = socket;
    socket.onopen = function () { say('on'); };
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
        if (ws === socket && socket.readyState === WebSocket.OPEN) {
            socket.send(JSON.stringify({ asked: asked, action: JSON.parse(action) }));
        }
    };
    socket.onclose = function (event) {
        if (ws === socket) { ws = null; }
        if (event.code === 4000) {
            // The table closed for inactivity, so the robot's job is done.
            url = null;
            say('closed', event.reason);
        } else if (url) {
            say('connecting');
            retry = setTimeout(connect, RETRY);
        }
    };
}
