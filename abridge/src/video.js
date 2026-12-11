// Video between the players at a table.  Each browser connects to each of the
// others, and the server only says who is in the call and passes along what
// the browsers tell each other (see video.rs), over the socket of the seat.
//
// Of two browsers, the one that joined first makes the offers and the other
// answers them, so the two never offer at once.  A browser connects only to
// people its player has agreed to: those who were in the call when the player
// joined it, and those the player has since allowed.
var video = (function () {
    'use strict';
    // Hearing each other matters most, so sound goes ahead of the picture,
    // which is small and square.  Everything is sent once to each of the
    // others: at a full table, under a megabit a second from each browser.
    const SIDE = 200, FRAMES = 15, PICTURE_BITS = 100000, SOUND_BITS = 40000;
    let send_message = null;
    // Who is in the call, as the server last said.
    let peers = [];
    let ice_servers = [];
    // My number in the call, while the server has me in it.
    let me = null;
    // My camera and microphone, while I am in the call or trying to be.
    let stream = null;
    let joining = false;
    let trouble = '';
    const allowed = new Set(), refused = new Set();
    // The connections to others, by their number in the call.
    const connections = new Map();
    // What others have sent before there is a connection to give it to.
    const early = new Map();
    let mine = null;

    function supported() {
        return !!(window.RTCPeerConnection && navigator.mediaDevices &&
            navigator.mediaDevices.getUserMedia);
    }

    // What others know this tab by.  Only the server sees it.
    function secret() {
        let kept = sessionStorage.getItem('video secret');
        if (!kept) {
            kept = Array.from(crypto.getRandomValues(new Uint8Array(16)),
                b => b.toString(16).padStart(2, '0')).join('');
            sessionStorage.setItem('video secret', kept);
        }
        return kept;
    }

    function tell(request) {
        send_message(JSON.stringify({ Video: request }));
    }

    function signal(to, data) {
        tell({ Signal: { to: to, data: data } });
    }

    async function camera() {
        const audio = { echoCancellation: true, noiseSuppression: true, autoGainControl: true };
        const small = {
            width: { ideal: SIDE }, height: { ideal: SIDE }, aspectRatio: { ideal: 1 },
            resizeMode: { ideal: 'crop-and-scale' }, frameRate: { ideal: FRAMES },
        };
        try {
            return await navigator.mediaDevices.getUserMedia({ audio: audio, video: small });
        } catch (e) {
            // There may be no camera, or the player may want only to talk.
            return await navigator.mediaDevices.getUserMedia({ audio: audio });
        }
    }

    async function join() {
        if (joining || stream) { return; }
        joining = true;
        trouble = '';
        // Those the player can see are there when asking to join.
        const there = peers.map(p => p.person);
        render();
        try {
            stream = await camera();
        } catch (e) {
            console.log('video: no camera or microphone', e);
            trouble = 'No camera or microphone: ' + e.message;
            joining = false;
            render();
            return;
        }
        joining = false;
        allowed.clear();
        refused.clear();
        there.forEach(person => allowed.add(person));
        tell({ Join: { secret: secret() } });
        render();
    }

    // Forgets everything about the call but my camera.
    function hang_up() {
        me = null;
        for (const id of Array.from(connections.keys())) { close(id); }
        early.clear();
    }

    function stop() {
        hang_up();
        if (stream) { stream.getTracks().forEach(track => track.stop()); }
        stream = null;
        if (mine) { mine.figure.remove(); }
        mine = null;
        render();
    }

    function leave() {
        tell('Leave');
        stop();
    }

    function close(id) {
        const c = connections.get(id);
        if (!c) { return; }
        connections.delete(id);
        c.pc.close();
        c.tile.figure.remove();
    }

    function make_tile() {
        const figure = document.createElement('figure');
        const picture = document.createElement('video');
        const caption = document.createElement('figcaption');
        picture.autoplay = true;
        picture.playsInline = true;
        figure.append(picture, caption);
        return { figure: figure, picture: picture, caption: caption };
    }

    function send_my_tracks(pc) {
        for (const track of stream.getTracks()) {
            if (!pc.getSenders().some(s => s.track === track)) { pc.addTrack(track, stream); }
        }
    }

    // Sends each bit of sound twice over where the browser can, so that a
    // lost packet is not heard.
    function prefer_redundant_sound(pc) {
        try {
            const codecs = RTCRtpReceiver.getCapabilities('audio').codecs;
            const red = codecs.filter(c => c.mimeType.toLowerCase() === 'audio/red');
            if (!red.length) { return; }
            const ordered = red.concat(codecs.filter(c => !red.includes(c)));
            for (const transceiver of pc.getTransceivers()) {
                if (transceiver.receiver.track.kind === 'audio') {
                    transceiver.setCodecPreferences(ordered);
                }
            }
        } catch (e) {
            console.log('video:', e);
        }
    }

    // Puts sound first, and keeps the picture small whatever the camera gives.
    function tune(pc) {
        for (const sender of pc.getSenders()) {
            if (!sender.track) { continue; }
            const parameters = sender.getParameters();
            if (!parameters.encodings || !parameters.encodings.length) { continue; }
            const encoding = parameters.encodings[0];
            if (sender.track.kind === 'audio') {
                encoding.priority = encoding.networkPriority = 'high';
                encoding.maxBitrate = SOUND_BITS;
            } else {
                // By the shorter side, which is all that a square shows.
                const size = sender.track.getSettings();
                const shorter = Math.min(size.width || SIDE, size.height || SIDE);
                encoding.priority = encoding.networkPriority = 'low';
                encoding.scaleResolutionDownBy = Math.max(1, shorter / SIDE);
                encoding.maxFramerate = FRAMES;
                encoding.maxBitrate = PICTURE_BITS;
            }
            sender.setParameters(parameters).catch(e => console.log('video:', e));
        }
    }

    // Does one thing at a time with a connection, in the order asked.
    function next(c, step) {
        c.queue = c.queue.then(step).catch(e => console.log('video:', e));
    }

    function connect(peer) {
        const pc = new RTCPeerConnection({ iceServers: ice_servers });
        const c = {
            pc: pc, id: peer.id, calls: me < peer.id, queue: Promise.resolve(),
            remote: new MediaStream(), tile: make_tile(),
        };
        connections.set(peer.id, c);
        pc.onicecandidate = e => {
            if (e.candidate && connections.get(c.id) === c) {
                signal(c.id, { candidate: e.candidate });
            }
        };
        pc.ontrack = e => {
            c.remote.addTrack(e.track);
            c.tile.picture.srcObject = c.remote;
            // A browser may refuse to start sound on its own.
            c.tile.picture.play().catch(() => { c.tile.picture.controls = true; });
        };
        pc.onconnectionstatechange = () => {
            if (pc.connectionState === 'connected') { tune(pc); }
            if (pc.connectionState === 'failed' && c.calls) { pc.restartIce(); }
            render();
        };
        if (c.calls) {
            pc.onnegotiationneeded = () => next(c, async () => {
                await pc.setLocalDescription();
                signal(c.id, { description: pc.localDescription });
            });
            // Ask for both, whether or not I have both to give.
            for (const kind of ['audio', 'video']) {
                const track = stream.getTracks().find(t => t.kind === kind);
                if (track) {
                    pc.addTrack(track, stream);
                } else {
                    pc.addTransceiver(kind, { direction: 'recvonly' });
                }
            }
            prefer_redundant_sound(pc);
        }
        (early.get(peer.id) || []).forEach(data => apply(c, data));
        early.delete(peer.id);
    }

    function apply(c, data) {
        next(c, async () => {
            if (data.description) {
                await c.pc.setRemoteDescription(data.description);
                if (data.description.type === 'offer') {
                    send_my_tracks(c.pc);
                    prefer_redundant_sound(c.pc);
                    await c.pc.setLocalDescription();
                    signal(c.id, { description: c.pc.localDescription });
                }
            } else if (data.candidate) {
                await c.pc.addIceCandidate(data.candidate);
            }
        });
    }

    // Makes the connections match who is in the call.
    function reconcile() {
        const there = new Set(peers.map(p => p.id));
        for (const id of Array.from(connections.keys())) {
            if (!there.has(id)) { close(id); }
        }
        for (const id of Array.from(early.keys())) {
            if (!there.has(id)) { early.delete(id); }
        }
        if (me !== null && stream) {
            for (const peer of peers) {
                if (peer.id !== me && allowed.has(peer.person) && !connections.has(peer.id)) {
                    connect(peer);
                }
            }
        }
        render();
    }

    function receive(message) {
        if (message.video === 'joined') {
            if (stream) {
                me = message.id;
            } else {
                tell('Leave');
            }
        } else if (message.video === 'peers') {
            peers = message.peers;
            ice_servers = message.ice_servers;
            reconcile();
        } else if (message.video === 'signal') {
            const c = connections.get(message.from);
            if (c) {
                apply(c, message.data);
            } else if (me !== null) {
                if (!early.has(message.from)) { early.set(message.from, []); }
                early.get(message.from).push(message.data);
            }
        }
    }

    function name_of(peer) {
        return peer.name || peer.seat;
    }

    function button(text, onclick) {
        const b = document.createElement('button');
        b.textContent = text;
        b.onclick = onclick;
        return b;
    }

    function enabled(kind) {
        const track = stream.getTracks().find(t => t.kind === kind);
        return track ? track.enabled : null;
    }

    function toggle(kind) {
        stream.getTracks().filter(t => t.kind === kind).forEach(t => { t.enabled = !t.enabled; });
        render();
    }

    function show_tile(tiles, tile, peer, caption) {
        tile.figure.dataset.seat = peer.seat;
        tile.caption.textContent = caption;
        // Moving a video stops it, so only put in one that is not there.
        if (tile.figure.parentNode !== tiles) { tiles.append(tile.figure); }
    }

    function render() {
        const section = document.getElementById('video');
        if (!section || !supported()) { return; }
        section.hidden = false;
        const tiles = document.getElementById('video-tiles');
        const bar = document.getElementById('video-bar');
        bar.replaceChildren();
        if (trouble) { bar.append(trouble + ' '); }
        if (!stream) {
            const join_button = button(peers.length
                ? 'Join video with ' + peers.map(name_of).join(', ')
                : 'Video', join);
            join_button.disabled = joining;
            bar.append(join_button);
            return;
        }
        const self = peers.find(p => p.id === me);
        if (self) {
            if (!mine) {
                mine = make_tile();
                mine.picture.muted = true;
                mine.figure.className = 'mine';
                mine.picture.srcObject = stream;
            }
            show_tile(tiles, mine, self, 'You');
        }
        for (const peer of peers) {
            if (peer.id === me) { continue; }
            const c = connections.get(peer.id);
            if (c) {
                const connected = c.pc.connectionState === 'connected';
                show_tile(tiles, c.tile, peer, name_of(peer) + (connected ? '' : ' …'));
            } else if (me !== null && !allowed.has(peer.person) && !refused.has(peer.person)) {
                const ask = document.createElement('div');
                ask.append(name_of(peer) + ' (' + peer.seat + ') joined the video. ',
                    button('Allow', () => { allowed.add(peer.person); reconcile(); }),
                    button('No', () => { refused.add(peer.person); render(); }));
                bar.append(ask);
            }
        }
        const sound = enabled('audio'), picture = enabled('video');
        if (sound !== null) {
            bar.append(button(sound ? 'Mute' : 'Unmute', () => toggle('audio')));
        }
        if (picture !== null) {
            bar.append(button(picture ? 'Camera off' : 'Camera on', () => toggle('video')));
        }
        bar.append(button('Leave video', leave));
    }

    document.addEventListener('DOMContentLoaded', render);

    return {
        // How to send to the server.
        attach: send => { send_message = send; },
        receive: receive,
        // Whether the page is in a call, which reloading it would end.
        active: () => !!stream,
        // The socket has come back after being lost.
        reconnected: () => { if (stream) { tell({ Join: { secret: secret() } }); } },
        // The socket is lost.
        disconnected: () => { hang_up(); peers = []; render(); },
        stop: stop,
    };
})();
