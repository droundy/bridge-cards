// Video between the players at a table.  Each browser connects to each of the
// others, and the server only says who is in the call and passes along what
// the browsers tell each other (see video.rs), over the socket of the seat.
//
// Of two browsers, the one that joined first makes the offers and the other
// answers them, so the two never offer at once.  A browser connects only to
// people its player has agreed to: those who were in the call when the player
// joined it, and those the player has since allowed.
//
// Hearing each other matters most, so a connection does not depend on the
// socket to the server.  Losing the socket leaves the connections as they are,
// and they are matched up again when it is back.
var video = (function () {
    'use strict';
    // Sound goes ahead of the picture, which is small and square.  Everything is sent once to each of the
    // others: at a full table, under a megabit a second from each browser.
    const SIDE = 200, FRAMES = 15, PICTURE_BITS = 100000, SOUND_BITS = 32000;
    // How long, in milliseconds, to wait for a break in a connection to heal
    // by itself, and for someone the server has lost to come back.
    const RETRY = 4000, GIVE_UP = 30000;
    // Who is speaking is looked at this often, in milliseconds.  Sound louder
    // than LOUD, as a part of full scale, is taken for speech, and its tile
    // stays highlighted for HOLD looks so as not to flicker between words.
    const LOOK = 150, LOUD = 0.01, HOLD = 4;
    let send_message = null;
    // Who is in the call, as the server last said.
    let peers = [];
    let ice_servers = [];
    // My number in the call, while the server has me in it.
    let me = null;
    // My camera and microphone, while I am in the call or trying to be.
    let stream = null;
    // What this call of mine is known by, kept until I leave it.
    let call_secret = null;
    let joining = false;
    // For measuring my own microphone, and the timer that looks.
    let ears = null, microphone = null, looking = null;
    let trouble = '';
    const allowed = new Set(), refused = new Set();
    // The connections to others, by what their calls are known by.
    const connections = new Map();
    // What others have sent before there is a connection to give it to.
    const early = new Map();
    // The calls whose owners have said goodbye.
    const ended = new Set();
    let mine = null;

    function supported() {
        return !!(window.RTCPeerConnection && navigator.mediaDevices &&
            navigator.mediaDevices.getUserMedia);
    }

    function random() {
        return Array.from(crypto.getRandomValues(new Uint8Array(16)),
            b => b.toString(16).padStart(2, '0')).join('');
    }

    // What others know this tab by.  Only the server sees it.
    function secret() {
        let kept = sessionStorage.getItem('video secret');
        if (!kept) {
            kept = random();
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

    function ask_to_join() {
        tell({ Join: { secret: secret(), call: call_secret } });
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
        // Made now, since some browsers allow it only in answer to a click.
        open_ears();
        render();
        try {
            stream = await camera();
        } catch (e) {
            console.log('video: no camera or microphone', e);
            trouble = 'No camera or microphone: ' + e.message;
            joining = false;
            close_ears();
            render();
            return;
        }
        joining = false;
        allowed.clear();
        refused.clear();
        there.forEach(person => allowed.add(person));
        call_secret = random();
        listen();
        ask_to_join();
        render();
    }

    function stop() {
        me = null;
        clearInterval(looking);
        close_ears();
        for (const call of Array.from(connections.keys())) { close(call); }
        early.clear();
        if (stream) { stream.getTracks().forEach(track => track.stop()); }
        stream = null;
        if (mine) { mine.figure.remove(); }
        mine = null;
        render();
    }

    function leave() {
        // So that the others need not wait to see whether I come back.
        for (const c of connections.values()) { signal(c.id, { bye: true }); }
        tell('Leave');
        stop();
    }

    function close(call) {
        const c = connections.get(call);
        if (!c) { return; }
        connections.delete(call);
        clearTimeout(c.retry);
        clearTimeout(c.gone);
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
        return { figure: figure, picture: picture, caption: caption, quiet: HOLD };
    }

    // My own microphone is measured here, so that I can see that it is picked
    // up even before anyone else is in the call.  It is not connected to the
    // speakers.  The others' sound is played by their videos and not through
    // here, which would stop the browser cancelling its echo.
    function open_ears() {
        try {
            ears = new AudioContext();
            ears.resume().catch(e => console.log('video:', e));
        } catch (e) {
            console.log('video:', e);
        }
    }

    function close_ears() {
        if (ears) { ears.close().catch(e => console.log('video:', e)); }
        ears = null;
        microphone = null;
    }

    // Highlights whoever is speaking, from now until I leave.
    function listen() {
        try {
            const analyser = ears.createAnalyser();
            ears.createMediaStreamSource(stream).connect(analyser);
            microphone = { analyser: analyser, samples: new Float32Array(analyser.fftSize) };
        } catch (e) {
            console.log('video:', e);
        }
        looking = setInterval(() => {
            if (mine) { show_speaking(mine, my_level()); }
            for (const c of connections.values()) { show_speaking(c.tile, their_level(c)); }
        }, LOOK);
    }

    function my_level() {
        if (!microphone) { return 0; }
        const samples = microphone.samples;
        microphone.analyser.getFloatTimeDomainData(samples);
        return Math.sqrt(samples.reduce((sum, x) => sum + x * x, 0) / samples.length);
    }

    // How loud the sound arriving from someone is, which comes with it.
    function their_level(c) {
        // A broken connection would go on showing the last thing it heard.
        if (c.pc.connectionState !== 'connected') { return 0; }
        let level = 0;
        for (const receiver of c.pc.getReceivers()) {
            if (receiver.track.kind !== 'audio' || !receiver.getSynchronizationSources) {
                continue;
            }
            for (const source of receiver.getSynchronizationSources()) {
                level = Math.max(level, source.audioLevel || 0);
            }
        }
        return level;
    }

    function show_speaking(tile, level) {
        tile.quiet = level > LOUD ? 0 : tile.quiet + 1;
        tile.figure.classList.toggle('speaking', tile.quiet < HOLD);
    }

    // A slider under someone's picture, to turn them down.  Some devices,
    // iPhones among them, give pages no say in the volume, and get none.
    function add_volume(tile, name) {
        tile.picture.volume = 0.5;
        const adjustable = tile.picture.volume === 0.5;
        tile.picture.volume = 1;
        if (!adjustable) { return; }
        const slider = document.createElement('input');
        slider.type = 'range';
        slider.min = 0;
        slider.max = 1;
        slider.step = 0.05;
        slider.value = 1;
        slider.title = 'Volume of ' + name;
        slider.oninput = () => { tile.picture.volume = Number(slider.value); };
        tile.figure.append(slider);
    }

    // For a browser that will not start someone's sound until asked to.
    function offer_sound(tile) {
        if (tile.ask) { return; }
        tile.ask = button('Play sound', () => {
            tile.picture.play().catch(e => console.log('video:', e));
            tile.ask.remove();
            tile.ask = null;
        });
        tile.figure.append(tile.ask);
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
            pc: pc, calls: me < peer.id, queue: Promise.resolve(),
            call: peer.call, id: peer.id, session: me + ':' + peer.id,
            seat: peer.seat, name: name_of(peer),
            retry: null, gone: null,
            remote: new MediaStream(), tile: make_tile(),
        };
        connections.set(c.call, c);
        add_volume(c.tile, c.name);
        pc.onicecandidate = e => {
            if (e.candidate && connections.get(c.call) === c) {
                signal(c.id, { candidate: e.candidate });
            }
        };
        pc.ontrack = e => {
            c.remote.addTrack(e.track);
            c.tile.picture.srcObject = c.remote;
            // A browser may refuse to start sound on its own.  The second
            // track to arrive also interrupts starting the first, which is
            // no refusal.
            c.tile.picture.play().catch(e => {
                if (e.name === 'NotAllowedError') { offer_sound(c.tile); }
            });
        };
        pc.onconnectionstatechange = () => {
            clearTimeout(c.retry);
            if (pc.connectionState === 'connected') { tune(pc); }
            // Look for another way through, as after changing networks.
            if (pc.connectionState === 'failed' && c.calls) { pc.restartIce(); }
            if (pc.connectionState === 'disconnected' && c.calls) {
                c.retry = setTimeout(() => pc.restartIce(), RETRY);
            }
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
        (early.get(c.call) || []).forEach(data => apply(c, data));
        early.delete(c.call);
    }

    // The server lost one of us and has found us again, so something said
    // between us may not have arrived, and the relay may be a new one.
    function resume(c) {
        try {
            c.pc.setConfiguration({ iceServers: ice_servers });
        } catch (e) {
            console.log('video:', e);
        }
        if (!c.calls) { return; }
        if (c.pc.signalingState === 'have-local-offer') {
            // No answer came, so say it again.
            signal(c.id, { description: c.pc.localDescription });
        } else if (c.pc.connectionState !== 'connected') {
            c.pc.restartIce();
        }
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
        // While I am not in it, as when my socket has just been replaced,
        // there is nothing to go by.
        if (me === null) {
            render();
            return;
        }
        const there = new Map(peers.map(p => [p.call, p]));
        for (const [call, c] of connections) {
            const peer = there.get(call);
            if (!peer) {
                // They may only have lost their socket, and be heard still.
                if (c.gone === null) {
                    c.gone = setTimeout(() => { close(call); render(); }, GIVE_UP);
                }
                continue;
            }
            clearTimeout(c.gone);
            c.gone = null;
            c.seat = peer.seat;
            c.name = name_of(peer);
            const session = me + ':' + peer.id;
            if (c.session !== session) {
                c.session = session;
                c.id = peer.id;
                resume(c);
            }
        }
        for (const call of Array.from(early.keys())) {
            if (!there.has(call)) { early.delete(call); }
        }
        if (stream) {
            for (const peer of peers) {
                if (peer.id !== me && allowed.has(peer.person) &&
                    !connections.has(peer.call) && !ended.has(peer.call)) {
                    connect(peer);
                }
            }
        }
        render();
    }

    function receive_signal(from, data) {
        const peer = peers.find(p => p.id === from);
        if (me === null || !peer) { return; }
        if (data.bye) {
            ended.add(peer.call);
            early.delete(peer.call);
            close(peer.call);
            render();
            return;
        }
        const c = connections.get(peer.call);
        if (c) {
            apply(c, data);
        } else {
            if (!early.has(peer.call)) { early.set(peer.call, []); }
            early.get(peer.call).push(data);
        }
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
            receive_signal(message.from, message.data);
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

    function show_tile(tiles, tile, seat, caption) {
        tile.figure.dataset.seat = seat;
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
            show_tile(tiles, mine, self.seat, 'You');
        }
        for (const c of connections.values()) {
            const connected = c.pc.connectionState === 'connected';
            show_tile(tiles, c.tile, c.seat, c.name + (connected ? '' : ' …'));
        }
        for (const peer of peers) {
            if (me !== null && peer.id !== me &&
                !allowed.has(peer.person) && !refused.has(peer.person)) {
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
    // Closing the tab leaves the call.
    window.addEventListener('pagehide', () => { if (stream) { leave(); } });

    return {
        // How to send to the server.
        attach: send => { send_message = send; },
        receive: receive,
        // Whether the page is in a call, which reloading it would end.
        active: () => !!stream,
        // The socket has come back after being lost.
        reconnected: () => { if (stream) { ask_to_join(); } },
        // The socket is lost.  The connections carry on without it.
        disconnected: () => { me = null; peers = []; render(); },
        stop: stop,
    };
})();
