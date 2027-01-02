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
//
// The server draws each player's tile, with their name, in their hand, and
// redraws it with the table, so the pieces of a tile that must outlast the
// redrawing are kept here and put in each new drawing: the picture, which is
// a video element, and the box of buttons.  So are the buttons for muting
// someone.  Once I am in, my own controls are in a bar along the bottom.
// Sound is played apart from the pictures, by elements that stay where they
// are, so that nothing done to the page or to the pictures interrupts it.
var video = (function () {
    'use strict';
    // Sound goes ahead of the picture, which is small and square.  Everything
    // is sent once to each of the others: at a full table, under a megabit a
    // second from each browser.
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
    // The people I have muted.
    const silenced = new Set();
    // The connections to others, by what their calls are known by.
    const connections = new Map();
    // What others have sent before there is a connection to give it to.
    const early = new Map();
    // The calls whose owners have said goodbye.
    const ended = new Set();
    // My own tile, which is by my seat whether or not I am in the call.
    let mine = null;
    // The tiles of those asking to join, by their calls.
    const asking = new Map();
    // Whether I have asked not to be shown anyone, and so not to be sent
    // their pictures.
    let hidden = false;
    // How much I have zoomed in on my own picture, which is how the others
    // show it: they scale it in their pages, so it works with any camera.
    const MOST_ZOOM = 3;
    let zoom = clamp_zoom(localStorage.getItem('video zoom'));
    // A picture of me, kept in the browser, to show in place of my camera.
    // It is a small JPEG as a data URL, which is all that others accept.
    let photo = valid_photo(localStorage.getItem('video photo'));
    // The pictures that the players at the table have kept, by seat, as the
    // server passed them on, for it keeps none.  They are shown whether or not
    // anyone is in the call.
    const photos = {};

    // What to make of a zoom, which may be anything that was sent.
    function clamp_zoom(z) {
        z = Number(z);
        return Number.isFinite(z) ? Math.min(MOST_ZOOM, Math.max(1, z)) : 1;
    }

    function valid_photo(p) {
        return typeof p === 'string' && p.length < 40000 &&
            /^data:image\/jpeg;base64,[A-Za-z0-9+\/=]+$/.test(p) ? p : null;
    }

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
        hidden = false;
        clearInterval(looking);
        close_ears();
        for (const call of Array.from(connections.keys())) { close(call); }
        early.clear();
        if (stream) { stream.getTracks().forEach(track => track.stop()); }
        stream = null;
        if (mine) { mine.speaking = false; }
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
        c.sound.remove();
        remove_tile(c.tile);
    }

    // Removes the tiles of `tiles` that `keep` does not want.
    function prune(tiles, keep) {
        for (const [key, tile] of Array.from(tiles)) {
            if (!keep(key, tile)) {
                remove_tile(tile);
                tiles.delete(key);
            }
        }
    }

    function remove_tile(tile) {
        tile.picture.remove();
        tile.controls.remove();
        tile.extras.forEach(e => e.remove());
        tile.figure = null;
    }

    // The seat this page is for, which the server marks by the tile that is
    // mine.
    function my_seat() {
        const tile = document.querySelector('.seattile.mine');
        return tile ? tile.dataset.seat : undefined;
    }

    // The parts of a tile that are kept from one drawing of the table to the
    // next.  `figure` is where it is now drawn, if it is.
    function make_tile() {
        const picture = document.createElement('video');
        const controls = document.createElement('div');
        controls.className = 'controls';
        picture.autoplay = true;
        picture.playsInline = true;
        picture.muted = true;
        // Until there is a picture to show.
        picture.hidden = true;
        return {
            figure: null, picture: picture, controls: controls, extras: [], zoom: 1,
            panel: false, asking: false, speaking: false, quiet: HOLD,
            // Whether the camera is off, and the picture to show instead.
            off: false, photo: null,
            // What its controls were last made from, so as not to make them again.
            key: null,
        };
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
        tile.speaking = tile.quiet < HOLD;
        if (tile.figure) { tile.figure.classList.toggle('speaking', tile.speaking); }
    }

    function show_picture(tile, track) {
        tile.picture.srcObject = new MediaStream([track]);
        tile.picture.hidden = false;
        tile.picture.play().catch(e => console.log('video:', e));
    }

    // A button on someone's picture to mute them, for when their microphone
    // is noisy.  It is remembered whenever they come back.
    function add_mute(c, person) {
        const mute = button('', () => {
            if (silenced.has(person)) { silenced.delete(person); } else { silenced.add(person); }
            show();
        });
        function show() {
            const off = silenced.has(person);
            c.sound.muted = off;
            set_switch(mute, 'volume_up', 'volume_off', !off, (off ? 'Unmute ' : 'Mute ') + c.name);
        }
        mute.classList.add('quiet');
        show();
        c.tile.extras.push(mute);
    }

    // For a browser that will not start someone's sound until asked to.
    function offer_sound(tile, sound) {
        if (tile.extras.some(e => e.classList.contains('ask'))) { return; }
        const ask = button('Play sound', () => {
            sound.play().catch(e => console.log('video:', e));
            ask.remove();
            tile.extras = tile.extras.filter(e => e !== ask);
        });
        ask.classList.add('ask');
        tile.extras.push(ask);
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

    // Puts sound first, keeps the picture small whatever the camera gives, and
    // sends none to someone who is not looking.
    async function tune(c) {
        for (const sender of c.pc.getSenders()) {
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
                encoding.active = c.watching;
            }
            await sender.setParameters(parameters);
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
            call: peer.call, id: peer.id, me: me,
            seat: peer.seat, name: name_of(peer),
            retry: null, gone: null, watching: true,
            tile: make_tile(), sound: document.createElement('audio'),
        };
        c.sound.autoplay = true;
        document.getElementById('video').append(c.sound);
        connections.set(c.call, c);
        add_mute(c, peer.person);
        pc.onicecandidate = e => {
            if (e.candidate && connections.get(c.call) === c) {
                signal(c.id, { candidate: e.candidate });
            }
        };
        pc.ontrack = e => {
            if (e.track.kind === 'video') {
                show_picture(c.tile, e.track);
                return;
            }
            c.sound.srcObject = new MediaStream([e.track]);
            // A browser may refuse to start sound on its own.
            c.sound.play().catch(e => {
                if (e.name === 'NotAllowedError') { offer_sound(c.tile, c.sound); }
            });
        };
        pc.onconnectionstatechange = () => {
            clearTimeout(c.retry);
            if (pc.connectionState === 'connected') {
                next(c, () => tune(c));
                say_state(c);
            }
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
        say_state(c);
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
            } else {
                if (data.zoom !== undefined) {
                    c.tile.zoom = clamp_zoom(data.zoom);
                    if (c.tile.figure) { c.tile.figure.style.setProperty('--zoom', c.tile.zoom); }
                }
                if (data.camera !== undefined && data.camera === c.tile.off) {
                    c.tile.off = !data.camera;
                    render();
                }
                if (data.watching !== undefined && data.watching !== c.watching) {
                    c.watching = data.watching;
                    await tune(c);
                }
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
            if (c.me !== me || c.id !== peer.id) {
                c.me = me;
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
        } else if (message.video === 'photo') {
            const kept = valid_photo(message.photo);
            if (kept) { photos[message.seat] = kept; } else { delete photos[message.seat]; }
            render();
        } else if (message.video === 'resend') {
            // Someone has arrived who has not seen my picture.
            if (photo) { tell({ Photo: photo }); }
        }
    }

    // What the other end should know about my picture: whether I am looking
    // at theirs, and how far in mine is zoomed, and whether my camera is on.
    function say_state(c) {
        signal(c.id, { watching: !hidden, zoom: zoom, camera: enabled('video') !== false });
    }

    function say_state_to_all() {
        for (const c of connections.values()) { say_state(c); }
    }

    // Moving the slider zooms my own picture at once, and the others are told
    // when it is let go.
    function set_zoom(z, done) {
        zoom = clamp_zoom(z);
        if (done) {
            localStorage.setItem('video zoom', zoom);
            say_state_to_all();
            render();
        } else if (mine) {
            // Dragging fires many events, so touch only what changes.
            mine.zoom = zoom;
            if (mine.figure) { mine.figure.style.setProperty('--zoom', zoom); }
        }
    }

    // Hides the pictures, or shows them again.  The sound goes on.
    function hide_pictures(hide) {
        hidden = hide;
        say_state_to_all();
        render();
    }

    function name_of(peer) {
        return peer.name || peer.seat;
    }

    // The icons are Google's Material Symbols (rounded, 24px), under the
    // Apache License 2.0 (https://github.com/google/material-design-icons),
    // copied as the path of each.
    const ICONS = {
        mic: 'M480-400q-50 0-85-35t-35-85v-240q0-50 35-85t85-35q50 0 85 35t35 85v240q0 50-35 85t-85 35Zm0-240Zm-40 480v-83q-92-13-157.5-78T203-479q-2-17 9-29t28-12q17 0 28.5 11.5T284-480q14 70 69.5 115T480-320q72 0 127-45.5T676-480q4-17 15.5-28.5T720-520q17 0 28 12t9 29q-14 91-79 157t-158 79v83q0 17-11.5 28.5T480-120q-17 0-28.5-11.5T440-160Zm40-320q17 0 28.5-11.5T520-520v-240q0-17-11.5-28.5T480-800q-17 0-28.5 11.5T440-760v240q0 17 11.5 28.5T480-480Z',
        mic_off: 'M672-377q-14-8-18-24.5t4-30.5q7-11 11.5-23.5T676-481q4-17 15.5-28t28.5-11q17 0 28 12t9 29q-3 23-10.5 45T727-392q-8 14-24.5 18.5T672-377ZM480-594Zm0-286q50 0 85 35t35 85v190q0 20-12.5 30T560-530q-15 0-27.5-10.5T520-571v-189q0-17-11.5-28.5T480-800q-17 0-28.5 11.5T440-760v30q0 20-12.5 30T400-690q-15 0-27.5-10.5T360-731v-29q0-50 35-85t85-35Zm-40 720v-83q-92-12-157.5-77.5T203-479q-2-17 9-29t28-12q17 0 29 11.5t15 28.5q14 71 69 115.5T480-320q34 0 64.5-10.5T600-360l57 57q-29 23-63.5 39T520-243v83q0 17-11.5 28.5T480-120q-17 0-28.5-11.5T440-160Zm324 76L84-764q-11-11-11-28t11-28q11-11 28-11t28 11l680 680q11 11 11 28t-11 28q-11 11-28 11t-28-11Z',
        videocam: 'M160-160q-33 0-56.5-23.5T80-240v-480q0-33 23.5-56.5T160-800h480q33 0 56.5 23.5T720-720v180l126-126q10-10 22-5t12 19v344q0 14-12 19t-22-5L720-420v180q0 33-23.5 56.5T640-160H160Zm0-80h480v-480H160v480Zm0 0v-480 480Z',
        videocam_off: 'm720-540 126-126q10-10 22-5t12 19v344q0 14-12 19t-22-5L720-420q0 17-11.5 28.5T680-380q-17 0-28.5-11.5T640-420v-300H360q-20 0-30-12.5T320-760q0-15 10-27.5t30-12.5h280q33 0 56.5 23.5T720-720v180Zm74 486L54-794q-11-11-11-28t11-28q11-11 28-11t28 11l740 740q11 11 11 28t-11 28q-11 11-28 11t-28-11ZM498-575ZM382-464ZM160-800l80 80h-80v480h480v-80l80 80q0 33-23.5 56.5T640-160H160q-33 0-56.5-23.5T80-240v-480q0-33 23.5-56.5T160-800Z',
        // Material Symbols "person", "image", "delete" and "close".
        person: 'M480-480q-66 0-113-47t-47-113q0-66 47-113t113-47q66 0 113 47t47 113q0 66-47 113t-113 47ZM160-240v-32q0-34 17.5-62.5T224-378q62-31 126-46.5T480-440q66 0 130 15.5T736-378q29 15 46.5 43.5T800-272v32q0 33-23.5 56.5T720-160H240q-33 0-56.5-23.5T160-240Zm80 0h480v-32q0-11-5.5-20T700-306q-54-27-109-40.5T480-360q-56 0-111 13.5T260-306q-9 5-14.5 14t-5.5 20v32Zm240-320q33 0 56.5-23.5T560-640q0-33-23.5-56.5T480-720q-33 0-56.5 23.5T400-640q0 33 23.5 56.5T480-560Zm0-80Zm0 400Z',
        image: 'M200-120q-33 0-56.5-23.5T120-200v-560q0-33 23.5-56.5T200-840h560q33 0 56.5 23.5T840-760v560q0 33-23.5 56.5T760-120H200Zm0-80h560v-560H200v560Zm40-80h480L570-480 450-320l-90-120-120 160Zm-40 80v-560 560Z',
        delete: 'M280-120q-33 0-56.5-23.5T200-200v-520h-40v-80h200v-40h240v40h200v80h-40v520q0 33-23.5 56.5T680-120H280Zm400-600H280v520h400v-520ZM360-280h80v-360h-80v360Zm160 0h80v-360h-80v360ZM280-720v520-520Z',
        close: 'm256-200-56-56 224-224-224-224 56-56 224 224 224-224 56 56-224 224 224 224-56 56-224-224-224 224Z',
        photo_camera: 'M480-260q75 0 127.5-52.5T660-440q0-75-52.5-127.5T480-620q-75 0-127.5 52.5T300-440q0 75 52.5 127.5T480-260Zm0-80q-42 0-71-29t-29-71q0-42 29-71t71-29q42 0 71 29t29 71q0 42-29 71t-71 29ZM160-120q-33 0-56.5-23.5T80-200v-480q0-33 23.5-56.5T160-760h126l50-54q11-12 26.5-19t32.5-7h170q17 0 32.5 7t26.5 19l50 54h126q33 0 56.5 23.5T880-680v480q0 33-23.5 56.5T800-120H160Zm0-80h640v-480H638l-73-80H395l-73 80H160v480Zm320-240Z',
        call_end: 'm136-304-92-90q-12-12-12-28t12-28q88-95 203-142.5T480-640q118 0 232.5 47.5T916-450q12 12 12 28t-12 28l-92 90q-11 11-25.5 12t-26.5-8l-116-88q-8-6-12-14t-4-18v-114q-38-12-78-19t-82-7q-42 0-82 7t-78 19v114q0 10-4 18t-12 14l-116 88q-12 9-26.5 8T136-304Zm104-198q-29 15-56 34.5T128-424l40 40 72-56v-62Zm480 2v60l72 56 40-38q-29-26-56-45t-56-33Zm-480-2Zm480 2Z',
        volume_up: 'M760-481q0-83-44-151.5T598-735q-15-7-22-21.5t-2-29.5q6-16 21.5-23t31.5 0q97 43 155 131.5T840-481q0 108-58 196.5T627-153q-16 7-31.5 0T574-176q-5-15 2-29.5t22-21.5q74-34 118-102.5T760-481ZM280-360H160q-17 0-28.5-11.5T120-400v-160q0-17 11.5-28.5T160-600h120l132-132q19-19 43.5-8.5T480-703v446q0 27-24.5 37.5T412-228L280-360Zm380-120q0 42-19 79.5T591-339q-10 6-20.5.5T560-356v-250q0-12 10.5-17.5t20.5.5q31 25 50 63t19 80ZM400-606l-86 86H200v80h114l86 86v-252ZM300-480Z',
        volume_off: 'M671-177q-11 7-22 13t-23 11q-15 7-30.5 0T574-176q-6-15 1.5-29.5T598-227q7-3 13-6.5t12-7.5L480-368v111q0 27-24.5 37.5T412-228L280-360H160q-17 0-28.5-11.5T120-400v-160q0-17 11.5-28.5T160-600h88L84-764q-11-11-11-28t11-28q11-11 28-11t28 11l680 680q11 11 11 28t-11 28q-11 11-28 11t-28-11l-93-93Zm89-304q0-83-44-151.5T598-735q-15-7-22-21.5t-2-29.5q6-16 21.5-23t31.5 0q97 43 155 131t58 197q0 33-6 65.5T817-353q-8 22-24.5 27.5t-30.5.5q-14-5-22.5-18t-.5-30q11-26 16-52.5t5-55.5ZM591-623q33 21 51 63t18 80v10q0 5-1 10-2 13-14 17t-22-6l-51-51q-6-6-9-13.5t-3-15.5v-77q0-12 10.5-17.5t20.5.5Zm-201-59q-6-6-6-14t6-14l22-22q19-19 43.5-8.5T480-703v63q0 14-12 19t-22-5l-56-56Zm10 328v-94l-72-72H200v80h114l86 86Zm-36-130Z',
        visibility: 'M480-320q75 0 127.5-52.5T660-500q0-75-52.5-127.5T480-680q-75 0-127.5 52.5T300-500q0 75 52.5 127.5T480-320Zm0-72q-45 0-76.5-31.5T372-500q0-45 31.5-76.5T480-608q45 0 76.5 31.5T588-500q0 45-31.5 76.5T480-392Zm0 192q-134 0-244.5-72T61-462q-5-9-7.5-18.5T51-500q0-10 2.5-19.5T61-538q64-118 174.5-190T480-800q134 0 244.5 72T899-538q5 9 7.5 18.5T909-500q0 10-2.5 19.5T899-462q-64 118-174.5 190T480-200Zm0-300Zm0 220q113 0 207.5-59.5T832-500q-50-101-144.5-160.5T480-720q-113 0-207.5 59.5T128-500q50 101 144.5 160.5T480-280Z',
        visibility_off: 'M607-627q29 29 42.5 66t9.5 76q0 15-11 25.5T622-449q-15 0-25.5-10.5T586-485q5-26-3-50t-25-41q-17-17-41-26t-51-4q-15 0-25.5-11T430-643q0-15 10.5-25.5T466-679q38-4 75 9.5t66 42.5Zm-127-93q-19 0-37 1.5t-36 5.5q-17 3-30.5-5T358-742q-5-16 3.5-31t24.5-18q23-5 46.5-7t47.5-2q137 0 250.5 72T904-534q4 8 6 16.5t2 17.5q0 9-1.5 17.5T905-466q-18 40-44.5 75T802-327q-12 11-28 9t-26-16q-10-14-8.5-30.5T753-392q24-23 44-50t35-58q-50-101-144.5-160.5T480-720Zm0 520q-134 0-245-72.5T60-463q-5-8-7.5-17.5T50-500q0-10 2-19t7-18q20-40 46.5-76.5T166-680l-83-84q-11-12-10.5-28.5T84-820q11-11 28-11t28 11l680 680q11 11 11.5 27.5T820-84q-11 11-28 11t-28-11L624-222q-35 11-71 16.5t-73 5.5ZM222-624q-29 26-53 57t-41 67q50 101 144.5 160.5T480-280q20 0 39-2.5t39-5.5l-36-38q-11 3-21 4.5t-21 1.5q-75 0-127.5-52.5T300-500q0-11 1.5-21t4.5-21l-84-82Zm319 93Zm-151 75Z',
    };

    function icon(name) {
        return '<svg xmlns="http://www.w3.org/2000/svg" viewBox="0 -960 960 960" ' +
            'width="20" height="20" fill="currentColor" aria-hidden="true"><path d="' +
            ICONS[name] + '"/></svg>';
    }

    function button(text, onclick, title) {
        const b = document.createElement('button');
        b.textContent = text;
        b.onclick = onclick;
        b.title = title || '';
        return b;
    }

    // A round button with an icon.
    function icon_button(name, title, onclick) {
        const b = button('', onclick, title);
        b.innerHTML = icon(name);
        return b;
    }

    // A round button for something I can turn on and off, in red while it is off.
    function switch_button(on_icon, off_icon, on, title, onclick) {
        const b = button('', onclick);
        set_switch(b, on_icon, off_icon, on, title);
        return b;
    }

    function set_switch(b, on_icon, off_icon, on, title) {
        b.innerHTML = icon(on ? on_icon : off_icon);
        b.classList.toggle('off', !on);
        b.title = title;
    }

    function enabled(kind) {
        const track = stream.getTracks().find(t => t.kind === kind);
        return track ? track.enabled : null;
    }

    function toggle(kind) {
        stream.getTracks().filter(t => t.kind === kind).forEach(t => { t.enabled = !t.enabled; });
        if (kind === 'video') { say_state_to_all(); }
        render();
    }

    // Shows `url`, if there is one, in place of the icon on a tile.
    function show_photo(figure, url) {
        // The strip of tricks has a place for the same picture.
        const faces = document.querySelectorAll(`.trickstrip .face[data-seat="${figure.dataset.seat}"]`);
        for (const element of [figure, ...faces]) {
            element.classList.toggle('photo', !!url);
            if (url) { element.style.setProperty('--photo', 'url("' + url + '")'); }
        }
    }

    // Puts the parts of a tile that are kept into the tile that the server
    // drew at `seat`, if it drew one.  The caption says what is wrong, or for a
    // tile of words, what they are.
    function show_tile(tile, seat, caption) {
        const figure = document.querySelector(`.seattile[data-seat="${seat}"]`);
        tile.figure = figure;
        if (!figure) { return; }
        figure.classList.toggle('panel', tile.panel);
        figure.classList.toggle('asking', tile.asking);
        figure.classList.toggle('speaking', tile.speaking);
        figure.style.setProperty('--zoom', tile.zoom);
        figure.classList.toggle('off', tile.off);
        show_photo(figure, tile.photo || photos[seat]);
        figure.querySelector('.caption').textContent = caption;
        const shot = figure.querySelector('.shot');
        if (tile.picture.parentNode !== shot) {
            shot.prepend(tile.picture);
            if (!tile.picture.hidden) {
                tile.picture.play().catch(e => console.log('video:', e));
            }
        }
        const controls = figure.querySelector(':scope > .controls');
        if (controls !== tile.controls) { controls.replaceWith(tile.controls); }
        figure.append(...tile.extras.filter(e => e.parentNode !== figure));
    }

    // My own controls: the way in, by my seat, and once I am in, along the
    // bottom of the page, where they stay put as it scrolls.
    function show_my_controls() {
        mine.panel = !stream;
        // They are made again only when something they show has changed, so
        // that a click is not lost to the table being redrawn.
        const key = JSON.stringify([!!stream, joining, hidden, peers.map(name_of),
            stream && enabled('audio'), stream && enabled('video')]);
        if (key === mine.key) { return; }
        mine.key = key;
        const bar = document.getElementById('video-bar');
        bar.replaceChildren();
        mine.controls.replaceChildren();
        if (stream) {
            show_call_bar(bar);
        } else {
            show_join_button(mine.controls);
        }
    }

    function show_join_button(controls) {
        const names = peers.map(name_of);
        const join_button = button(joining ? 'Starting…'
            : names.length ? 'Join call with ' + names.join(', ') : 'Join call', join);
        join_button.disabled = joining;
        controls.append(join_button);
    }

    // What `source`, a video or a picture, shows now, zoomed by `z` into its
    // middle, as a small square JPEG that the others accept as a picture of
    // me, or null if it shows nothing yet.
    function capture(source, z) {
        const width = source && (source.videoWidth || source.naturalWidth);
        const height = source && (source.videoHeight || source.naturalHeight);
        if (!width || !height) { return null; }
        const SIZE = 128;
        const side = Math.min(width, height) / z;
        const canvas = document.createElement('canvas');
        canvas.width = canvas.height = SIZE;
        canvas.getContext('2d').drawImage(source,
            (width - side) / 2, (height - side) / 2, side, side,
            0, 0, SIZE, SIZE);
        return valid_photo(canvas.toDataURL('image/jpeg', 0.8));
    }

    // Keeps `p` as the picture of me that is shown when my camera is off, or
    // none if it is null, and tells the others.
    function set_photo(p) {
        photo = p;
        if (p) {
            localStorage.setItem('video photo', p);
        } else {
            localStorage.removeItem('video photo');
        }
        tell({ Photo: p });
        show_photo_settings();
        render();
    }

    // Keeps what my camera shows now, as zoomed, as the picture of me.
    function take_photo() {
        const p = capture(mine && mine.picture, zoom);
        if (!p) { return; }
        set_photo(p);
        // A flash on the tile, so that it can be seen that a picture was taken.
        if (mine.figure) {
            mine.figure.classList.remove('snap');
            void mine.figure.offsetWidth;
            mine.figure.classList.add('snap');
        }
    }

    // The camera, opened only to show what a new picture of me would be, in
    // the photo's dialog, and closed again as soon as one is kept or not.
    let preview = null;
    // How many times the camera has been asked for or closed, so that a
    // camera that opens after the dialog was closed, or after it was asked
    // for again, is closed at once.
    let preview_asked = 0;

    function stop_preview() {
        preview_asked += 1;
        if (preview) {
            preview.getTracks().forEach(t => t.stop());
            preview = null;
        }
    }

    // The picture of me that is kept, in the settings, where the page leaves
    // room for it: kept here and put in each page the server draws.
    const photo_box = document.createElement('div');
    photo_box.className = 'my-photo';
    show_photo_settings();

    function place_photo_settings() {
        const place = document.getElementById('photo-settings');
        if (!place || place.contains(photo_box)) { return; }
        place.append(photo_box);
    }

    // Shows in the settings the picture of me that is kept, or an icon if
    // there is none.
    function show_photo_settings() {
        if (photo) {
            const picture = document.createElement('img');
            picture.src = photo;
            picture.alt = 'My profile photo';
            photo_box.replaceChildren(picture);
        } else {
            photo_box.innerHTML = icon('person');
        }
    }

    // The dialog in which I change the picture of me: a menu of the ways to,
    // and then the new picture, to zoom in on and keep.  It is outside the
    // page that the server draws, so that a redraw leaves it alone, and it is
    // made the first time it is wanted, since this script runs before the
    // page's body is read.
    let photo_dialog = null;
    let photo_sheet = null;

    function show_in_photo_dialog(...children) {
        if (!photo_dialog) {
            photo_dialog = document.createElement('dialog');
            photo_dialog.id = 'photo-dialog';
            photo_dialog.setAttribute('aria-label', 'Profile photo');
            photo_sheet = document.createElement('div');
            photo_dialog.append(photo_sheet);
            // Closing it, by Escape too, turns off a camera opened in it.
            photo_dialog.addEventListener('close', stop_preview);
            // A click outside the sheet, on the backdrop, closes it, but not
            // the end of a drag that began in the sheet, such as on the zoom
            // slider, which the browser also sends to the dialog as a click.
            let pressed_outside = false;
            photo_dialog.addEventListener('pointerdown', e => {
                pressed_outside = e.target === photo_dialog;
            });
            photo_dialog.addEventListener('click', e => {
                if (e.target === photo_dialog && pressed_outside) { photo_dialog.close(); }
            });
            document.body.append(photo_dialog);
        }
        photo_sheet.replaceChildren(...children);
        if (!photo_dialog.open) { photo_dialog.showModal(); }
    }

    // A line of the menu, with an icon.
    function menu_item(name, text, onclick) {
        const b = button('', onclick);
        b.className = 'item';
        b.innerHTML = icon(name);
        b.append(text);
        return b;
    }

    // The menu of the ways to change the picture of me, with `note`, if
    // given, to say why the last one did not work.
    function edit_photo(note) {
        stop_preview();
        const title = document.createElement('h3');
        title.textContent = 'Profile photo';
        const items = [title];
        if (navigator.mediaDevices && navigator.mediaDevices.getUserMedia) {
            items.push(menu_item('photo_camera', 'Take a photo', preview_photo));
        }
        items.push(menu_item('image', 'Upload a photo', upload_photo));
        if (photo) {
            const remove = menu_item('delete', 'Remove photo', () => {
                set_photo(null);
                photo_dialog.close();
            });
            remove.classList.add('remove');
            items.push(remove);
        }
        if (typeof note === 'string') {
            const p = document.createElement('p');
            p.className = 'note';
            p.textContent = note;
            items.push(p);
        }
        const cancel = menu_item('close', 'Cancel', () => photo_dialog.close());
        cancel.classList.add('cancel');
        items.push(cancel);
        show_in_photo_dialog(...items);
    }

    // Shows what the camera sees, to zoom in on and keep.
    async function preview_photo() {
        stop_preview();
        const asked = preview_asked;
        let opened;
        try {
            opened = await navigator.mediaDevices.getUserMedia({
                video: { width: { ideal: SIDE }, height: { ideal: SIDE }, aspectRatio: { ideal: 1 } },
            });
        } catch (e) {
            if (asked === preview_asked) { edit_photo('The camera could not be opened.'); }
            return;
        }
        if (asked !== preview_asked) {
            opened.getTracks().forEach(t => t.stop());
            return;
        }
        preview = opened;
        const video = document.createElement('video');
        video.muted = true;
        video.playsInline = true;
        video.autoplay = true;
        video.srcObject = opened;
        zoom_to_keep(video);
    }

    // Asks for a picture from this device, and shows it to zoom in on and
    // keep, as one from the camera is.
    function upload_photo() {
        stop_preview();
        const asked = preview_asked;
        const input = document.createElement('input');
        input.type = 'file';
        input.accept = 'image/*';
        input.onchange = () => {
            const file = input.files && input.files[0];
            if (!file || asked !== preview_asked) { return; }
            const url = URL.createObjectURL(file);
            const picture = document.createElement('img');
            picture.alt = 'The picture';
            picture.onload = () => {
                URL.revokeObjectURL(url);
                if (asked === preview_asked) { zoom_to_keep(picture); }
            };
            picture.onerror = () => {
                URL.revokeObjectURL(url);
                if (asked === preview_asked) { edit_photo('That is not a picture that can be shown.'); }
            };
            picture.src = url;
        };
        input.click();
    }

    // Shows `source`, the camera's video or an uploaded picture, in the
    // dialog with a slider to zoom in on its middle, and buttons to keep
    // what it shows as the picture of me or not.
    function zoom_to_keep(source) {
        let z = zoom;
        source.style.transform = 'scale(' + z + ')';
        const frame = document.createElement('div');
        frame.className = 'my-photo';
        frame.append(source);
        const slider = zoom_slider();
        slider.value = z;
        slider.oninput = slider.onchange = () => {
            z = clamp_zoom(slider.value);
            source.style.transform = 'scale(' + z + ')';
        };
        const keep = button('Keep', () => {
            const p = capture(source, z);
            if (p) { set_photo(p); }
            photo_dialog.close();
        });
        keep.className = 'keep';
        const buttons = document.createElement('div');
        buttons.className = 'buttons';
        buttons.append(button('Cancel', () => photo_dialog.close()), keep);
        show_in_photo_dialog(frame, slider, buttons);
    }

    // How far in to zoom on my picture, for the others and for me.
    function zoom_slider() {
        const slider = document.createElement('input');
        slider.type = 'range';
        slider.min = 1;
        slider.max = MOST_ZOOM;
        slider.step = 0.1;
        slider.value = zoom;
        slider.title = 'Zoom in on my picture';
        slider.oninput = () => set_zoom(slider.value, false);
        slider.onchange = () => set_zoom(slider.value, true);
        return slider;
    }

    function show_call_bar(bar) {
        if (enabled('audio') !== null) {
            bar.append(switch_button('mic', 'mic_off', enabled('audio'),
                enabled('audio') ? 'Mute my microphone' : 'Unmute my microphone',
                () => toggle('audio')));
        }
        if (enabled('video') !== null) {
            bar.append(switch_button('videocam', 'videocam_off', enabled('video'),
                enabled('video') ? 'Turn my camera off' : 'Turn my camera on',
                () => toggle('video')));
            bar.append(zoom_slider());
            if (enabled('video')) {
                bar.append(icon_button('photo_camera',
                    'Keep a picture of me to show when my camera is off', take_photo));
            }
        }
        bar.append(switch_button('visibility', 'visibility_off', !hidden,
            hidden ? 'Show video' : 'Hide video', () => hide_pictures(!hidden)));
        const end = icon_button('call_end', 'Leave call', leave);
        end.classList.add('leave');
        bar.append(end);
    }

    // Asks, by someone's seat, whether to let them in.
    function ask_about(peer) {
        let tile = asking.get(peer.call);
        if (!tile) {
            tile = make_tile();
            tile.asking = true;
            tile.panel = true;
            asking.set(peer.call, tile);
        }
        const declined = refused.has(peer.person);
        const key = declined + name_of(peer);
        if (tile.key !== key) {
            tile.key = key;
            tile.controls.replaceChildren();
            tile.controls.append(button('Allow', () => {
                allowed.add(peer.person);
                refused.delete(peer.person);
                reconcile();
            }, 'Connect to ' + name_of(peer)));
            if (!declined) {
                tile.controls.append(button('No', () => {
                    refused.add(peer.person);
                    render();
                }, 'Do not connect to ' + name_of(peer)));
            }
        }
        show_tile(tile, peer.seat, declined ? 'Not let in' : 'Asking to join');
    }

    function render() {
        if (!document.getElementById('video')) { return; }
        // Pictures are seen even where nothing can be called.
        if (supported()) { render_call(); }
        const taken = new Set([mine, ...asking.values(), ...Array.from(connections.values(), c => c.tile)]
            .map(tile => tile && tile.figure));
        for (const figure of document.querySelectorAll('.seattile[data-seat]')) {
            if (!taken.has(figure)) { show_photo(figure, photos[figure.dataset.seat]); }
        }
    }

    function render_call() {
        document.body.classList.toggle('pictures-hidden', hidden);
        const seat = my_seat();
        if (seat) {
            if (!mine) {
                mine = make_tile();
            }
            mine.zoom = zoom;
            mine.photo = photo;
            mine.off = !!stream && enabled('video') === false;
            const camera = stream && stream.getTracks().find(t => t.kind === 'video');
            if (camera && !mine.shown) {
                show_picture(mine, camera);
                mine.shown = true;
            } else if (!stream && mine.shown) {
                mine.picture.srcObject = null;
                mine.picture.hidden = true;
                mine.shown = false;
            }
            show_my_controls();
            show_tile(mine, seat, stream ? '' : trouble);
        }
        for (const c of connections.values()) {
            const connected = c.pc.connectionState === 'connected';
            show_tile(c.tile, c.seat, connected ? '' : 'connecting…');
        }
        const wanted = new Set();
        if (me !== null && stream) {
            for (const peer of peers) {
                if (peer.id !== me && !allowed.has(peer.person) &&
                    !connections.has(peer.call) && !ended.has(peer.call)) {
                    wanted.add(peer.call);
                    ask_about(peer);
                }
            }
        }
        prune(asking, call => wanted.has(call));
    }

    document.addEventListener('DOMContentLoaded', () => { place_photo_settings(); render(); });
    // Closing the tab leaves the call.
    window.addEventListener('pagehide', () => { if (stream) { leave(); } });

    return {
        // How to send to the server.
        attach: send => { send_message = send; },
        receive: receive,
        // The table has been drawn anew.
        updated: () => { place_photo_settings(); render(); },
        // Whether the page is in a call, which reloading it would end.
        active: () => !!stream,
        // The socket has opened, the first time or after being lost.  The
        // server keeps no picture, so mine is sent again.
        opened: () => { if (photo) { tell({ Photo: photo }); } },
        // The socket has come back after being lost.
        reconnected: () => { if (stream) { ask_to_join(); } },
        // The socket is lost.  The connections carry on without it.
        disconnected: () => { me = null; peers = []; render(); },
        // The table is gone: the call ends, and the camera opened for a new
        // picture of me is closed.
        stop: () => { stop(); if (photo_dialog) { photo_dialog.close(); } },
        // Opens the menu of the ways to change the picture of me.
        edit_photo: () => edit_photo(),
    };
})();
