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
// Each player's picture is in their hand, which the server redraws, so the
// pictures are moved into each new drawing.  The name that the server writes
// in the hand is moved onto the picture, so that it is shown once.  So are the
// controls: whoever is asking to be let in, and the way in for me, are in
// their hands, and so is the button for muting someone.  Once I am in, my own
// controls are in a bar along the bottom.  Sound is played apart from the pictures, by elements that
// stay where they are, so that nothing done to the page or to the pictures
// interrupts it.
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
    // The tiles of the seats that nobody is in the call from, by seat, while
    // I am in the call: for a robot, a person who is not in it, or nobody.
    const fillers = new Map();
    // The calls whose owners have said goodbye.
    const ended = new Set();
    // My own tile, which is by my seat whether or not I am in the call.
    let mine = null;
    // The tiles of those asking to join, by their calls.
    const asking = new Map();
    // Whether I have asked not to be shown anyone, and so not to be sent
    // their pictures.
    let hidden = localStorage.getItem('video hidden') === 'yes';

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
        return_name(tile);
        tile.figure.remove();
    }

    const SEATS = ['north', 'west', 'east', 'south'];

    // The seat this page is for, which is the end of its address.
    function my_seat() {
        const seat = location.pathname.split('/').filter(Boolean).pop() || '';
        return SEATS.find(s => s === seat.toLowerCase());
    }

    function make_tile() {
        const figure = document.createElement('figure');
        // The square that a picture, or in its place an icon, fills, with a
        // name on it.
        const shot = document.createElement('div');
        const picture = document.createElement('video');
        const avatar = document.createElement('div');
        const caption = document.createElement('span');
        const controls = document.createElement('div');
        shot.className = 'shot';
        avatar.className = 'avatar';
        avatar.innerHTML = icon('person');
        caption.className = 'caption';
        figure.className = 'seattile';
        controls.className = 'controls';
        picture.autoplay = true;
        picture.playsInline = true;
        picture.muted = true;
        // Until there is a picture to show.
        picture.hidden = true;
        shot.append(picture, avatar, caption);
        figure.append(shot, controls);
        return {
            figure: figure, shot: shot, picture: picture, avatar: avatar,
            caption: caption, controls: controls, quiet: HOLD,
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
        tile.figure.classList.toggle('speaking', tile.quiet < HOLD);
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
        c.tile.figure.append(mute);
    }

    // For a browser that will not start someone's sound until asked to.
    function offer_sound(tile, sound) {
        if (tile.ask) { return; }
        tile.ask = button('Play sound', () => {
            sound.play().catch(e => console.log('video:', e));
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
            call: peer.call, id: peer.id, session: me + ':' + peer.id,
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
                say_whether_watching(c);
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
        say_whether_watching(c);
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
            } else if (data.watching !== undefined) {
                c.watching = data.watching;
                await tune(c);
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

    function say_whether_watching(c) {
        signal(c.id, { watching: !hidden });
    }

    // Hides the pictures, or shows them again.  The sound goes on.
    function hide_pictures(hide) {
        hidden = hide;
        localStorage.setItem('video hidden', hide ? 'yes' : 'no');
        for (const c of connections.values()) { say_whether_watching(c); }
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
        call_end: 'm136-304-92-90q-12-12-12-28t12-28q88-95 203-142.5T480-640q118 0 232.5 47.5T916-450q12 12 12 28t-12 28l-92 90q-11 11-25.5 12t-26.5-8l-116-88q-8-6-12-14t-4-18v-114q-38-12-78-19t-82-7q-42 0-82 7t-78 19v114q0 10-4 18t-12 14l-116 88q-12 9-26.5 8T136-304Zm104-198q-29 15-56 34.5T128-424l40 40 72-56v-62Zm480 2v60l72 56 40-38q-29-26-56-45t-56-33Zm-480-2Zm480 2Z',
        volume_up: 'M760-481q0-83-44-151.5T598-735q-15-7-22-21.5t-2-29.5q6-16 21.5-23t31.5 0q97 43 155 131.5T840-481q0 108-58 196.5T627-153q-16 7-31.5 0T574-176q-5-15 2-29.5t22-21.5q74-34 118-102.5T760-481ZM280-360H160q-17 0-28.5-11.5T120-400v-160q0-17 11.5-28.5T160-600h120l132-132q19-19 43.5-8.5T480-703v446q0 27-24.5 37.5T412-228L280-360Zm380-120q0 42-19 79.5T591-339q-10 6-20.5.5T560-356v-250q0-12 10.5-17.5t20.5.5q31 25 50 63t19 80ZM400-606l-86 86H200v80h114l86 86v-252ZM300-480Z',
        volume_off: 'M671-177q-11 7-22 13t-23 11q-15 7-30.5 0T574-176q-6-15 1.5-29.5T598-227q7-3 13-6.5t12-7.5L480-368v111q0 27-24.5 37.5T412-228L280-360H160q-17 0-28.5-11.5T120-400v-160q0-17 11.5-28.5T160-600h88L84-764q-11-11-11-28t11-28q11-11 28-11t28 11l680 680q11 11 11 28t-11 28q-11 11-28 11t-28-11l-93-93Zm89-304q0-83-44-151.5T598-735q-15-7-22-21.5t-2-29.5q6-16 21.5-23t31.5 0q97 43 155 131t58 197q0 33-6 65.5T817-353q-8 22-24.5 27.5t-30.5.5q-14-5-22.5-18t-.5-30q11-26 16-52.5t5-55.5ZM591-623q33 21 51 63t18 80v10q0 5-1 10-2 13-14 17t-22-6l-51-51q-6-6-9-13.5t-3-15.5v-77q0-12 10.5-17.5t20.5.5Zm-201-59q-6-6-6-14t6-14l22-22q19-19 43.5-8.5T480-703v63q0 14-12 19t-22-5l-56-56Zm10 328v-94l-72-72H200v80h114l86 86Zm-36-130Z',
        visibility: 'M480-320q75 0 127.5-52.5T660-500q0-75-52.5-127.5T480-680q-75 0-127.5 52.5T300-500q0 75 52.5 127.5T480-320Zm0-72q-45 0-76.5-31.5T372-500q0-45 31.5-76.5T480-608q45 0 76.5 31.5T588-500q0 45-31.5 76.5T480-392Zm0 192q-134 0-244.5-72T61-462q-5-9-7.5-18.5T51-500q0-10 2.5-19.5T61-538q64-118 174.5-190T480-800q134 0 244.5 72T899-538q5 9 7.5 18.5T909-500q0 10-2.5 19.5T899-462q-64 118-174.5 190T480-200Zm0-300Zm0 220q113 0 207.5-59.5T832-500q-50-101-144.5-160.5T480-720q-113 0-207.5 59.5T128-500q50 101 144.5 160.5T480-280Z',
        visibility_off: 'M607-627q29 29 42.5 66t9.5 76q0 15-11 25.5T622-449q-15 0-25.5-10.5T586-485q5-26-3-50t-25-41q-17-17-41-26t-51-4q-15 0-25.5-11T430-643q0-15 10.5-25.5T466-679q38-4 75 9.5t66 42.5Zm-127-93q-19 0-37 1.5t-36 5.5q-17 3-30.5-5T358-742q-5-16 3.5-31t24.5-18q23-5 46.5-7t47.5-2q137 0 250.5 72T904-534q4 8 6 16.5t2 17.5q0 9-1.5 17.5T905-466q-18 40-44.5 75T802-327q-12 11-28 9t-26-16q-10-14-8.5-30.5T753-392q24-23 44-50t35-58q-50-101-144.5-160.5T480-720Zm0 520q-134 0-245-72.5T60-463q-5-8-7.5-17.5T50-500q0-10 2-19t7-18q20-40 46.5-76.5T166-680l-83-84q-11-12-10.5-28.5T84-820q11-11 28-11t28 11l680 680q11 11 11.5 27.5T820-84q-11 11-28 11t-28-11L624-222q-35 11-71 16.5t-73 5.5ZM222-624q-29 26-53 57t-41 67q50 101 144.5 160.5T480-280q20 0 39-2.5t39-5.5l-36-38q-11 3-21 4.5t-21 1.5q-75 0-127.5-52.5T300-500q0-11 1.5-21t4.5-21l-84-82Zm319 93Zm-151 75Z',
        // Where there is no picture to show.
        person: 'M480-480q-66 0-113-47t-47-113q0-66 47-113t113-47q66 0 113 47t47 113q0 66-47 113t-113 47ZM160-240v-32q0-34 17.5-62.5T224-378q62-31 126-46.5T480-440q66 0 130 15.5T736-378q29 15 46.5 43.5T800-272v32q0 33-23.5 56.5T720-160H240q-33 0-56.5-23.5T160-240Zm80 0h480v-32q0-11-5.5-20T700-306q-54-27-109-40.5T480-360q-56 0-111 13.5T260-306q-9 5-14.5 14t-5.5 20v32Zm240-320q33 0 56.5-23.5T560-640q0-33-23.5-56.5T480-720q-33 0-56.5 23.5T400-640q0 33 23.5 56.5T480-560Zm0-80Zm0 400Z',
        smart_toy: 'M160-360q-50 0-85-35t-35-85q0-50 35-85t85-35v-80q0-33 23.5-56.5T240-760h120q0-50 35-85t85-35q50 0 85 35t35 85h120q33 0 56.5 23.5T800-680v80q50 0 85 35t35 85q0 50-35 85t-85 35v160q0 33-23.5 56.5T720-120H240q-33 0-56.5-23.5T160-200v-160Zm200-80q25 0 42.5-17.5T420-500q0-25-17.5-42.5T360-560q-25 0-42.5 17.5T300-500q0 25 17.5 42.5T360-440Zm240 0q25 0 42.5-17.5T660-500q0-25-17.5-42.5T600-560q-25 0-42.5 17.5T540-500q0 25 17.5 42.5T600-440ZM360-280h240q17 0 28.5-11.5T640-320q0-17-11.5-28.5T600-360H360q-17 0-28.5 11.5T320-320q0 17 11.5 28.5T360-280Zm-120 80h480v-480H240v480Zm240-240Z',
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
        render();
    }

    // Puts the name the server wrote in a hand onto the tile of its player.
    function take_name(tile, hand) {
        const name = hand.querySelector('.name');
        if (!name || name.parentNode === tile.shot) { return; }
        if (tile.name) { tile.name.remove(); }
        tile.shot.append(name);
        tile.name = name;
        tile.home = hand;
    }

    // Puts it back, for a tile that is going away or moving to another hand.
    function return_name(tile) {
        const name = tile.name;
        tile.name = null;
        if (name && name.parentNode === tile.shot) {
            if (tile.home && tile.home.isConnected) {
                tile.home.prepend(name);
            } else {
                name.remove();
            }
        }
    }

    // Puts everything else in a hand in one box, which the tile can sit beside.
    function gather_cards(hand) {
        if (Array.from(hand.children).some(c => c.classList.contains('cards'))) { return; }
        const cards = document.createElement('div');
        cards.className = 'cards';
        cards.append(...Array.from(hand.childNodes).filter(c => c !== tile_of(hand)));
        hand.append(cards);
    }

    function tile_of(hand) {
        return Array.from(hand.children).find(c => c.classList.contains('seattile'));
    }

    // Puts a tile in the hand at `seat`, as the table is now drawn.  The
    // caption says what is wrong, or for a tile of words, what they are.
    function show_tile(tile, seat, caption) {
        tile.caption.textContent = caption;
        const hand = document.getElementById(seat);
        if (!hand) { return; }
        if (tile.home && tile.home !== hand) { return_name(tile); }
        take_name(tile, hand);
        gather_cards(hand);
        if (tile.figure.parentNode !== hand) {
            hand.prepend(tile.figure);
            if (!tile.picture.hidden) {
                tile.picture.play().catch(e => console.log('video:', e));
            }
        }
    }

    // My own controls: the way in, by my seat, and once I am in, along the
    // bottom of the page, where they stay put as it scrolls.
    function show_my_controls() {
        const bar = document.getElementById('video-bar');
        bar.replaceChildren();
        mine.controls.replaceChildren();
        mine.figure.classList.toggle('panel', !stream);
        if (stream) {
            show_call_bar(bar);
        } else {
            show_join_button(mine.controls);
        }
    }

    function show_join_button(controls) {
        const names = peers.map(name_of);
        const join_button = button(joining ? 'Starting…'
            : names.length ? 'Join video with ' + names.join(', ') : 'Join video', join);
        join_button.disabled = joining;
        controls.append(join_button);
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
        }
        bar.append(switch_button('visibility', 'visibility_off', !hidden,
            hidden ? 'Show video' : 'Hide video', () => hide_pictures(!hidden)));
        const end = switch_button('call_end', 'call_end', true, 'Leave video', leave);
        end.classList.add('leave');
        bar.append(end);
    }

    // Asks, by someone's seat, whether to let them in.
    function ask_about(peer) {
        let tile = asking.get(peer.call);
        if (!tile) {
            tile = make_tile();
            tile.figure.className = 'seattile asking panel';
            asking.set(peer.call, tile);
        }
        const declined = refused.has(peer.person);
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
        show_tile(tile, peer.seat, declined ? 'Not let in' : 'Asking to join');
    }

    // Every seat is at the table, so each that has no tile of a player in the
    // call has one of its own: a robot's, or the icon of someone who is not
    // here.
    function show_fillers(occupied) {
        const wanted = new Map();
        if (stream) {
            for (const seat of SEATS) {
                if (occupied.has(seat)) { continue; }
                const hand = document.getElementById(seat);
                const name = hand && hand.querySelector('.name');
                if (name) { wanted.set(seat, name.classList.contains('robot') ? 'robot' : 'absent'); }
            }
        }
        prune(fillers, (seat, tile) => wanted.get(seat) === tile.kind);
        for (const [seat, kind] of wanted) {
            let tile = fillers.get(seat);
            if (!tile) {
                tile = make_tile();
                tile.kind = kind;
                tile.figure.className = 'seattile ' + kind;
                if (kind === 'robot') { tile.avatar.innerHTML = icon('smart_toy'); }
                fillers.set(seat, tile);
            }
            show_tile(tile, seat, '');
        }
    }

    function render() {
        if (!document.getElementById('video') || !supported()) { return; }
        document.body.classList.toggle('pictures-hidden', hidden);
        const seat = my_seat();
        if (seat) {
            if (!mine) {
                mine = make_tile();
                mine.figure.className = 'seattile mine';
            }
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
        const occupied = new Set(seat ? [seat] : []);
        for (const c of connections.values()) {
            const connected = c.pc.connectionState === 'connected';
            show_tile(c.tile, c.seat, connected ? '' : 'connecting…');
            occupied.add(c.seat);
        }
        const wanted = new Set();
        if (me !== null && stream) {
            for (const peer of peers) {
                if (peer.id !== me && !allowed.has(peer.person) &&
                    !connections.has(peer.call) && !ended.has(peer.call)) {
                    wanted.add(peer.call);
                    ask_about(peer);
                    occupied.add(peer.seat);
                }
            }
        }
        prune(asking, call => wanted.has(call));
        show_fillers(occupied);
    }

    document.addEventListener('DOMContentLoaded', render);
    // Closing the tab leaves the call.
    window.addEventListener('pagehide', () => { if (stream) { leave(); } });

    return {
        // How to send to the server.
        attach: send => { send_message = send; },
        receive: receive,
        // The table has been drawn anew.
        updated: render,
        // Whether the page is in a call, which reloading it would end.
        active: () => !!stream,
        // The socket has come back after being lost.
        reconnected: () => { if (stream) { ask_to_join(); } },
        // The socket is lost.  The connections carry on without it.
        disconnected: () => { me = null; peers = []; render(); },
        stop: stop,
    };
})();
