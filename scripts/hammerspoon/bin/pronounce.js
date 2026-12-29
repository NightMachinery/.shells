// Speak standard input with the best installed voice for a language.
//
//   osascript -l JavaScript pronounce.js LANGUAGE [VOICE_ID] [RATE] [VOLUME] < text
//
// This is JXA run by Apple's own osascript because macOS 27 shows Siri voices
// only to Apple's binaries: the same AVSpeechSynthesizer call in a compiled
// helper, or in Hammerspoon itself, does not find them. Loading one also needs
// a GUI session; over ssh it aborts with errno 1 on Siri's model files.
ObjC.import("AVFoundation");
ObjC.import("Foundation");

function score(id, quality) {
    if (id.includes(".siri.natural.")) return 5;
    if (quality > 1) return quality; // 3 premium, 2 enhanced
    if (id.includes("siri_")) return 1.5;
    return id.includes("eloquence") ? 0 : 1;
}

function bestVoice(language) {
    const prefix = language.split("-")[0];
    const voices = $.AVSpeechSynthesisVoice.speechVoices;
    const found = [];
    for (let i = 0; i < voices.count; i++) {
        const voice = voices.objectAtIndex(i);
        const lang = ObjC.unwrap(voice.language), id = ObjC.unwrap(voice.identifier);
        if (lang.split("-")[0] !== prefix) continue;
        found.push({ voice, id, exact: lang === language ? 1 : 0, score: score(id, Number(voice.quality)) });
    }
    found.sort((a, b) => b.exact - a.exact || b.score - a.score || (a.id < b.id ? -1 : 1));
    return found.length ? found[0].voice : null;
}

let written = false;
ObjC.registerSubclass({
    name: "PronounceEvents",
    protocols: ["AVSpeechSynthesizerDelegate"],
    methods: { "speechSynthesizer:didFinishSpeechUtterance:": () => { written = true; } },
});

// Not speakUtterance: with a "natural" Siri voice, macOS 27.3 reports the end
// as soon as the sound is computed, and stops the output 2.4 seconds later, or
// at once when this process ends. So the voice writes its sound into buffers,
// which are played here as they come. That also starts sooner.
function speak(utterance, volume) {
    const synth = $.AVSpeechSynthesizer.alloc.init;
    const events = $.PronounceEvents.alloc.init; // the synthesizer does not keep it alive
    synth.delegate = events;
    const engine = $.AVAudioEngine.alloc.init, player = $.AVAudioPlayerNode.alloc.init;
    engine.attachNode(player);

    let frames = 0, hz = 0, problem = null, playing = false, latency = 0;
    synth.writeUtteranceToBufferCallback(utterance, buffer => {
        try { // what is thrown here would crash osascript
            const count = Number(buffer.frameLength);
            if (!count) return;
            if (!hz) {
                hz = Number(buffer.format.sampleRate);
                engine.connectToFormat(player, engine.mainMixerNode, buffer.format);
                if (volume) engine.mainMixerNode.outputVolume = Number(volume);
            }
            // As a plain call, a missing handler becomes a block that crashes.
            player.performSelectorWithObjectWithObject("scheduleBuffer:completionHandler:", buffer, $());
            // On a busy Mac the queue can run dry, and the player's clock goes on.
            frames = (playing ? Math.max(frames, played()) : frames) + count;
        } catch (error) { problem = error; }
    });

    function play() {
        const error = $();
        if (!engine.startAndReturnError(error)) throw new Error(ObjC.unwrap(error.localizedDescription));
        player.play;
    }
    function played() {
        const now = player.lastRenderTime;
        const time = now.isNil() ? now : player.playerTimeForNodeTime(now);
        return time.isNil() ? 0 : Number(time.sampleTime);
    }
    const start = Date.now();
    while (!written || (frames && played() < frames + latency)) {
        $.NSRunLoop.currentRunLoop.runUntilDate($.NSDate.dateWithTimeIntervalSinceNow(0.02));
        if (problem) throw problem;
        if (playing && !engine.running) return; // the output device changed
        if (!frames && Date.now() - start > 10000) throw new Error("speech did not start");
        if (!playing && frames && (written || frames > hz / 4)) {
            play();
            playing = true;
            latency = Number(engine.outputNode.presentationLatency) * hz; // long for Bluetooth
        }
    }
}

function run([language, voiceId, rate, volume]) {
    const data = $.NSFileHandle.fileHandleWithStandardInput.readDataToEndOfFile;
    const text = $.NSString.alloc.initWithDataEncoding(data, $.NSUTF8StringEncoding);
    const voice = voiceId ? $.AVSpeechSynthesisVoice.voiceWithIdentifier(voiceId) : bestVoice(language);
    if (!voice || voice.isNil()) throw new Error("no voice for " + (voiceId || language));

    const utterance = $.AVSpeechUtterance.speechUtteranceWithString(text);
    utterance.voice = voice;
    // 0 to 1; 0.5 is normal. A natural Siri voice speaks faster than the others, and even at 0
    // it is a little faster than Anna (Premium) at 0.1.
    const slow = ObjC.unwrap(voice.identifier).includes(".siri.natural.") ? 0 : 0.1;
    utterance.rate = rate ? Number(rate) : slow;
    speak(utterance, volume);
    return ObjC.unwrap(voice.identifier);
}
