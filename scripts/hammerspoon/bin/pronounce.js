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
    if (id.includes(".gryphon")) return 4; // Siri voices of macOS 13 to 15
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

function run([language, voiceId, rate, volume]) {
    const data = $.NSFileHandle.fileHandleWithStandardInput.readDataToEndOfFile;
    const text = $.NSString.alloc.initWithDataEncoding(data, $.NSUTF8StringEncoding);
    let voice = voiceId ? $.AVSpeechSynthesisVoice.voiceWithIdentifier(voiceId) : bestVoice(language);
    if (!voice || voice.isNil()) throw new Error("no voice for " + (voiceId || language));

    const utterance = $.AVSpeechUtterance.speechUtteranceWithString(text);
    utterance.voice = voice;
    if (rate) utterance.rate = Number(rate); // 0 to 1; the default is 0.5
    if (volume) utterance.volume = Number(volume);
    const synth = $.AVSpeechSynthesizer.alloc.init;
    const wait = seconds => $.NSRunLoop.currentRunLoop.runUntilDate($.NSDate.dateWithTimeIntervalSinceNow(seconds));

    synth.speakUtterance(utterance);
    const start = Date.now();
    while (!synth.speaking) {
        if (Date.now() - start > 10000) throw new Error("speech did not start");
        wait(0.02);
    }
    while (synth.speaking) wait(0.05);
    wait(0.2); // let the output device play out its buffer
    return ObjC.unwrap(voice.identifier);
}
