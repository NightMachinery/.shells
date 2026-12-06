// Exercise the real Apple-event encoder, synchronous replies, and focus guard
// against our own process. This receiver creates no UI and never targets Brave.
import Foundation
import Darwin

typealias D = NSAppleEventDescriptor
func four(_ text: String) -> UInt32 { text.utf8.reduce(0) { ($0 << 8) | UInt32($1) } }
final class Receiver: NSObject {
    var index = 1
    let ids = ["A","B","C","D"]
    @objc func handle(_ event: D, withReplyEvent reply: D) {
        let direct = event.paramDescriptor(forKeyword: four("----"))!
        func field(_ obj: D, _ key: String) -> D { obj.forKeyword(four(key))! }
        let kind = field(direct, "want").typeCodeValue
        let key = field(direct, "seld")
        var result = D.null()
        if event.eventID == four("setd") {
            precondition(key.typeCodeValue == four("acTI"))
            index = Int(event.paramDescriptor(forKeyword: four("data"))!.int32Value)
        } else if kind == four("cwin") {
            result = direct
        } else {
            precondition(kind == four("prop") && key.typeCodeValue == four("ID  "))
            let parent = field(direct, "from")
            switch field(parent, "want").typeCodeValue {
            case four("cwin"): result = D(string: "window")
            case four("CrTb"):
                let ordinal = field(parent, "seld")
                precondition(ordinal.descriptorType == four("abso"))
                result = D.list()
                for (n, id) in ids.enumerated() { result.insert(D(string: id), at: n + 1) }
            default:
                precondition(field(parent, "seld").typeCodeValue == four("acTa"))
                result = D(string: ids[index - 1])
            }
        }
        reply.setParam(result, forKeyword: four("----"))
    }
}
let manager = NSAppleEventManager.shared()
let receiver = Receiver()
for verb in ["getd","setd"] {
    manager.setEventHandler(receiver, andSelector: #selector(Receiver.handle(_:withReplyEvent:)),
                            forEventClass: four("core"), andEventID: four(verb))
}
DispatchQueue.global().async {
    let browser = Brave(pid: getpid())
    do {
        let state = try browser.snapshot()
        precondition(state.active == "A" && state.tabs == ["A","B","C","D"])
        try browser.select(window: state.window, expected: "A", target: "B", valid: { true })
        for (window, expected, target, focus) in [("other","B","C",true), ("window","A","C",true),
                                                   ("window","B","closed",true), ("window","B","C",false)] {
            let selected: Void? = try? browser.select(window: window, expected: expected, target: target, valid: { focus })
            precondition(selected == nil)
        }
        let end = try browser.snapshot()
        precondition(end.active == "B")
        print("Apple-event loopback passed: stable target, select, stale window/tab/active ID, lost focus.")
        exit(0)
    } catch {
        fputs("Apple-event loopback failed: \(error)\n", stderr)
        exit(1)
    }
}
dispatchMain()
