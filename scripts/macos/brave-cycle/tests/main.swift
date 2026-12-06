import Foundation

// Deliberately complete reads and writes by hand so physical input can race
// the browser in repeatable ways. No GUI, Hammerspoon or browser is opened.
final class Fixture {
    var state = WindowTabs(window: "w", tabs: ["A","B","C","D"], active: "A")
    var read: ((WindowTabs?) -> Void)?
    var write: ((Bool) -> Void)?
    var sent: [String] = []
    lazy var cycle = TabCycle(read: { done in
        precondition(self.read == nil && self.write == nil)
        self.read = done
    }, select: { window, expected, target, done in
        precondition(window == self.state.window && self.write == nil && self.read == nil)
        precondition(expected == self.state.active)
        self.sent.append(target)
        self.write = done
    })
    func keys(_ keys: String) {
        for key in keys { cycle.press(key == "N" ? 1 : -1) }
    }
    func warm() { cycle.refresh(); deliverRead() }
    func deliverRead() {
        let reply = read!
        read = nil
        reply(state)
    }
    func ack(_ ok: Bool = true) {
        let reply = write!
        write = nil
        if ok { state.active = sent.last! }
        reply(ok)
    }
    func drain() {
        while read != nil || write != nil {
            if read != nil { deliverRead() } else { ack() }
        }
    }
}
func check(_ condition: @autoclosure () -> Bool, _ why: String) {
    if !condition() { fatalError(why) }
}

do {
    let f = Fixture()
    f.warm(); f.keys("N")
    check(f.sent == ["B"], "first key must dispatch before key-up")
    f.keys("NN"); f.drain()
    check(f.sent == ["B","C","D"], "same-direction steps visit distinct IDs")
    f.cycle.release(); f.keys("N"); f.drain()
    check(f.state.active == "A", "only the settled destination enters recency")
}
do {
    let f = Fixture()
    f.warm(); f.keys("NNMM"); f.cycle.release(); f.drain()
    check(f.sent == ["B","A"], "pending opposite steps cancel")
    f.keys("M"); f.drain()
    check(f.state.active == "D", "reverse wraps the frozen order")
}
do {
    let f = Fixture()
    f.keys("NN"); f.cycle.release(); f.keys("N"); f.cycle.release(); f.drain()
    check(f.sent == ["B","C","A"], "separate holds survive a cold read")
    f.state.active = "D"; f.warm(); f.keys("N"); f.drain()
    check(f.state.active == "A", "learn an external selection")
}
do {
    let f = Fixture()
    f.warm(); f.keys("NN")
    let stale = f.write!
    f.write = nil
    f.cycle.reset(); stale(true)
    check(f.sent == ["B"], "focus loss invalidates old completions")
    f.state = WindowTabs(window: "other", tabs: ["X","Y"], active: "X")
    f.warm(); f.keys("N"); f.drain()
    check(f.state.active == "Y", "scope by window")
}
do {
    let f = Fixture()
    f.warm(); f.keys("N"); f.ack(false)
    f.state = WindowTabs(window: "w", tabs: ["A","C","D"], active: "A")
    f.drain()
    check(f.sent == ["B","C"], "closed first target gets one fresh lookup")
}
do {
    let f = Fixture()
    f.warm(); f.keys("NNN"); f.ack(); f.ack(false); f.drain()
    f.keys("N"); f.drain()
    check(f.sent == ["B","C"], "a failed later selection stops the gesture")
}

do {
    let f = Fixture()
    f.warm(); f.keys("N"); f.ack(false)
    f.state = WindowTabs(window: "other", tabs: ["X","Y"], active: "X")
    f.drain(); f.keys("N"); f.cycle.release(); f.drain()
    check(f.sent == ["B"], "do not rebase a stale hold into another window")
    f.keys("N"); f.drain()
    check(f.state.active == "Y", "the next hold starts in the new window")
}

var timings: [UInt64] = []
for _ in 0..<2000 {
    let f = Fixture()
    f.state = WindowTabs(window: "w", tabs: (0..<200).map(String.init), active: "0")
    f.warm()
    let start = DispatchTime.now().uptimeNanoseconds
    f.keys("N")
    timings.append(DispatchTime.now().uptimeNanoseconds - start)
    check(f.sent == ["1"], "first target")
    f.ack()
    f.cycle.release()
}
timings.sort()
print("Passed cycle regressions. Warm first key to mock select, 200 tabs, 2000 trials (microseconds): median \(Double(timings[1000])/1000), p95 \(Double(timings[1900])/1000)")
