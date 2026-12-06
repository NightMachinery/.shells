// Run against a headless Brave child created here. No events go to the
// user's browser, synthetic keys enter the production handler directly, and no prompt is allowed.
import AppKit

enum Failure: Error { case startup, permission(OSStatus), fixture, selection, input(String) }
private func waitFor(_ predicate: () -> Bool) -> Bool {
    let end = Date().addingTimeInterval(2)
    while !predicate() && Date() < end {
        _ = RunLoop.current.run(mode: .default, before: Date().addingTimeInterval(0.005))
    }
    return predicate()
}

private func usage() -> (Double, UInt64) {
    var r = rusage()
    getrusage(RUSAGE_SELF, &r)
    let seconds = Double(r.ru_utime.tv_sec + r.ru_stime.tv_sec) +
                  Double(r.ru_utime.tv_usec + r.ru_stime.tv_usec) / 1e6
    var i = rusage_info_v2()
    let ok = withUnsafeMutablePointer(to: &i) {
        proc_pid_rusage(getpid(), RUSAGE_INFO_V2, UnsafeMutableRawPointer($0).assumingMemoryBound(to: rusage_info_t?.self))
    }
    precondition(ok == 0)
    return (seconds, i.ri_interrupt_wkups)
}

private func inputBenchmark(_ browser: Brave, child: Process) throws {
    guard AXIsProcessTrusted() else {
        print("Skipping input harness: no existing Accessibility permission."); return
    }
    let worker = DispatchQueue(label: "BraveCycle.test.browser")
    var ready = false, moves = 0, releases = 0, keyDowns = 0
    var confirmed = [String](), sentAt: UInt64 = 0, times = [Double]()
    let cycle = TabCycle(read: { done in
        worker.async {
            let state = try? browser.snapshot()
            DispatchQueue.main.async { done(state); ready = state != nil }
        }
    }, select: { window, expected, target, done in
        worker.async {
            let ok: Void? = try? browser.select(window: window, expected: expected, target: target, valid: { child.isRunning })
            DispatchQueue.main.async {
                if ok != nil {
                    confirmed.append(target)
                    times.append(Double(DispatchTime.now().uptimeNanoseconds - sentAt)/1e6)
                }
                moves += 1
                done(ok != nil)
            }
        }
    })
    guard let keys = BraveKeys(pid: child.processIdentifier, press: { keyDowns += 1; cycle.press($0) }, release: {
        releases += 1; cycle.release()
    }, changed: cycle.refresh, interrupted: cycle.reset) else {
        print("Skipping PID-targeted keys: macOS refused the event tap."); return
    }
    defer { keys.setEnabled(false) }
    keys.setEnabled(true)
    cycle.refresh()
    guard waitFor({ ready }) else { throw Failure.input("waiting for initial worker read") }
    let before = usage()
    RunLoop.current.run(until: Date().addingTimeInterval(10))
    let after = usage()
    print(String(format: "Idle 10 s, benchmark process with production PID tap and warm cache: %.2f ms CPU, %llu interrupt wakeups.", (after.0 - before.0)*1000, after.1 - before.1))
    func key(_ key: CGKeyCode, _ down: Bool, _ flags: CGEventFlags) {
        precondition(child.isRunning)
        let event = CGEvent(keyboardEventSource: nil, virtualKey: key, keyDown: down)!
        event.flags = flags
        if key == 55 { event.type = .flagsChanged }
        _ = keys.handle(event.type, event)
    }
    func tap(_ keycode: CGKeyCode) {
        key(keycode,true,.maskCommand)
        key(keycode,false,.maskCommand)
    }
    let origin = try browser.snapshot().active
    key(55,true,.maskCommand)
    for _ in 0..<3 {
        let n = moves
        sentAt = DispatchTime.now().uptimeNanoseconds
        tap(45)
        guard waitFor({ moves > n }) else { throw Failure.input("no completion, key-downs=\(keyDowns) selections=\(moves)") }
    }
    guard Set([origin] + confirmed).count == 4 else { throw Failure.input("NNN confirmed \(confirmed.count) selections; \(Set([origin] + confirmed).count) distinct IDs") }
    key(55,false,[])
    guard waitFor({ releases == 1 }) else { throw Failure.input("Cmd release count \(releases)") }
    times.removeAll()
    for _ in 0..<20 {
        key(55,true,.maskCommand)
        for k: CGKeyCode in [45,45,46,46] {
            let n = moves, count = confirmed.count
            sentAt = DispatchTime.now().uptimeNanoseconds
            tap(k)
            guard waitFor({ moves > n }), confirmed.count == count + 1 else { throw Failure.selection }
        }
        let released = releases
        key(55,false,[])
        guard waitFor({ releases > released }) else { throw Failure.selection }
    }
    times.sort()
    print(String(format: "Synthetic key at production callback to verified active ID in isolated Brave, n=80: median %.2f ms, p95 %.2f ms.", times[39], times[75]))
}

func runFixture() throws {
    let files = FileManager.default
    let scratch = URL(fileURLWithPath: ProcessInfo.processInfo.environment["TMPDIR"] ?? NSTemporaryDirectory())
    let profile = scratch.appendingPathComponent("brave-cycle-" + UUID().uuidString)
    try files.createDirectory(at: profile, withIntermediateDirectories: false)
    defer { try? files.removeItem(at: profile) }
    let child = Process()
    guard let app = NSWorkspace.shared.urlForApplication(withBundleIdentifier: "com.brave.Browser"),
          let binary = Bundle(url: app)?.executableURL else { throw Failure.startup }
    child.executableURL = binary
    child.arguments = ["--headless=new","--disable-sync","--disable-background-networking","--no-first-run",
                       "--no-default-browser-check","--remote-debugging-port=0","--user-data-dir=" + profile.path,"about:blank"]
    child.standardOutput = FileHandle.nullDevice
    child.standardError = FileHandle.nullDevice
    try child.run()
    defer {
        if child.isRunning { child.terminate() }
        child.waitUntilExit()
    }
    let portFile = profile.appendingPathComponent("DevToolsActivePort")
    var port: UInt16?
    for _ in 0..<150 {
        if let text = try? String(contentsOf: portFile), let first = text.split(separator: "\n").first {
            port = UInt16(first); break
        }
        guard child.isRunning else { throw Failure.startup }
        Thread.sleep(forTimeInterval: 0.1)
    }
    guard let port else { throw Failure.startup }
    let session = URLSession(configuration: .ephemeral)
    defer { session.invalidateAndCancel() }
    for i in 1...3 {
        var request = URLRequest(url: URL(string:"http://127.0.0.1:\(port)/json/new?about%3Ablank%23tab-\(i)")!)
        request.httpMethod = "PUT"; request.timeoutInterval = 2
        let wait = DispatchSemaphore(value: 0)
        session.dataTask(with: request) { _, _, _ in wait.signal() }.resume()
        guard wait.wait(timeout: .now()+3) == .success else { throw Failure.startup }
    }

    let browser = Brave(pid: child.processIdentifier)
    let permission = browser.permission(prompt: false)
    guard permission == noErr else { throw Failure.permission(permission) }
    var initial: WindowTabs?
    for _ in 0..<40 {
        initial = try? browser.snapshot()
        if initial?.tabs.count == 4 { break }
        Thread.sleep(forTimeInterval: 0.05)
    }
    guard let start = initial, start.tabs.count == 4 else {
        throw Failure.input("headless startup exposed \(initial?.tabs.count ?? 0) tabs")
    }
    var deliver: (() throws -> Void)?
    var visited = [start.active]
    let cycle = TabCycle(read: { done in done(try? browser.snapshot()) }, select: { window, expected, target, done in
        precondition(deliver == nil)
        deliver = {
            try browser.select(window: window, expected: expected, target: target, valid: { child.isRunning })
            visited.append(target)
            done(true)
        }
    })
    func flush() throws {
        while let operation = deliver { deliver = nil; try operation() }
    }
    cycle.refresh()
    for _ in 0..<3 { cycle.press(1) }
    try flush()
    guard Set(visited).count == 4 else { throw Failure.selection }
    cycle.release()
    let origin = try browser.snapshot().active
    for direction in [1,1,-1,-1] { cycle.press(direction) }
    cycle.release()
    try flush()
    guard try browser.snapshot().active == origin else { throw Failure.selection }

    var times: [Double] = []
    for _ in 0..<40 {
        for direction in [1,-1] {
            let t = DispatchTime.now()
            cycle.press(direction)
            try flush()
            times.append(Double(DispatchTime.now().uptimeNanoseconds - t.uptimeNanoseconds)/1e6)
        }
        cycle.release()
    }
    times.sort()
    print(String(format: "Four real tabs: NNN visited four distinct IDs; rapid NNMM returned to origin. Warm press to confirmed active ID, n=80: median %.2f ms, p95 %.2f ms.", times[39], times[75]))
    if CommandLine.arguments.contains("--input") { try inputBenchmark(browser, child: child) }
}
do { try runFixture() } catch { fputs("Headless test failed: \(error)\n", stderr); exit(1) }
