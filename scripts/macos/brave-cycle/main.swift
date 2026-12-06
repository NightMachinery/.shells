import AppKit
import ApplicationServices

private let bundle = "com.brave.Browser"
private let notice = Notification.Name("org.nightmachinery.BraveCycle.ready")
private let marker = FileManager.default.urls(for: .cachesDirectory, in: .userDomainMask)[0]
    .appendingPathComponent("org.nightmachinery.BraveCycle/ready")

// Work already queued when the user changes applications must not select a tab.
private final class Focus {
    private let lock = NSLock()
    private var current = true
    var valid: Bool { lock.lock(); defer { lock.unlock() }; return current }
    func cancel() { lock.lock(); current = false; lock.unlock() }
}

private final class App: NSObject, NSApplicationDelegate {
    let worker = DispatchQueue(label: "BraveCycle.browser", qos: .userInitiated)
    var pid: pid_t?
    var front = false
    var keys: BraveKeys?
    var cycle: TabCycle?
    var focus = Focus()
    var refresh: DispatchWorkItem?
    var status: NSStatusItem!
    var observers: [NSObjectProtocol] = []

    func applicationDidFinishLaunching(_ notification: Notification) {
        let options = [kAXTrustedCheckOptionPrompt.takeUnretainedValue() as String: true] as CFDictionary
        guard AXIsProcessTrustedWithOptions(options) else {
            NSLog("Allow Brave Cycle in Accessibility, then reopen it.")
            NSApp.terminate(nil)
            return
        }
        status = NSStatusBar.system.statusItem(withLength: NSStatusItem.variableLength)
        status.button?.title = "⇄"
        status.button?.toolTip = "Brave Cycle"
        let menu = NSMenu()
        menu.addItem(withTitle: "Quit Brave Cycle", action: #selector(NSApplication.terminate(_:)), keyEquivalent: "")
        status.menu = menu
        let center = NSWorkspace.shared.notificationCenter
        for name in [NSWorkspace.didActivateApplicationNotification, NSWorkspace.didDeactivateApplicationNotification,
                     NSWorkspace.didTerminateApplicationNotification] {
            observers.append(center.addObserver(forName: name, object: nil, queue: .main) { [weak self] note in
                guard let self else { return }
                let app = note.userInfo?[NSWorkspace.applicationUserInfoKey] as? NSRunningApplication
                if name == NSWorkspace.didTerminateApplicationNotification, app?.processIdentifier == self.pid {
                    self.detach()
                } else if name == NSWorkspace.didDeactivateApplicationNotification, app?.processIdentifier == self.pid {
                    self.setFront(false)
                } else if name == NSWorkspace.didActivateApplicationNotification {
                    self.activated(app)
                }
            })
        }
        activated(NSWorkspace.shared.frontmostApplication)
    }

    private func activated(_ app: NSRunningApplication?) {
        guard let app, app.bundleIdentifier == bundle else { setFront(false); return }
        let target = app.processIdentifier
        if pid == target { setFront(true); return }
        detach()
        pid = target
        front = true
        let browser = Brave(pid: target)
        worker.async {
            let permission = browser.permission(prompt: true)
            DispatchQueue.main.async {
                guard self.pid == target else { return }
                guard permission == noErr else {
                    NSLog("Brave Automation unavailable (%d). Reopen Brave Cycle after granting access.", permission)
                    NSApp.terminate(nil)
                    return
                }
                self.attach(browser)
            }
        }
    }

    private func attach(_ browser: Brave) {
        cycle = TabCycle(read: { done in
            let focus = self.focus
            self.worker.async {
                let state = focus.valid ? try? browser.snapshot() : nil
                DispatchQueue.main.async { done(state) }
            }
        }, select: { window, expected, target, done in
            let focus = self.focus
            self.worker.async {
                let ok = (try? browser.select(window: window, expected: expected, target: target,
                                              valid: { focus.valid && NSWorkspace.shared.frontmostApplication?.processIdentifier == browser.pid })) != nil
                DispatchQueue.main.async { done(ok) }
            }
        })
        keys = BraveKeys(pid: browser.pid, press: { [weak self] in self?.cycle?.press($0) },
                         release: { [weak self] in self?.cycle?.release() },
                         changed: { [weak self] in self?.changed() },
                         interrupted: { [weak self] in
                             guard let self else { return }
                             self.focus.cancel()
                             self.focus = Focus()
                             self.cycle?.reset()
                             self.cycle?.refresh()
                         })
        guard let keys else {
            NSLog("Could not register the keyboard event tap for Brave.")
            NSApp.terminate(nil)
            return
        }
        keys.setEnabled(front)
        do {
            try FileManager.default.createDirectory(at: marker.deletingLastPathComponent(), withIntermediateDirectories: true)
            try "\(getpid()) \(browser.pid)".write(to: marker, atomically: true, encoding: .utf8)
        } catch {
            NSLog("Could not publish shortcut ownership: %@", error.localizedDescription)
            NSApp.terminate(nil)
            return
        }
        announce()
        if front { cycle?.refresh() }
    }

    private func announce() {
        DistributedNotificationCenter.default().postNotificationName(notice, object: nil, userInfo: nil, deliverImmediately: true)
    }

    private func setFront(_ active: Bool) {
        guard front != active else { return }
        front = active
        focus.cancel()
        focus = Focus()
        refresh?.cancel()
        cycle?.reset()
        keys?.setEnabled(active)
        if active { cycle?.refresh() }
    }

    private func detach() {
        setFront(false)
        if keys != nil {
            keys = nil
            try? FileManager.default.removeItem(at: marker)
            announce()
        }
        cycle = nil
        pid = nil
    }

    func applicationWillTerminate(_ notification: Notification) { detach() }

    // Only clicks and browser shortcuts trigger a background refresh. Typing
    // normal text and leaving Brave idle both schedule zero browser reads.
    private func changed() {
        refresh?.cancel()
        let item = DispatchWorkItem { [weak self] in self?.cycle?.refresh() }
        refresh = item
        DispatchQueue.main.asyncAfter(deadline: .now() + .milliseconds(35), execute: item)
    }


}

if CommandLine.arguments.dropFirst() == ["--check"] {
    print("Accessibility:", AXIsProcessTrusted() ? "granted" : "not granted")
    if let app = NSRunningApplication.runningApplications(withBundleIdentifier: bundle).first {
        let browser = Brave(pid: app.processIdentifier)
        let status = browser.permission(prompt: false)
        print("Brave Automation status:", status)
        if status == noErr {
            do {
                let state = try browser.snapshot()
                print("Read-only check passed, tabs in front window:", state.tabs.count)
            } catch {
                print("Could not read the front Brave window:", error)
                exit(1)
            }
        }
    } else {
        print("Brave is not running.")
    }
    exit(0)
}

private let delegate = App()
NSApplication.shared.setActivationPolicy(.accessory)
NSApplication.shared.delegate = delegate
NSApplication.shared.run()
