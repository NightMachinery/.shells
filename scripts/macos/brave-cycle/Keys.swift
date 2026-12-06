import CoreGraphics
import Foundation

// macOS delivers only events routed to this specific browser process.
final class BraveKeys {
    private var tap: CFMachPort?
    private var enabled = false
    private var consumed = Set<Int64>()
    private let press: (Int) -> Void
    private let release: () -> Void
    private let changed: () -> Void
    private let interrupted: () -> Void

    init?(pid: pid_t, press: @escaping (Int) -> Void, release: @escaping () -> Void,
          changed: @escaping () -> Void, interrupted: @escaping () -> Void) {
        self.press = press
        self.release = release
        self.changed = changed
        self.interrupted = interrupted
        let mask = [CGEventType.keyDown, .keyUp, .flagsChanged, .leftMouseUp, .otherMouseUp]
            .reduce(CGEventMask(0)) { $0 | (1 << $1.rawValue) }
        guard let port = CGEvent.tapCreateForPid(pid: pid, place: .headInsertEventTap, options: .defaultTap,
            eventsOfInterest: mask, callback: { _, type, event, context in
                let keys = Unmanaged<BraveKeys>.fromOpaque(context!).takeUnretainedValue()
                return keys.handle(type, event) ? nil : Unmanaged.passUnretained(event)
            }, userInfo: Unmanaged.passUnretained(self).toOpaque()) else { return nil }
        tap = port
        CGEvent.tapEnable(tap: port, enable: false)
        CFRunLoopAddSource(CFRunLoopGetMain(), CFMachPortCreateRunLoopSource(nil, port, 0), .commonModes)
    }

    func setEnabled(_ active: Bool) {
        enabled = active
        consumed.removeAll()
        if let tap { CGEvent.tapEnable(tap: tap, enable: active) }
    }

    deinit { if let tap { CFMachPortInvalidate(tap) } }

    func handle(_ type: CGEventType, _ event: CGEvent) -> Bool {
        if type == .tapDisabledByTimeout || type == .tapDisabledByUserInput {
            interrupted()
            consumed.removeAll()
            if let tap, enabled { CGEvent.tapEnable(tap: tap, enable: true) }
            return false
        }
        guard enabled else { return false }
        let key = event.getIntegerValueField(.keyboardEventKeycode)
        let flags = event.flags
        if type == .flagsChanged {
            if (key == 54 || key == 55) && !flags.contains(.maskCommand) { release() }
        } else if type == .keyDown && (key == 45 || key == 46)
                    && flags.intersection([.maskCommand, .maskControl, .maskShift, .maskAlternate, .maskSecondaryFn]) == .maskCommand {
            if event.getIntegerValueField(.keyboardEventAutorepeat) == 0 {
                consumed.insert(key)
                press(key == 45 ? 1 : -1)
            }
            return true
        } else if type == .keyUp && consumed.remove(key) != nil {
            return true
        } else if type == .leftMouseUp || type == .otherMouseUp ||
                    (type == .keyUp && !flags.intersection([.maskCommand, .maskControl]).isEmpty) {
            changed()
        }
        return false
    }
}
