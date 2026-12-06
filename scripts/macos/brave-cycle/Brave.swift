// The four-character codes below come from Brave's installed scripting.sdef.
// All synchronous Apple events run on one worker queue and target a live PID.
import AppKit
import Carbon

private typealias Descriptor = NSAppleEventDescriptor
private func code(_ s: String) -> UInt32 {
    s.utf8.reduce(0) { ($0 << 8) | UInt32($1) }
}
private enum BrowserError: Error { case stale, reply(Int32) }

private func object(_ kind: String, _ form: String, _ key: Descriptor,
                    in container: Descriptor = .null()) -> Descriptor {
    let record = Descriptor.record()
    record.setDescriptor(Descriptor(typeCode: code(kind)), forKeyword: code("want"))
    record.setDescriptor(Descriptor(enumCode: code(form)), forKeyword: code("form"))
    record.setDescriptor(key, forKeyword: code("seld"))
    record.setDescriptor(container, forKeyword: code("from"))
    return record.coerce(toDescriptorType: code("obj "))!
}

final class Brave {
    let pid: pid_t
    private var address: Descriptor { Descriptor(processIdentifier: pid) }
    init(pid: pid_t) { self.pid = pid }

    func permission(prompt: Bool) -> OSStatus {
        let target = address
        return withExtendedLifetime(target) {
            AEDeterminePermissionToAutomateTarget(target.aeDesc!, typeWildCard, typeWildCard, prompt)
        }
    }

    private func send(_ verb: String, _ ref: Descriptor, value: Descriptor? = nil) throws -> Descriptor {
        let event = Descriptor(eventClass: code("core"), eventID: code(verb), targetDescriptor: address,
                               returnID: -1, transactionID: 0)
        event.setParam(ref, forKeyword: code("----"))
        if let value { event.setParam(value, forKeyword: code("data")) }
        let reply = try event.sendEvent(options: [.waitForReply, .neverInteract], timeout: 0.6)
        let error = reply.paramDescriptor(forKeyword: code("errn"))?.int32Value ?? 0
        guard error == 0 else { throw BrowserError.reply(error) }
        return reply.paramDescriptor(forKeyword: code("----")) ?? .null()
    }

    private func property(_ name: String, of ref: Descriptor) -> Descriptor {
        object("prop", "prop", Descriptor(typeCode: code(name)), in: ref)
    }
    private func stringID(_ ref: Descriptor) throws -> String {
        guard let id = try send("getd", property("ID  ", of: ref)).stringValue else { throw BrowserError.stale }
        return id
    }
    private var front: Descriptor { object("cwin", "indx", Descriptor(int32: 1)) }
    private func tabIDs(_ window: Descriptor) throws -> [String] {
        let all = object("CrTb", "indx", Descriptor(descriptorType: code("abso"), data: Descriptor(typeCode: code("all ")).data)!, in: window)
        let list = try send("getd", property("ID  ", of: all))
        guard list.numberOfItems > 0 else { throw BrowserError.stale }
        return try (1...list.numberOfItems).map {
            guard let id = list.atIndex($0)?.stringValue else { throw BrowserError.stale }
            return id
        }
    }

    func snapshot() throws -> WindowTabs {
        let window = try send("getd", front)
        let id = try stringID(window)
        let ids = try tabIDs(window)
        let active = try stringID(property("acTa", of: window))
        guard ids.contains(active) else { throw BrowserError.stale }
        return WindowTabs(window: id, tabs: ids, active: active)
    }

    func select(window id: String, expected: String, target: String, valid: () -> Bool) throws {
        guard valid() else { throw BrowserError.stale }
        let window = try send("getd", front)
        guard try stringID(window) == id else { throw BrowserError.stale }
        let ids = try tabIDs(window)
        guard let index = ids.firstIndex(of: target),
              try stringID(property("acTa", of: window)) == expected,
              valid() else { throw BrowserError.stale }
        _ = try send("setd", property("acTI", of: window), value: Descriptor(int32: Int32(index + 1)))
        guard try stringID(property("acTa", of: window)) == target else { throw BrowserError.stale }
    }
}
