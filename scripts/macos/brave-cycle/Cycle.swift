import Foundation

struct WindowTabs {
    let window: String
    let tabs: [String]
    var active: String
}

// Called on the input run loop. The transport replies on that same run loop.
final class TabCycle {
    typealias Read = (@escaping (WindowTabs?) -> Void) -> Void
    typealias Select = (String, String, String, @escaping (Bool) -> Void) -> Void
    private let read: Read
    private let select: Select
    private var cache: WindowTabs?
    private var history: [String: [String]] = [:]
    private var queue: [Hold] = []
    private var busy = false
    private var generation = 0
    private var dirty = true

    private final class Hold {
        var pending = 0
        var released = false
        var order: [String] = []
        var cursor = 0
        var moved = false
        var retried = false
        var window: String?
        var stopped = false
    }

    init(read: @escaping Read, select: @escaping Select) {
        self.read = read
        self.select = select
    }

    func press(_ direction: Int) {
        if queue.last?.released != false { queue.append(Hold()) }
        guard let hold = queue.last, !hold.stopped else { return }
        hold.pending += direction
        pump()
    }

    func release() {
        queue.last?.released = true
        pump()
    }

    func reset() {
        generation += 1
        busy = false
        queue.removeAll()
        cache = nil
        dirty = true
    }

    func refresh() {
        dirty = true
        pump()
    }

    private func remember(_ state: WindowTabs) {
        let open = Set(state.tabs)
        var known = history[state.window] ?? []
        known.removeAll { $0 == state.active || !open.contains($0) }
        history[state.window] = [state.active] + known
    }

    private func pump() {
        guard !busy else { return }
        let hold = queue.first
        if let hold, hold.pending == 0 {
            if hold.released {
                if let cache { remember(cache) }
                queue.removeFirst()
                pump()
            }
            return
        }

        let epoch = generation
        if dirty && (hold?.order.isEmpty ?? true) {
            dirty = false
            busy = true
            read { state in
                guard epoch == self.generation else { return }
                self.busy = false
                self.cache = state
                guard let state else {
                    self.queue.removeAll()
                    self.dirty = true
                    return
                }
                self.remember(state)
                self.pump()
            }
            return
        }
        guard let hold, let state = cache else { return }
        if hold.order.isEmpty {
            if let original = hold.window, state.window != original {
                hold.stopped = true
                hold.pending = 0
                pump()
                return
            }
            hold.window = state.window
            var seen = Set<String>()
            hold.order = ([state.active] + (history[state.window] ?? []) + state.tabs)
                .filter { seen.insert($0).inserted }
        }
        let direction = hold.pending > 0 ? 1 : -1
        let count = hold.order.count
        let next = (hold.cursor + direction + count) % count
        let target = hold.order[next]
        guard target != state.active else {
            hold.pending = 0
            pump()
            return
        }
        busy = true
        hold.pending -= direction
        select(state.window, state.active, target) { ok in
            guard epoch == self.generation else { return }
            self.busy = false
            if ok {
                self.cache?.active = target
                hold.cursor = next
                hold.moved = true
            } else {
                // A stale first snapshot can be rebuilt. A changed window or
                // closed tab midway through a gesture ends that gesture.
                self.dirty = true
                if !hold.moved && !hold.retried {
                    hold.retried = true
                    hold.pending += direction
                    hold.order = []
                } else {
                    hold.pending = 0
                    hold.stopped = true
                }
            }
            self.pump()
        }
    }
}
