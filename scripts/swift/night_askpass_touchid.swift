#!/usr/bin/env scriptisto

// scriptisto-begin
// script_src: main.swift
// build_cmd: swiftc -O main.swift -o ./script
// scriptisto-end

// night-askpass-touchid: a sudo askpass that hands sudo the password after
// Touch ID, with the sudo command shown in the Touch ID sheet.
//
// Installed root-owned (ad-hoc signed, hardened runtime) as
// /usr/local/libexec/night-askpass-touchid by night-sudo-dialogs-install, and
// run by /usr/local/libexec/night-askpass (night-askpass.py), which execs into it,
// so its parent is sudo itself. On any failure it execs back into
// `night-askpass --no-touchid`, the password dialog.
//
// Usage:
//   night-askpass-touchid askpass [<prompt>]   what sudo runs (via night-askpass.py)
//   night-askpass-touchid setup                store the sudo password (hidden prompt)
//   night-askpass-touchid remove               delete the stored password
//   night-askpass-touchid check                print the safety checks, no Touch ID
//   night-askpass-touchid verify               whether the stored password is still
//                                              the account's; prints no secret
//
// The password is a generic password in the login keychain (service
// `night-askpass-sudo`), whose access list trusts only this binary (by its
// code hash), so other programs get a keychain prompt instead of the data.
// Before reading it, askpass mode requires:
//   1. its parent is /usr/bin/sudo (by executable path, not argv[0]);
//   2. its stdout is a pipe whose read end no process of this user holds, so
//      the password can only go to sudo (root), not to whoever started sudo
//      with a crafted askpass that pipes our output to itself;
//   3. a GUI login session (not SSH);
//   4. Touch ID, with the sudo command in the sheet.

import Darwin
import Foundation
import LocalAuthentication
import OpenDirectory
import Security

let installedPath = "/usr/local/libexec/night-askpass-touchid"
let fallbackPath = "/usr/local/libexec/night-askpass"
let psPath = "/bin/ps"
let keychainService = "night-askpass-sudo"
let authTimeoutSeconds = 60.0
// The Touch ID sheet is small, so the command is cut harder than in the
// password dialog; the start and the end both stay visible.
let reasonMaxScalars = 200
let reasonTailScalars = 60

#if NIGHT_ASKPASS_TEST
// Test builds only: a stand-in for /usr/bin/sudo, an explicit keychain, and a
// `get` that skips Touch ID. Release builds have none of these.
let sudoPath = ProcessInfo.processInfo.environment["TEST_SUDO_PATH"] ?? "/usr/bin/sudo"
#else
let sudoPath = "/usr/bin/sudo"
#endif

func warn(_ message: String) {
    FileHandle.standardError.write(Data(("night-askpass-touchid: " + message + "\n").utf8))
}

/// One line with no control, format or unassigned characters, cut to about
/// maxScalars with its start and end kept; the same rule as night-askpass.py.
func sanitize(_ text: String, maxScalars: Int, tailScalars: Int) -> String {
    var scalars: [Unicode.Scalar] = []
    for scalar in text.unicodeScalars {
        switch scalar.properties.generalCategory {
        case .control, .format, .surrogate, .privateUse, .unassigned:
            scalars.append(" ")
        default:
            scalars.append(scalar.properties.isWhitespace ? " " : scalar)
        }
    }
    var flat: [Unicode.Scalar] = []
    for scalar in scalars {
        if scalar == " " && (flat.isEmpty || flat.last == " ") { continue }
        flat.append(scalar)
    }
    if flat.last == " " { flat.removeLast() }
    func string(_ part: ArraySlice<Unicode.Scalar>) -> String {
        var view = String.UnicodeScalarView()
        view.append(contentsOf: part)
        return String(view)
    }
    if flat.count > maxScalars {
        let head = flat[..<(maxScalars - tailScalars)]
        let tail = flat[(flat.count - tailScalars)...]
        let omitted = flat.count - head.count - tail.count
        return "\(string(head)) [... \(omitted) characters not shown ...] \(string(tail))"
    }
    return string(flat[...])
}

func executablePath(_ pid: pid_t) -> String? {
    var buffer = [CChar](repeating: 0, count: 4096)
    let length = proc_pidpath(pid, &buffer, UInt32(buffer.count))
    return length > 0 ? String(cString: buffer) : nil
}

/// The pipe handles of fd in pid: (this end, the other end).
func pipeHandles(pid: pid_t, fd: Int32) -> (UInt64, UInt64)? {
    var info = pipe_fdinfo()
    let size = Int32(MemoryLayout<pipe_fdinfo>.size)
    guard proc_pidfdinfo(pid, fd, PROC_PIDFDPIPEINFO, &info, size) == size else { return nil }
    return (info.pipeinfo.pipe_handle, info.pipeinfo.pipe_peerhandle)
}

/// Alive, not a zombie and not exiting: the only processes that could still
/// read a pipe end. A zombie has no open files, and the kernel will not list
/// them. An exiting one (P_WEXIT, which only the kernel sets and never
/// clears) may keep its files while the kernel tears it down, and the kernel
/// will not list those either; but its threads never return to user code, so
/// it cannot pass on anything it reads. One agy process sat in that state for
/// 16 days and, until this check, turned every Touch ID request into a
/// password dialog.
func holdsFiles(_ pid: pid_t) -> Bool {
    var info = kinfo_proc()
    var size = MemoryLayout<kinfo_proc>.size
    var mib: [Int32] = [CTL_KERN, KERN_PROC, KERN_PROC_PID, pid]
    guard sysctl(&mib, 4, &info, &size, nil, 0) == 0, size > 0 else { return false }
    return info.kp_proc.p_stat != SZOMB && info.kp_proc.p_flag & P_WEXIT == 0
}

/// Whether some other process with our effective uid holds the pipe end
/// `handle`. nil when a live process of ours could not be inspected.
func pipeEndHeldByOurProcesses(_ handle: UInt64) -> Bool? {
    let me = getpid()
    let bytes = proc_listpids(UInt32(PROC_UID_ONLY), UInt32(geteuid()), nil, 0)
    guard bytes > 0 else { return nil }
    var pids = [pid_t](repeating: 0, count: Int(bytes) / MemoryLayout<pid_t>.size + 64)
    let filled = proc_listpids(UInt32(PROC_UID_ONLY), UInt32(geteuid()), &pids,
                               Int32(pids.count * MemoryLayout<pid_t>.size))
    guard filled > 0 else { return nil }
    let count = Int(filled) / MemoryLayout<pid_t>.size
    var uninspectable = false
    for pid in pids[..<count] where pid > 0 && pid != me {
        let fdBytes = proc_pidinfo(pid, PROC_PIDLISTFDS, 0, nil, 0)
        if fdBytes <= 0 {
            // A process that exited meanwhile is fine; one we may not look
            // into is not.
            if holdsFiles(pid) { uninspectable = true }
            continue
        }
        var fds = [proc_fdinfo](repeating: proc_fdinfo(),
                                count: Int(fdBytes) / MemoryLayout<proc_fdinfo>.size + 16)
        let got = proc_pidinfo(pid, PROC_PIDLISTFDS, 0, &fds,
                               Int32(fds.count * MemoryLayout<proc_fdinfo>.size))
        if got <= 0 {
            if holdsFiles(pid) { uninspectable = true }
            continue
        }
        for fd in fds[..<(Int(got) / MemoryLayout<proc_fdinfo>.size)]
        where fd.proc_fdtype == UInt32(PROX_FDTYPE_PIPE) {
            if let (end, _) = pipeHandles(pid: pid, fd: fd.proc_fd), end == handle {
                return true
            }
        }
    }
    return uninspectable ? nil : false
}

func guiSession() -> Bool {
    var session = SecuritySessionId()
    var attributes = SessionAttributeBits()
    // callerSecuritySession is ((SecuritySessionId)-1).
    let status = SessionGetInfo(SecuritySessionId.max, &session, &attributes)
    return status == errSecSuccess && attributes.contains(.sessionHasGraphicAccess)
}

/// sudo's command line as /bin/ps shows it (ps is setuid root; we cannot
/// read a root process's arguments ourselves).
func sudoCommand(_ pid: pid_t) -> String? {
    let ps = Process()
    ps.executableURL = URL(fileURLWithPath: psPath)
    ps.arguments = ["-o", "args=", "-p", String(pid)]
    ps.environment = [:]
    let out = Pipe()
    ps.standardOutput = out
    ps.standardError = FileHandle.nullDevice
    do { try ps.run() } catch { return nil }
    let data = out.fileHandleForReading.readDataToEndOfFile()
    ps.waitUntilExit()
    guard ps.terminationStatus == 0 else { return nil }
    return String(decoding: data, as: UTF8.self)
}

struct Checks {
    var parentIsSudo = false
    var stdoutSafe = false
    var stdoutDetail = ""
    var gui = false
    var reason = ""
}

func runChecks() -> Checks {
    var checks = Checks()
    let parent = getppid()
    checks.parentIsSudo = executablePath(parent) == sudoPath

    var st = stat()
    if fstat(1, &st) != 0 || (st.st_mode & S_IFMT) != S_IFIFO {
        checks.stdoutDetail = "stdout is not a pipe"
    } else if let (_, readEnd) = pipeHandles(pid: getpid(), fd: 1) {
        switch pipeEndHeldByOurProcesses(readEnd) {
        case .some(false):
            checks.stdoutSafe = true
            checks.stdoutDetail = "no process of this user reads stdout"
        case .some(true):
            checks.stdoutDetail = "a process of this user holds the read end of stdout"
        case .none:
            checks.stdoutDetail = "could not inspect every process of this user"
        }
    } else {
        checks.stdoutDetail = "could not inspect the stdout pipe"
    }

    checks.gui = guiSession()
    if checks.parentIsSudo, let command = sudoCommand(parent) {
        // argv[0] can be anything; say which binary it really is.
        checks.reason = "run as root: " + sanitize(command, maxScalars: reasonMaxScalars,
                                                   tailScalars: reasonTailScalars)
    }
    return checks
}

func currentUser() -> String {
    guard let entry = getpwuid(getuid()) else { return String(getuid()) }
    return String(cString: entry.pointee.pw_name)
}

func baseQuery(keychain: SecKeychain?) -> [String: Any] {
    var query: [String: Any] = [
        kSecClass as String: kSecClassGenericPassword,
        kSecAttrService as String: keychainService,
        kSecAttrAccount as String: currentUser(),
    ]
    if let keychain = keychain {
        query[kSecMatchSearchList as String] = [keychain]
    }
    return query
}

/// Reads the stored password without ever showing a keychain prompt: if the
/// access list does not trust us, this fails instead of asking.
func readPassword(keychain: SecKeychain?) -> (String?, OSStatus) {
    SecKeychainSetUserInteractionAllowed(false)
    var query = baseQuery(keychain: keychain)
    query[kSecReturnData as String] = true
    query[kSecMatchLimit as String] = kSecMatchLimitOne
    query[kSecUseAuthenticationUI as String] = kSecUseAuthenticationUIFail
    var item: CFTypeRef?
    let status = SecItemCopyMatching(query as CFDictionary, &item)
    guard status == errSecSuccess, let data = item as? Data else { return (nil, status) }
    return (String(decoding: data, as: UTF8.self), status)
}

func itemExists(keychain: SecKeychain?) -> Bool {
    var query = baseQuery(keychain: keychain)
    query[kSecReturnAttributes as String] = true
    query[kSecMatchLimit as String] = kSecMatchLimitOne
    var item: CFTypeRef?
    return SecItemCopyMatching(query as CFDictionary, &item) == errSecSuccess
}

/// Never prompts either: an item an older build stored (another code hash)
/// fails here, and storePassword says how to remove it by hand.
func deletePassword(keychain: SecKeychain?) -> OSStatus {
    SecKeychainSetUserInteractionAllowed(false)
    return SecItemDelete(baseQuery(keychain: keychain) as CFDictionary)
}

/// Makes every confirmation prompt on the item (another program reading it,
/// or changing its access list) ask for the keychain password, not just for
/// a click on Allow.
func requirePassphraseInPrompts(_ access: SecAccess) -> OSStatus {
    var list: CFArray?
    var status = SecAccessCopyACLList(access, &list)
    guard status == errSecSuccess, let acls = list as? [SecACL] else { return status }
    for acl in acls {
        var apps: CFArray?
        var description: CFString?
        var selector = SecKeychainPromptSelector()
        status = SecACLCopyContents(acl, &apps, &description, &selector)
        guard status == errSecSuccess else { return status }
        selector.insert(.requirePassphase)
        status = SecACLSetContents(acl, apps, description ?? ("" as CFString), selector)
        guard status == errSecSuccess else { return status }
    }
    return errSecSuccess
}

/// Stores the password with an access list that trusts only this binary.
func storePassword(_ password: String, keychain: SecKeychain?) -> OSStatus {
    var me: SecTrustedApplication?
    var status = SecTrustedApplicationCreateFromPath(nil, &me)
    guard status == errSecSuccess, let me = me else { return status }
    var access: SecAccess?
    status = SecAccessCreate("night-askpass sudo password" as CFString, [me] as CFArray, &access)
    guard status == errSecSuccess, let access = access else { return status }
    status = requirePassphraseInPrompts(access)
    guard status == errSecSuccess else { return status }

    let deleted = deletePassword(keychain: keychain)
    guard deleted == errSecSuccess || deleted == errSecItemNotFound else {
        warn("an older item is in the way and this build may not delete it: \(statusText(deleted))")
        warn("remove it with: security delete-generic-password -s \(keychainService)  (asks for your login password)")
        return deleted
    }
    SecKeychainSetUserInteractionAllowed(true)
    var attributes: [String: Any] = [
        kSecClass as String: kSecClassGenericPassword,
        kSecAttrService as String: keychainService,
        kSecAttrAccount as String: currentUser(),
        kSecAttrLabel as String: "night-askpass sudo password",
        kSecValueData as String: Data(password.utf8),
        kSecAttrAccess as String: access,
    ]
    if let keychain = keychain {
        attributes[kSecUseKeychain as String] = keychain
    }
    return SecItemAdd(attributes as CFDictionary, nil)
}

func statusText(_ status: OSStatus) -> String {
    let message = SecCopyErrorMessageString(status, nil) as String? ?? ""
    return "\(status) \(message)"
}

func readSecret(_ prompt: String) -> String? {
    var buffer = [CChar](repeating: 0, count: 1024)
    defer { for i in buffer.indices { buffer[i] = 0 } }
    guard readpassphrase(prompt, &buffer, buffer.count, RPP_REQUIRE_TTY) != nil else { return nil }
    return String(cString: buffer)
}

#if !NIGHT_ASKPASS_TEST
/// Checks the password against this account in Open Directory, which is what
/// sudo's pam_opendirectory asks too. Not with sudo itself: a sudo PAM stack
/// with pam_tid accepts a Touch ID instead and never reads the password, so a
/// typo would have been stored. In process, so the password is never in argv.
func passwordAccepted(_ password: String) -> Bool {
    do {
        let node = try ODNode(session: ODSession.default(),
                              type: ODNodeType(kODNodeTypeAuthentication))
        let record = try node.record(withRecordType: kODRecordTypeUsers,
                                     name: currentUser(), attributes: nil)
        try record.verifyPassword(password)
        return true
    } catch {
        return false
    }
}
#endif

func authenticate(reason: String) -> (Bool, String) {
    let context = LAContext()
    // No "Enter Password" button: the password dialog is the fallback.
    context.localizedFallbackTitle = ""
    var error: NSError?
    guard context.canEvaluatePolicy(.deviceOwnerAuthenticationWithBiometrics, error: &error) else {
        return (false, "Touch ID unavailable: \(error?.localizedDescription ?? "unknown")")
    }
    let done = DispatchSemaphore(value: 0)
    var success = false
    var detail = ""
    context.evaluatePolicy(.deviceOwnerAuthenticationWithBiometrics, localizedReason: reason) { ok, err in
        success = ok
        detail = err?.localizedDescription ?? ""
        done.signal()
    }
    if done.wait(timeout: .now() + authTimeoutSeconds) == .timedOut {
        context.invalidate()
        return (false, "Touch ID timed out")
    }
    return (success, success ? "" : "Touch ID failed: \(detail)")
}

func fallback(_ why: String, prompt: String) -> Never {
    warn(why + "; using the password dialog")
    #if !NIGHT_ASKPASS_TEST
    let argv: [String] = [fallbackPath, "--no-touchid", prompt]
    var cArgs = argv.map { strdup($0) }
    cArgs.append(nil)
    execv(fallbackPath, &cArgs)
    warn("could not run \(fallbackPath): \(String(cString: strerror(errno)))")
    #endif
    exit(1)
}

func askpass(prompt: String) -> Never {
    let checks = runChecks()
    guard checks.parentIsSudo else { fallback("not run by \(sudoPath)", prompt: prompt) }
    guard checks.stdoutSafe else { fallback(checks.stdoutDetail, prompt: prompt) }
    guard checks.gui else { fallback("no GUI session (SSH?)", prompt: prompt) }
    guard !checks.reason.isEmpty else { fallback("could not read the sudo command", prompt: prompt) }
    guard itemExists(keychain: nil) else {
        fallback("no stored password (run: \(installedPath) setup)", prompt: prompt)
    }

    let (ok, why) = authenticate(reason: checks.reason)
    guard ok else { fallback(why, prompt: prompt) }

    let (password, status) = readPassword(keychain: nil)
    guard let password = password else {
        fallback("could not read the stored password: \(statusText(status))", prompt: prompt)
    }
    FileHandle.standardOutput.write(Data((password + "\n").utf8))
    exit(0)
}

// MARK: - main

var args = Array(CommandLine.arguments.dropFirst())
var keychain: SecKeychain? = nil
#if NIGHT_ASKPASS_TEST
if args.count >= 2, args[0] == "--keychain" {
    var opened: SecKeychain?
    let status = SecKeychainOpen(args[1], &opened)
    guard status == errSecSuccess else { warn("cannot open keychain: \(statusText(status))"); exit(2) }
    keychain = opened
    args.removeFirst(2)
}
#endif

switch args.first {
case "setup":
    if executablePath(getpid()) != installedPath {
        warn("note: the keychain trusts this exact binary; run setup from \(installedPath)")
    }
    var verify = true
    #if NIGHT_ASKPASS_TEST
    verify = false
    let password = ProcessInfo.processInfo.environment["TEST_PASSWORD"] ?? ""
    #else
    if args.contains("--no-verify") { verify = false }
    // Ask once and check it against the account, asking again until it is
    // right: a better typo check than a second entry. Only --no-verify, which has no
    // such check, asks twice. An empty entry or end of input gives up.
    var password = ""
    while true {
        guard let entry = readSecret("sudo password to store (empty to cancel): "),
              !entry.isEmpty else { warn("nothing stored"); exit(1) }
        if verify {
            if passwordAccepted(entry) { password = entry; break }
            warn("that is not this account's password; try again")
        } else {
            guard let again = readSecret("again: ") else { warn("nothing stored"); exit(1) }
            if entry == again { password = entry; break }
            warn("the two entries differ; try again")
        }
    }
    #endif
    guard !password.isEmpty else { warn("empty password; nothing stored"); exit(1) }
    _ = verify
    let status = storePassword(password, keychain: keychain)
    guard status == errSecSuccess else { warn("storing failed: \(statusText(status))"); exit(1) }
    print("stored; only \(executablePath(getpid()) ?? "this binary") can read it without a prompt")
case "remove":
    let status = deletePassword(keychain: keychain)
    guard status == errSecSuccess || status == errSecItemNotFound else {
        warn("removing failed: \(statusText(status))"); exit(1)
    }
    print(status == errSecItemNotFound ? "nothing stored" : "removed")
#if !NIGHT_ASKPASS_TEST
case "verify":
    // Says only whether the stored password is the account's, so it needs no
    // Touch ID. It goes stale when the login password changes, and setup with
    // a pam_tid sudo once stored passwords nobody had checked.
    guard itemExists(keychain: keychain) else { print("no password stored"); exit(2) }
    let (stored, status) = readPassword(keychain: keychain)
    guard let stored = stored else {
        print("cannot read the stored password: \(statusText(status)) (run setup from \(installedPath))")
        exit(3)
    }
    guard passwordAccepted(stored) else {
        print("the stored password is wrong (run setup)"); exit(1)
    }
    print("the stored password is correct")
#endif
case "check":
    let checks = runChecks()
    print("parent is \(sudoPath): \(checks.parentIsSudo)")
    print("stdout safe: \(checks.stdoutSafe) (\(checks.stdoutDetail))")
    print("GUI session: \(checks.gui)")
    print("password stored: \(itemExists(keychain: keychain))")
    print("reason: \(checks.reason)")
#if NIGHT_ASKPASS_TEST
case "get":
    let (password, status) = readPassword(keychain: keychain)
    guard let password = password else { warn("read failed: \(statusText(status))"); exit(8) }
    print(password)
case "sanitize":
    print(sanitize(args.dropFirst().joined(separator: " "), maxScalars: reasonMaxScalars,
                   tailScalars: reasonTailScalars))
#endif
case "askpass":
    askpass(prompt: args.count > 1 ? args[1] : "Password:")
default:
    // Run directly as SUDO_ASKPASS: the only argument is sudo's prompt.
    askpass(prompt: args.first ?? "Password:")
}
