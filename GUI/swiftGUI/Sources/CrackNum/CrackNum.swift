import SwiftUI
import AppKit

// MARK: - Tool discovery
//
// We locate `crackNum` and `z3` purely from the user's PATH — nothing is
// hardcoded. Two tiers:
//
//   1. The PATH we already inherited. When launched from a terminal, this is the
//      user's full shell PATH and already contains everything, so we're done —
//      and we never spawn a shell.
//   2. Only if a tool isn't found there (the Finder/launchd case, where the app
//      inherits a stripped-down PATH), we ask an interactive login shell for the
//      real PATH. That case has no controlling terminal, so `zsh -i` is safe.
//
// This ordering matters: `zsh -i` opens /dev/tty directly (line editor + any
// shell-integration cursor queries in ~/.zshrc), so spawning it while a
// controlling terminal is present hangs. Launching from a terminal hits tier 1
// only, so the shell is never invoked there.

enum Tools {
    static let inheritedPath = ProcessInfo.processInfo.environment["PATH"] ?? "/usr/bin:/bin"

    /// The user's full PATH per an interactive login shell. Computed lazily, and
    /// only reached when a tool is missing from `inheritedPath`.
    static let loginPath: String = {
        let shell = ProcessInfo.processInfo.environment["SHELL"] ?? "/bin/zsh"
        let proc = Process()
        proc.executableURL = URL(fileURLWithPath: shell)
        // -i -l -c: interactive login shell so ~/.zshrc (where PATH additions
        // usually live) is sourced. Sentinels guard against banner/compinit noise.
        proc.arguments = ["-ilc", "printf '<<<PATH:%s:PATH>>>' \"$PATH\""]
        let pipe = Pipe()
        proc.standardOutput = pipe
        proc.standardError = Pipe()
        proc.standardInput = FileHandle.nullDevice
        do {
            try proc.run()
            proc.waitUntilExit()
            let raw = String(data: pipe.fileHandleForReading.readDataToEndOfFile(), encoding: .utf8) ?? ""
            if let lo = raw.range(of: "<<<PATH:"),
               let hi = raw.range(of: ":PATH>>>", range: lo.upperBound..<raw.endIndex) {
                return String(raw[lo.upperBound..<hi.lowerBound])
            }
        } catch { }
        return ""
    }()

    private static func search(_ name: String, in path: String) -> String? {
        let fm = FileManager.default
        for dir in path.split(separator: ":") {
            let candidate = "\(dir)/\(name)"
            // isExecutableFile is true for directories too (they carry the search
            // bit), so a directory named e.g. crackNum sitting on the PATH would
            // otherwise be picked up and then fail to execute. Insist on a file.
            var isDir: ObjCBool = false
            guard fm.fileExists(atPath: candidate, isDirectory: &isDir), !isDir.boolValue else { continue }
            if fm.isExecutableFile(atPath: candidate) { return candidate }
        }
        return nil
    }

    /// Locate an executable: inherited PATH first, then the login-shell PATH.
    static func locate(_ name: String) -> String? {
        search(name, in: inheritedPath) ?? search(name, in: loginPath)
    }

    static let crackNum: String? = locate("crackNum")
    static let z3: String? = locate("z3")

    /// The version crackNum reports, e.g. "4.3". Asked of the binary rather than
    /// carried here, so the footer cannot claim a version other than the one that
    /// is actually answering. Resolved once, lazily; nil if crackNum is missing
    /// or says something unexpected, in which case the footer stays quiet.
    static let version: String? = {
        guard let crackNum = crackNum else { return nil }
        let proc = Process()
        proc.executableURL = URL(fileURLWithPath: crackNum)
        proc.arguments = ["-v"]
        var env = ProcessInfo.processInfo.environment
        env["PATH"] = childPath
        proc.environment = env
        let pipe = Pipe()
        proc.standardOutput = pipe
        proc.standardError = pipe
        proc.standardInput = FileHandle.nullDevice
        do {
            try proc.run()
            let data = pipe.fileHandleForReading.readDataToEndOfFile()
            proc.waitUntilExit()
            guard proc.terminationStatus == 0,
                  let raw = String(data: data, encoding: .utf8) else { return nil }
            // "crackNum v4.3, (c) Levent Erkok. Released with a BSD3 license."
            guard let v = raw.range(of: #"\bv\d[\w.]*"#, options: .regularExpression) else { return nil }
            return String(raw[v].dropFirst())
        } catch {
            return nil
        }
    }()

    /// PATH to hand to the crackNum child: the dirs of the tools we resolved,
    /// followed by the inherited PATH. Avoids forcing the login-shell query.
    static var childPath: String {
        var dirs: [String] = []
        for tool in [crackNum, z3] {
            if let t = tool { dirs.append((t as NSString).deletingLastPathComponent) }
        }
        let all = dirs + inheritedPath.split(separator: ":").map(String.init)
        var seen = Set<String>()
        return all.filter { seen.insert($0).inserted && !$0.isEmpty }.joined(separator: ":")
    }
}


// MARK: - Format definitions

struct Format: Identifiable, Hashable {
    let id: String        // stable code, e.g. "fsp"
    let label: String     // shown in the list
    let kind: Kind

    enum Kind: Hashable {
        case fixedFloat(String)   // e.g. "fe4m3", "fsp"
        case customFloat
        case fixedWord(Int)       // bit count
        case customWord
        case fixedInt(Int)
        case customInt
    }
}

struct FormatSection: Identifiable {
    let id = UUID()
    let title: String
    let formats: [Format]
}

// The floats are grouped by provenance rather than by width: first the formats that
// exist because of machine learning (the narrow FP4/FP8 ones, plus bfloat16 and TF32),
// then the IEEE-754 ones. Order here is the order the sidebar shows. The ids are what
// parseArgs maps -f/-w/-i onto, so they stay put even when a format moves from one
// group to another.
let formatSections: [FormatSection] = [
    FormatSection(title: "AI formats", formats: [
        Format(id: "ffp4",     label: "FP4 (E2M1)", kind: .fixedFloat("ffp4")),
        Format(id: "ffp4e0m3", label: "FP4 (E0M3)", kind: .fixedFloat("ffp4e0m3")),
        Format(id: "fe4m3",    label: "FP8 (E4M3)", kind: .fixedFloat("fe4m3")),
        Format(id: "fe5m2",    label: "FP8 (E5M2)", kind: .fixedFloat("fe5m2")),
        Format(id: "fe8m0",    label: "FP8 (E8M0)", kind: .fixedFloat("fe8m0")),
        Format(id: "fue5m3",   label: "FP8 (UE5M3)", kind: .fixedFloat("fue5m3")),
        Format(id: "fbp",      label: "Brain",      kind: .fixedFloat("fbp")),
        Format(id: "ftf32",    label: "TF32",       kind: .fixedFloat("ftf32")),
    ]),
    FormatSection(title: "IEEE-754", formats: [
        Format(id: "fhp",      label: "Half",       kind: .fixedFloat("fhp")),
        Format(id: "fsp",      label: "Single",     kind: .fixedFloat("fsp")),
        Format(id: "fdp",      label: "Double",     kind: .fixedFloat("fdp")),
        Format(id: "fqp",      label: "Quad",       kind: .fixedFloat("fqp")),
        Format(id: "fcs",      label: "Custom",     kind: .customFloat),
    ]),
    FormatSection(title: "Integer (Signed)", formats: [
        Format(id: "i8",  label: "8-bit",  kind: .fixedInt(8)),
        Format(id: "i16", label: "16-bit", kind: .fixedInt(16)),
        Format(id: "i32", label: "32-bit", kind: .fixedInt(32)),
        Format(id: "i64", label: "64-bit", kind: .fixedInt(64)),
        Format(id: "ics", label: "Custom", kind: .customInt),
    ]),
    FormatSection(title: "Word (Unsigned)", formats: [
        Format(id: "w8",  label: "8-bit",  kind: .fixedWord(8)),
        Format(id: "w16", label: "16-bit", kind: .fixedWord(16)),
        Format(id: "w32", label: "32-bit", kind: .fixedWord(32)),
        Format(id: "w64", label: "64-bit", kind: .fixedWord(64)),
        Format(id: "wcs", label: "Custom", kind: .customWord),
    ]),
]

let roundingModes = ["RNE", "RNA", "RTP", "RTN", "RTZ"]
let roundingLabels: [String: String] = [
    "RNE": "RNE (Nearest, ties to even)",
    "RNA": "RNA (Nearest, ties to away)",
    "RTP": "RTP (Toward +\u{221E})",
    "RTN": "RTN (Toward -\u{221E})",
    "RTZ": "RTZ (Toward 0)",
]

// MARK: - Runner

/// Result of building a precision flag: either the flag, or a validation message to show.
enum FlagResult {
    case flag(String)
    case invalid(String)
}

/// Build the crackNum precision flag for a format, given custom widths.
func precisionFlag(for kind: Format.Kind, bitWidth: Int, expWidth: Int) -> FlagResult {
    switch kind {
    case .fixedFloat(let f): return .flag("-\(f)")
    case .customFloat:
        // Only check that the widths describe a well-formed layout; crackNum itself
        // owns the remaining limits (and reports solver restrictions readably).
        let sigWidth = bitWidth - expWidth - 1
        if expWidth < 1 || sigWidth < 0 {
            return .invalid("""
            Invalid custom FP format:
              Total width: \(bitWidth)
                Sign       :    1
                Exponent   : \(String(format: "%4d", expWidth))
                Significand: \(String(format: "%4d", sigWidth)) (Total = Sign + Exponent + Significand)

            Exponent must be at least 1 bit, and the total width must leave room for it and the sign.
            """)
        }
        // crackNum's -fE+S: E exponent bits, S significand bits *including* the implied bit.
        return .flag("-f\(expWidth)+\(bitWidth - expWidth)")
    case .fixedWord(let n): return .flag("-w\(n)")
    case .customWord:       return .flag("-w\(bitWidth)")
    case .fixedInt(let n):  return .flag("-i\(n)")
    case .customInt:        return .flag("-i\(bitWidth)")
    }
}

/// Run crackNum, returning combined stdout+stderr text (mirrors the Tcl's 2>@1).
func runCrackNum(flag: String, rounding: String, value: String) -> String {
    guard let crackNum = Tools.crackNum else {
        return "crackNum: Cannot locate the 'crackNum' binary on your PATH.\n\n"
             + "Make sure it is installed and reachable (e.g. `which crackNum` works in your terminal)."
    }
    guard let z3 = Tools.z3 else {
        return "crackNum: Cannot locate the 'z3' binary on your PATH.\n\n"
             + "Make sure it is installed and reachable (e.g. `which z3` works in your terminal)."
    }

    let rmParam = "-r\(rounding)"
    // We never pass -l: crackNum infers the lane count from Verilog (N'h) input,
    // and everything else is a single lane.
    let args = [flag, rmParam, "--", value]

    let proc = Process()
    proc.executableURL = URL(fileURLWithPath: crackNum)
    proc.arguments = args
    var env = ProcessInfo.processInfo.environment
    env["SBV_Z3"] = z3
    env["PATH"] = Tools.childPath
    proc.environment = env

    let pipe = Pipe()
    proc.standardOutput = pipe
    proc.standardError = pipe   // merge stderr into stdout
    proc.standardInput = FileHandle.nullDevice   // crackNum reads its value from argv, not stdin

    do {
        try proc.run()
        let data = pipe.fileHandleForReading.readDataToEndOfFile()
        proc.waitUntilExit()
        var result = String(data: data, encoding: .utf8) ?? ""
        if proc.terminationStatus != 0 {
            let cmd = "\(crackNum) \(args.joined(separator: " "))"
            result += "\n\n** Call to crackNum failed! Make sure the value makes sense for the chosen format."
            result += "\n**"
            result += "\n**   Run: \(cmd)"
            result += "\n**"
            result += "\n**   Value : \(value)"
        }
        return result
    } catch {
        return "Failed to launch crackNum: \(error.localizedDescription)"
    }
}

// MARK: - UI

/// Where the GUIs send bug reports. Same destination in the Swift, Tcl, Windows
/// and web front ends, so a report lands in the same place whichever one is used.
let issuesURL = URL(string: "https://github.com/LeventErkok/crackNum/issues")!

/// The project itself, behind the version in the footer.
let repoURL = URL(string: "https://github.com/LeventErkok/crackNum")!

/// Parsed crackNum-style command-line arguments.
struct ParsedArgs {
    var value: String?
    var formatCode: Format.Id?
    var bitWidth: Int?
    var expWidth: Int?
    var rounding: String?
}

extension Model {
    /// Parse the crackNum flags forwarded by `crackNum --gui …`: -f<fmt>, -w<N>,
    /// -i<N>, -r<mode> in their attached form (-fsp, -w32, -rRTZ), plus `--` to
    /// introduce a value that begins with '-'. crackNum's Haskell front-end has
    /// already parsed and validated these, so we only handle the canonical
    /// attached forms; any other flag (-l lanes, -d, -v, …) is ignored.
    static func parseArgs(_ args: [String]) -> ParsedArgs {
        var p = ParsedArgs()
        var values: [String] = []
        var i = 0

        while i < args.count {
            let a = args[i]
            if a == "--" {                       // rest are values (e.g. a negative number)
                values.append(contentsOf: args[(i + 1)...])
                break
            }
            if a.hasPrefix("-f") {
                applyFloat(&p, String(a.dropFirst(2)).lowercased())
            } else if a.hasPrefix("-w") {
                applyInteger(&p, unsigned: true, String(a.dropFirst(2)))
            } else if a.hasPrefix("-i") {
                applyInteger(&p, unsigned: false, String(a.dropFirst(2)))
            } else if a.hasPrefix("-r") {
                let rm = String(a.dropFirst(2)).uppercased()
                if roundingModes.contains(rm) { p.rounding = rm }
            } else if a.hasPrefix("-") && a != "-" {
                // Some other flag (-l lanes, -d, --debug, -v, …): ignore.
            } else {
                values.append(a)
            }
            i += 1
        }

        if !values.isEmpty { p.value = values.joined(separator: " ") }
        return p
    }

    private static func applyFloat(_ p: inout ParsedArgs, _ v: String) {
        switch v {
        case "sp":      p.formatCode = "fsp"
        case "dp":      p.formatCode = "fdp"
        case "qp":      p.formatCode = "fqp"
        case "hp":      p.formatCode = "fhp"
        case "bp":      p.formatCode = "fbp"
        case "tf32":    p.formatCode = "ftf32"
        case "e4m3":    p.formatCode = "fe4m3"
        case "e5m2":    p.formatCode = "fe5m2"
        case "fp4":     p.formatCode = "ffp4"
        case "fp4e0m3": p.formatCode = "ffp4e0m3"
        case "e8m0":    p.formatCode = "fe8m0"
        case "ue5m3":   p.formatCode = "fue5m3"
        default:
            // Custom "E+S": E exponent bits, S significand bits (incl. implicit).
            let parts = v.split(separator: "+", maxSplits: 1)
            if parts.count == 2, let e = Int(parts[0]), let s = Int(parts[1]) {
                p.formatCode = "fcs"
                p.expWidth   = e
                p.bitWidth   = e + s      // total width = 1 sign + E + (S-1) stored = E + S
            }
        }
    }

    private static func applyInteger(_ p: inout ParsedArgs, unsigned: Bool, _ v: String) {
        let prefix = unsigned ? "w" : "i"
        if ["8", "16", "32", "64"].contains(v) {
            p.formatCode = prefix + v
        } else if let n = Int(v), n > 0 {
            p.formatCode = prefix + "cs"      // wcs / ics (custom width)
            p.bitWidth   = n
        }
    }
}

final class Model: ObservableObject {
    @Published var selection: Format.Id? = nil
    @Published var rounding = "RNE"
    @Published var value = ""
    @Published var bitWidth = "64"
    @Published var expWidth = "11"
    @Published var output = Model.welcome

    init() {
        // Parse crackNum-style arguments forwarded by `crackNum --gui ...`
        // (also works when running the binary directly, e.g. `CrackNum -fsp 2.5`).
        let parsed = Self.parseArgs(Array(CommandLine.arguments.dropFirst()))
        if let v  = parsed.value    { value    = v }
        if let bw = parsed.bitWidth { bitWidth = String(bw) }
        if let ew = parsed.expWidth { expWidth = String(ew) }
        if let rm = parsed.rounding { rounding = rm }
        selection = parsed.formatCode
        // If a format was supplied, crack immediately so the window opens with results.
        if parsed.formatCode != nil { run() }
    }

    static let welcome = """
    Enter a value above, then pick a format on the left to crack it.

    You can:
      - ENCODE: from a mathematical value to its internal representation
      - DECODE: from an internal representation to its mathematical value

    Encoding:
      - Enter a decimal value (2.5, -4.1e5) or hex float (0x2.4p3).
      - You can pass NaN, Inf, -0, -Inf for special values.
      - For floats, pick a rounding mode.
      - Plain 0x, 0b, N'h patterns decode; hex floats (0x2.4p3) encode.

    Decoding:
      - Use hex (0x), binary (0b), or Verilog (N'h) notation.
      - You may use _, - or space as separators for readability.
      - Verilog N'h: N is the total width, split into N/format-size lanes.
    """

    var selectedFormat: Format? {
        guard let sel = selection else { return nil }
        return formatSections.flatMap(\.formats).first { $0.id == sel }
    }

    /// What the width box is currently driving. It is shared by all three "Custom"
    /// entries -- IEEE-754 float, signed integer, and unsigned word -- but only the
    /// float has an exponent, and with a fixed format selected nothing in the box
    /// does anything at all. So both the heading and which rows stay live have to
    /// follow the selection, rather than naming one of the three and hoping.
    var customBox: (heading: String, widthApplies: Bool, exponentApplies: Bool) {
        switch selectedFormat?.kind {
        case .customFloat?: return ("Custom IEEE-754 float:", true,  true)
        case .customInt?:   return ("Custom signed integer:", true,  false)
        case .customWord?:  return ("Custom unsigned word:",  true,  false)
        default:            return ("Custom format:",         false, false)
        }
    }

    func run() {
        guard let fmt = selectedFormat else { return }
        let bw = Int(bitWidth) ?? 0
        let ew = Int(expWidth) ?? 0
        switch precisionFlag(for: fmt.kind, bitWidth: bw, expWidth: ew) {
        case .invalid(let msg):
            output = msg
        case .flag(let flag):
            // An empty box is not a value. This used to default to "0", which cracked a
            // number the user had never typed and presented the result exactly like a
            // real one -- right down to "Conversion from \"0\" was exact". Say what is
            // missing instead of inventing input.
            let text: String
            if value.trimmingCharacters(in: .whitespaces).isEmpty {
                text = "Enter a value above to crack it."
            } else {
                text = runCrackNum(flag: flag, rounding: rounding, value: value)
            }
            let kind: String
            if text.contains("ENCODED") { kind = "Encoding in format" }
            else if text.contains("DECODED") { kind = "Decoded using format" }
            else { kind = "Format" }
            output = "[\(kind): \(fmt.label)]\n\n\(text)"
        }
    }
}

extension Format { typealias Id = String }

// Select the property wrapper, not the macOS 27 State macro, whose plugin is
// absent from some Command Line Tools installations.
private typealias ViewState<Value> = State<Value>

struct ContentView: View {
    @StateObject private var model = Model()
    @ViewState private var fontSize: CGFloat = 12

    var body: some View {
        VStack(spacing: 8) {
            // Value entry row (with zoom / help controls on the left)
            HStack {
                Button { fontSize = max(6, fontSize - 1) } label: { Image(systemName: "minus.magnifyingglass") }
                Button { fontSize += 1 } label: { Image(systemName: "plus.magnifyingglass") }
                Button { model.output = Model.welcome } label: { Image(systemName: "questionmark.circle") }
                Spacer()
                Text("Value")
                    .font(.system(.body, design: .monospaced))
                TextField("Enter a number or bit pattern", text: $model.value)
                    .textFieldStyle(.roundedBorder)
                    .font(.system(.body, design: .monospaced))
                    .frame(width: 340)
                    .onSubmit { model.run() }
            }
            .padding(.horizontal)
            .padding(.top, 8)

            HStack(alignment: .top, spacing: 8) {
                sidebar
                    .frame(width: 240)

                // Results
                GeometryReader { geo in
                    ScrollView([.vertical, .horizontal]) {
                        Text(model.output)
                            .font(.system(size: fontSize, design: .monospaced))
                            .textSelection(.enabled)
                            .multilineTextAlignment(.leading)
                            .padding(8)
                            // Fill the viewport and pin content to the top-left,
                            // so short output starts at the top and longer output scrolls.
                            .frame(minWidth: geo.size.width,
                                   minHeight: geo.size.height,
                                   alignment: .topLeading)
                    }
                }
                .frame(maxWidth: .infinity, maxHeight: .infinity)
                .background(Color(nsColor: .textBackgroundColor))
                .border(Color(nsColor: .separatorColor))
            }
            .padding(.horizontal)

            footer
                .padding(.horizontal)
                .padding(.bottom, 8)
        }
        .frame(minWidth: 820, minHeight: 560)
    }

    /// Version, and a way to report what it got wrong. The version is omitted
    /// rather than guessed at if crackNum could not be asked -- in that case the
    /// output pane is already saying the binary is missing, and a footer
    /// inventing a number on top of that would be actively misleading.
    private var footer: some View {
        HStack(spacing: 12) {
            if let v = Tools.version {
                Link("crackNum v\(v)", destination: repoURL)
            }
            Spacer()
            Link("Bugs/Feedback?", destination: issuesURL)
        }
        .font(.caption)
        .underline()
        // No .foregroundStyle(.secondary) here: it applies to the Links as well
        // and flattens them to the same grey as ordinary text, which is exactly
        // what made them unrecognisable as links. Left to render in the accent
        // colour, matching the blue-and-underlined treatment in the Tcl and web
        // footers.
    }

    private var sidebar: some View {
        VStack(alignment: .leading, spacing: 8) {
            List(selection: $model.selection) {
                ForEach(formatSections) { section in
                    Section(section.title) {
                        ForEach(section.formats) { fmt in
                            Text(fmt.label).tag(fmt.id)
                        }
                    }
                }
            }
            .frame(minHeight: 260)
            .onChange(of: model.selection) { _ in model.run() }

            // Rounding mode
            VStack(alignment: .leading, spacing: 2) {
                Text("Rounding mode").font(.caption).foregroundStyle(.secondary)
                Picker("", selection: $model.rounding) {
                    ForEach(roundingModes, id: \.self) { rm in
                        Text(roundingLabels[rm] ?? rm).tag(rm)
                    }
                }
                .labelsHidden()
                .onChange(of: model.rounding) { _ in model.run() }
            }

            // Custom parameters. The heading sits above an unlabelled GroupBox rather
            // than being the box's own title: that keeps the box's grey background while
            // letting the heading line up flush left with "Rounding mode" above it,
            // instead of being indented past it by the box's title inset.
            VStack(alignment: .leading, spacing: 2) {
                Text(model.customBox.heading).font(.caption).foregroundStyle(.secondary)
                GroupBox {
                    VStack(alignment: .leading, spacing: 6) {
                        widthRow("Total width:",    text: $model.bitWidth, enabled: model.customBox.widthApplies)
                        widthRow("Exponent width:", text: $model.expWidth, enabled: model.customBox.exponentApplies)
                    }
                    .font(.system(.body, design: .monospaced))
                }
            }
        }
    }

    /// One labelled width field for the custom box. A row that does not apply is
    /// dimmed as well as made inert: SwiftUI greys the TextField on its own, but not
    /// the Text beside it, so the opacity is carried by the whole row.
    private func widthRow(_ label: String, text: Binding<String>, enabled: Bool) -> some View {
        HStack {
            Text(label)
            Spacer()
            TextField("", text: text)
                .frame(width: 70)
                .multilineTextAlignment(.trailing)
                .onSubmit { model.run() }
        }
        .disabled(!enabled)
        .opacity(enabled ? 1 : 0.5)
    }
}

// MARK: - App entry
//
// We drive NSApplication directly and create the window in AppKit (hosting the
// SwiftUI view) rather than using SwiftUI's `WindowGroup` scene. SwiftUI's scene
// lifecycle only creates its window reliably for a proper .app bundle; a bare
// executable run from a terminal ends up with no window at all. Creating the
// NSWindow ourselves works identically whether bundled or not.

final class AppDelegate: NSObject, NSApplicationDelegate {
    var window: NSWindow?

    func applicationDidFinishLaunching(_ notification: Notification) {
        NSApp.setActivationPolicy(.regular)

        let hosting = NSHostingController(rootView: ContentView())
        let window = NSWindow(contentViewController: hosting)
        window.title = "CrackNum"
        window.styleMask = [.titled, .closable, .miniaturizable, .resizable]
        window.setContentSize(NSSize(width: 1040, height: 600))
        window.center()
        self.window = window   // retain it

        window.makeKeyAndOrderFront(nil)
        window.orderFrontRegardless()
        NSApp.activate(ignoringOtherApps: true)
    }

    func applicationShouldTerminateAfterLastWindowClosed(_ sender: NSApplication) -> Bool { true }
}

/// Build a minimal main menu so ⌘Q / ⌘W / ⌘C-V etc. work.
private func makeMainMenu() -> NSMenu {
    let mainMenu = NSMenu()

    let appItem = NSMenuItem()
    mainMenu.addItem(appItem)
    let appMenu = NSMenu()
    appItem.submenu = appMenu
    appMenu.addItem(withTitle: "Hide CrackNum", action: #selector(NSApplication.hide(_:)), keyEquivalent: "h")
    appMenu.addItem(.separator())
    appMenu.addItem(withTitle: "Quit CrackNum", action: #selector(NSApplication.terminate(_:)), keyEquivalent: "q")

    let fileItem = NSMenuItem()
    mainMenu.addItem(fileItem)
    let fileMenu = NSMenu(title: "File")
    fileItem.submenu = fileMenu
    // ⌘W closes the key window (routed through the responder chain).
    fileMenu.addItem(withTitle: "Close", action: #selector(NSWindow.performClose(_:)), keyEquivalent: "w")

    let editItem = NSMenuItem()
    mainMenu.addItem(editItem)
    let editMenu = NSMenu(title: "Edit")
    editItem.submenu = editMenu
    editMenu.addItem(withTitle: "Cut",        action: #selector(NSText.cut(_:)),       keyEquivalent: "x")
    editMenu.addItem(withTitle: "Copy",       action: #selector(NSText.copy(_:)),      keyEquivalent: "c")
    editMenu.addItem(withTitle: "Paste",      action: #selector(NSText.paste(_:)),     keyEquivalent: "v")
    editMenu.addItem(withTitle: "Select All", action: #selector(NSText.selectAll(_:)), keyEquivalent: "a")

    return mainMenu
}

@main
enum Main {
    static func main() {
        let app = NSApplication.shared
        app.mainMenu = makeMainMenu()
        let delegate = AppDelegate()
        app.delegate = delegate
        app.run()
    }
}
