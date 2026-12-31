import Foundation

/// A site is a web domain with its pages.  Its name is the domain, in small letters,
/// with no dot at the end; a subdomain is another site.
enum Site {
    /// The name of the site that `text` names, or nil if it names none.
    static func of(_ text: String) -> String? {
        var name = text.trimmingCharacters(in: .whitespacesAndNewlines)
        if name.hasSuffix(".") { name.removeLast() }
        guard !name.isEmpty, !name.contains(where: { "/?#@:%\\[] ".contains($0) }) else { return nil }
        if !name.allSatisfy(\.isASCII) {
            // The form in which a domain in another script stands on the web, as xn--….
            guard let url = URL(string: "https://\(name)/"), let host = url.host(percentEncoded: true),
                  host.allSatisfy(\.isASCII) else { return nil }
            name = host
        }
        name = name.lowercased()
        let labels = name.split(separator: ".", omittingEmptySubsequences: false)
        guard name.count <= 253, labels.count >= 2, labels.allSatisfy(isLabel) else { return nil }
        // The numbers of a machine, as 10.0.0.1, are no domain.
        guard labels.last!.contains(where: { ("a"..."z").contains($0) }) else { return nil }
        return name
    }

    private static func isLabel(_ label: Substring) -> Bool {
        let signs = label.utf8
        return (1...63).contains(signs.count) && signs.first != UInt8(ascii: "-") && signs.last != UInt8(ascii: "-")
            && signs.allSatisfy { (97...122).contains($0) || (48...57).contains($0) || $0 == UInt8(ascii: "-") || $0 == UInt8(ascii: "_") }
    }
}

/// The App's side: the App holds the sites, and answers for each page by them.  The
/// Browser's own build does not have this file.
struct Sites {
    let names: Set<String>

    init(_ names: [String]) { self.names = Set(names.compactMap(Site.of)) }

    /// Whether `address`, as the web view writes it, is a page of one of the sites.
    func allows(_ address: String) -> Bool {
        address.hasPrefix("https://") && Self.hostOf(address).map(names.contains) == true
    }

    /// The domain in `address`, or nil.  The web view gives an address in one form:
    /// small letters in the scheme and the domain, and no backslash.  An address in
    /// another form has no domain here, so it is not opened.
    static func hostOf(_ address: String) -> String? {
        guard let scheme = ["https://", "http://"].first(where: address.hasPrefix) else { return nil }
        let authority = address.dropFirst(scheme.count).prefix { !"/?#".contains($0) }
        let host = authority.prefix { $0 != ":" }
        guard authority.dropFirst(host.count).dropFirst().allSatisfy({ ("0"..."9").contains($0) }) else { return nil }
        let bare = host.hasSuffix(".") ? String(host.dropLast()) : String(host)
        return Site.of(bare) == bare ? bare : nil
    }
}
