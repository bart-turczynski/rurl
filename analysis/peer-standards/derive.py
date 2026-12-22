"""Independent, bounded no-base derivations for the frozen inputs only.
The trace is ordered. Each token expands via README, including the terminal
production/state on rejection. Unsupported shapes must stop the run.
"""
import re

SCHEME = re.compile(r"([a-zA-Z][a-zA-Z0-9+.-]*):")
DEFAULT = {"ftp": "21", "http": "80", "https": "443", "ws": "80", "wss": "443"}
PCT = r"%[0-9a-fA-F]{2}"
NAME = r"[a-zA-Z0-9._~!$&'()*+,;=-]"
FORBIDDEN = "\x00\t\n\r #/:<>?@[\\]^|"
QUERY = ' "#<>'
PATH = QUERY + "?^\x60{}"
USER = PATH + "/:;=@[\\]|"


class Invalid(Exception):
    """Only for a proved rejection."""


def split(value, delimiter):
    head, found, tail = value.partition(delimiter)
    return head, tail if found else None


def suffix(query, fragment):
    return ("" if query is None else "?" + query) + (
        "" if fragment is None else "#" + fragment)


def literal(host):
    # Both grammars require eight pieces after :: expansion. A dotted
    # tail consumes two, with four shortest decimal octets. No zone IDs.
    if not host.endswith("]") or "%" in host:
        raise Invalid("IP-literal brackets or zone")
    address = host[1:-1]
    if "." in address:
        head, sep, tail = address.rpartition(":")
        parts = tail.split(".")
        if not sep or len(parts) != 4 or any(
                not re.fullmatch("0|[1-9][0-9]{0,2}", s) or int(s) > 255 for s in parts):
            raise Invalid("IPv6 dotted tail needs four shortest octets")
        a, b, c, d = map(int, parts)
        address = f"{head}:{a*256+b:x}:{c*256+d:x}"
    left, compression, right = address.partition("::")
    front = left.split(":") if left else []
    back = right.split(":") if right else []
    gap = 8 - len(front) - len(back)
    if (compression and gap < 1) or (not compression and gap != 0):
        raise Invalid("IPv6 piece count")
    if any(not re.fullmatch("[0-9A-Fa-f]{1,4}", p) for p in front + back):
        raise Invalid("IPv6 repeated compression or invalid h16")
    pieces = [f"{int(p, 16):x}" for p in front + ["0"] * gap + back]
    # First longest run, at least two pieces. Never emit a dotted tail.
    best, start, run = 1, None, 0
    for i, piece in enumerate(pieces):
        run = run + 1 if piece == "0" else 0
        if run > best:
            best, start = run, i + 1 - run
    if start is None:
        return "[" + ":".join(pieces) + "]"
    return "[" + ":".join(pieces[:start]) + "::" + ":".join(pieces[start+best:]) + "]"


def host_port(text):
    if text.startswith("[") and "]" in text:
        host, _, tail = text.partition("]")
        if tail and not tail.startswith(":"):
            raise Invalid("text after IP-literal")
        return host + "]", tail[1:] if tail else None
    return split(text, ":")


def ipv4_number(part):
    if not part:
        return None
    base = 10
    if part.startswith("0x"):
        base, part = 16, part[2:]
    elif len(part) >= 2 and part.startswith("0"):
        base, part = 8, part[1:]
    if set(part) - set("0123456789abcdef"[:base]):
        return None
    return int(part or "0", base)


def domain(raw, trace):
    trace.append("W domain")
    try:
        octets = re.sub(PCT.encode(), lambda m: bytes([int(m[0][1:], 16)]), raw.encode())
        host = octets.decode("utf8")
    except UnicodeDecodeError as exc:
        raise Invalid("domain invalid UTF-8 produces U+FFFD") from exc
    if host.isascii():
        host = host.lower()
    else:
        trace.append("U ToASCII")
        if any(c in host for c in "\ufffd\uffff"):
            raise Invalid("disallowed scalar")
        if any(not c.isascii() and c not in "。．｡\xadüéğıヒニ💩" for c in host):
            raise ValueError("unreviewed mapping " + repr(host))
        # Already NFC, no combining initials, joiners, RTL or ACE inputs.
        mapped = host.lower().translate(str.maketrans("。．｡", "...", "\xad"))
        host = ".".join(label if label.isascii() else
                        "xn--" + label.encode("punycode").decode("ascii")
                        for label in mapped.split("."))
        trace.append("mapped=" + host)
    if not host:
        raise Invalid("empty after mapping")
    for c in host:
        if c in FORBIDDEN + "%\x7f" or ord(c) < 32:
            raise Invalid(f"forbidden domain U+{ord(c):04X}")
    parts = host.removesuffix(".").split(".")
    if not parts[-1].isdigit() and ipv4_number(parts[-1]) is None:
        return host
    trace.append("W IPv4")
    if len(parts) > 4:
        raise Invalid("too many parts")
    numbers = [ipv4_number(x) for x in parts]
    trace.append("parts=" + repr(numbers))
    if None in numbers:
        raise Invalid("non-numeric part")
    if any(n > 255 for n in numbers[:-1]) or numbers[-1] >= 256 ** (5-len(parts)):
        raise Invalid("IPv4 part overflow")
    if len(parts) < 4 or host.endswith(".") or any(
            str(n) != part for n, part in zip(numbers, parts)):
        trace.append("validation: noncanonical IPv4")
    address = numbers[-1] + sum(n << (24-8*i) for i, n in enumerate(numbers[:-1]))
    return ".".join(map(str, address.to_bytes(4, "big")))


def encode(value, extra):
    if value is None:
        return None
    return "".join(f"%{b:02X}" if b < 32 or b > 126 or chr(b) in extra else chr(b)
                   for b in value.encode())


def path_segments(path, web, trace):
    # Only absolute list paths contain dot segments in this corpus.
    segments = path.split("/")
    out = []
    for i, segment in enumerate(segments):
        test = re.sub("%2[eE]", ".", segment) if web else segment
        if test not in (".", ".."):
            out.append(segment)
            continue
        if not path.startswith("/"):
            raise ValueError("unreviewed rootless dots")
        trace.append("shorten" if test == ".." else "skip dot")
        if test == ".." and len(out) > 1:
            out.pop()
        if i == len(segments)-1:
            out.append("")
    return "/".join(out)


def whatwg(value, trace):
    trace.append("W preprocessing")
    text = value.strip("".join(map(chr, range(33)))).translate(
        str.maketrans("", "", "\r\n\t"))
    if text != value:
        trace.append("validation: controls removed")
    match = SCHEME.match(text)
    if not match:
        raise Invalid("W no scheme without base")
    scheme = match[1].lower()
    trace.append("W scheme=" + scheme)
    body, frag = split(text[match.end():], "#")
    body, query = split(body, "?")
    special = scheme in DEFAULT or scheme == "file"
    if special and "\\" in body:
        trace.append("validation: reverse solidus")
        body = body.replace("\\", "/")
    authority = body.startswith("//")
    if scheme in DEFAULT:
        if not authority or body.startswith("///"):
            trace.append("validation: special slashes")
        body = "//" + body.lstrip("/")
        authority = True
    if scheme == "file" and not authority:
        raise ValueError("unreviewed file path")
    opaque = not authority and not body.startswith("/")
    user = password = ""
    host = port = None
    prefix = scheme + ":"
    path = body
    if authority:
        auth, slash, tail = body[2:].partition("/")
        path = slash + tail
        if scheme == "file":
            trace.append("W file host")
            raw = auth
        else:
            trace.append("W authority")
            info, at, server = auth.rpartition("@")
            if at:
                trace.append("validation: credentials")
                name, secret = split(info, ":")
                user, password = encode(name, USER), encode(secret or "", USER)
                if not server:
                    raise Invalid("missing host after @")
            raw, port = host_port(server)
            if not raw and (special or port is not None):
                raise Invalid("W host missing")
        if raw.startswith("["):
            trace.append("W IPv6")
            host = literal(raw)
        elif special:
            host = domain(raw, trace) if raw else ""
            if scheme == "file" and host == "localhost":
                host = ""
        else:
            trace.append("W opaque host")
            if any(c in FORBIDDEN for c in raw):
                raise Invalid("forbidden opaque host")
            host = encode(raw, "")
        if port is not None:
            trace.append("W port")
            if port and not re.fullmatch("[0-9]+", port):
                raise Invalid("port not ASCII digits")
            if port and int(port) > 65535:
                raise Invalid("port exceeds 65535")
            port = str(int(port)) if port else None
            if port and port == DEFAULT.get(scheme):
                trace.append("default port removed")
                port = None
        prefix += "//"
        if user or password:
            prefix += user + (":" + password if password else "") + "@"
        prefix += host + (":" + port if port else "")
    if opaque:
        trace.append("W opaque path")
        if " " in path:
            trace.append("validation: opaque space")
        path = encode(path, "")
        if path.endswith(" "):
            path = path[:-1] + "%20"
    else:
        trace.append("W list path")
        path = path_segments(encode(path or ("/" if special else ""), PATH), True, trace)
        if host is None and path.startswith("//"):
            prefix += "/."
    trace.append("W query fragment")
    query = encode(query, QUERY + ("'" if special else ""))
    frag = encode(frag, ' "<>\x60')
    trace.append("W serialize")
    return dict(scheme=scheme, host=host, port=port, user=user, password=password,
                path=path, query=query, fragment=frag, serialization=prefix+path+suffix(query, frag))


def grammar(value, extra, production):
    if value is None:
        return
    rest = re.sub(PCT, "", value)
    for c in rest:
        if c not in extra and not re.fullmatch(NAME, c):
            raise Invalid(f"R {production} excludes U+{ord(c):04X} outside pct-encoded")


def normalize(value):
    def convert(match):
        c = chr(int(match[0][1:], 16))
        return c if re.fullmatch("[a-zA-Z0-9._~-]", c) else match[0].upper()
    return re.sub(PCT, convert, value) if value is not None else None


def rfc(value, trace, normalized):
    trace.append("R URI-reference")
    if not value.isascii():
        raise Invalid("R outside ASCII")
    match = SCHEME.match(value)
    scheme = match[1] if match else None
    body, frag = split(value[match.end():] if match else value, "#")
    body, query = split(body, "?")
    grammar(query, ":@/?", "query")
    grammar(frag, ":@/?", "fragment")
    user = password = host = port = None
    path = body
    if body.startswith("//"):
        trace.append("R authority path-abempty")
        auth, slash, tail = body[2:].partition("/")
        path = slash + tail
        info, at, server = auth.rpartition("@")
        grammar(info, ":", "userinfo")
        if at:
            trace.append("R userinfo")
            user, password = split(info, ":")
        host, port = host_port(server)
        if host.startswith("["):
            trace.append("R IP-literal")
            if host.lower().startswith("[v"):
                raise ValueError("unreviewed IPvFuture")
            literal(host)
        else:
            trace.append("R host")
            grammar(host, "", "reg-name")
        if port is not None:
            trace.append("R port")
        if port and not re.fullmatch("[0-9]+", port):
            raise Invalid("R port requires *DIGIT")
    elif not scheme and ":" in path.partition("/")[0]:
        raise Invalid("R path-noscheme colon")
    elif not path:
        trace.append("R path-empty")
    elif path.startswith("/"):
        trace.append("R path-absolute")
    else:
        trace.append("R path-rootless" if scheme else "R path-noscheme")
    grammar(path, ":@/", "path")
    serial = value if scheme else None
    if not scheme:
        trace.append("R unresolved")
    elif normalized:
        trace.append("R normalize")
        scheme = scheme.lower()
        prefix = scheme + ":"
        if host is not None:
            host = normalize(normalize(host).lower())
            prefix += "//" + (normalize(info) + at if at else "") + host
            if port and (scheme, port) not in (("http", "80"), ("https", "443")):
                prefix += ":" + port
        path = path_segments(normalize(path), False, trace)
        query, frag = normalize(query), normalize(frag)
        serial = prefix + (path or ("/" if host is not None else "")) + suffix(query, frag)
    else:
        trace.append("R source")
    return dict(scheme=scheme, host=host, port=port, user=user, password=password,
                path=path, query=query, fragment=frag, serialization=serial)


def derive(value, posture):
    trace = []
    try:
        if posture in ("default", "whatwg"):
            fields = whatwg(value, trace)
        elif posture in ("syntax", "normalized"):
            fields = rfc(value, trace, posture == "normalized")
        else:
            raise ValueError(posture)
        return dict(status="ok", **fields), trace
    except Invalid as exc:
        return {"status": "reject"}, trace + ["fatal: " + str(exc)]
