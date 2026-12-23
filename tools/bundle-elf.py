#!/usr/bin/env python3
"""Remove only the optional dependencies of the supported NeLisp ELF."""
import argparse
import re
import struct
from pathlib import Path

RETAIN = {"libc.so.6", "libm.so.6"}
OPTIONAL = {"libgnutls.so.30", "libfreetype.so.6", "libsqlite3.so.0"}
PREFIXES = ("gnutls_", "FT_", "sqlite3_")
# Review new imports before admitting a new runtime. An unexpected dependency
# must never be changed to a weak reference just because its prefix matches.
IMPORTS = set("""
toupper
tolower
dlopen
dlsym
dlerror
dlclose
gnutls_check_version
gnutls_global_init
gnutls_certificate_allocate_credentials
gnutls_init
gnutls_set_default_priority
gnutls_credentials_set
gnutls_server_name_set
gnutls_transport_set_int2
gnutls_handshake
gnutls_record_send
gnutls_record_recv
gnutls_protocol_get_version
gnutls_protocol_get_name
gnutls_bye
gnutls_deinit
gnutls_certificate_free_credentials
gnutls_global_deinit
FT_Init_FreeType
FT_Library_Version
FT_New_Face
FT_Set_Pixel_Sizes
FT_Get_Char_Index
FT_Get_Advance
FT_Load_Char
FT_Load_Glyph
FT_Render_Glyph
FT_Set_Transform
FT_Done_Face
FT_Done_FreeType
sqrt
pow
sin
cos
exp
log
log10
log2
tan
asin
acos
atan
atan2
floor
ceil
trunc
rint
hypot
ldexp
sqlite3_libversion
sqlite3_open_v2
sqlite3_close_v2
sqlite3_errmsg
sqlite3_exec
sqlite3_prepare_v2
sqlite3_step
sqlite3_reset
sqlite3_finalize
sqlite3_changes
sqlite3_last_insert_rowid
sqlite3_column_count
sqlite3_column_type
sqlite3_column_name
sqlite3_column_int64
sqlite3_column_double
sqlite3_column_text
sqlite3_column_blob
sqlite3_column_bytes
sqlite3_bind_null
sqlite3_bind_int64
sqlite3_bind_double
sqlite3_bind_text
""".split())
DYNAMIC_TAGS = {4, 5, 6, 7, 8, 9, 10, 11}


def require(condition, message):
    if not condition:
        raise ValueError(message)


def parse_elf(data, patched=False):
    require(data[:7] == b"\x7fELF\x02\x01\x01", "expected ELF64 little endian")
    kind, machine, version = struct.unpack_from("<HHI", data, 16)
    require((kind, machine, version) == (2, 62, 1), "expected x86-64 ET_EXEC")
    phoff, = struct.unpack_from("<Q", data, 32)
    ehsize, phsize, phnum = struct.unpack_from("<HHH", data, 52)
    require(ehsize == 64 and phsize == 56 and phnum and
            64 <= phoff <= len(data) - phsize * phnum, "bad program header table")
    headers = [struct.unpack_from("<IIQQQQQQ", data, phoff + 56 * i)
               for i in range(phnum)]
    loads = [(offset, addr, size) for kind, _, offset, addr, _, size, mem, _ in headers
             if kind == 1 and size <= mem and offset + size <= len(data)]
    require(len(loads) == sum(header[0] == 1 for header in headers), "bad PT_LOAD")

    def offset_at(address, size):
        matches = [offset + address - start for offset, start, extent in loads
                   if start <= address and address + size <= start + extent]
        require(len(matches) == 1, "address range does not map to one PT_LOAD")
        return matches[0]

    dynamic = [header for header in headers if header[0] == 2]
    require(len(dynamic) == 1, "expected one PT_DYNAMIC")
    _, _, start, address, _, size, mem, _ = dynamic[0]
    require(size == mem and size % 16 == 0 and offset_at(address, size) == start,
            "bad dynamic table")
    entries = list(struct.iter_unpack("<qQ", data[start:start + size]))
    require((0, 0) in entries, "missing DT_NULL")
    end = entries.index((0, 0))
    require(all(entry == (0, 0) for entry in entries[end:]), "data after DT_NULL")
    live = entries[:end]
    tags = {tag: value for tag, value in live if tag != 1}
    require(tags.keys() == DYNAMIC_TAGS and len(tags) == sum(tag != 1 for tag, _ in live),
            "unexpected, duplicate or missing dynamic tag")
    require(tags[11] == 24 and tags[9] == 24 and tags[8] % 24 == 0, "bad entry size")
    strings = offset_at(tags[5], tags[10])
    offset_at(tags[7], tags[8])

    def name_at(index):
        require(index < tags[10], "bad string index")
        end = data.index(0, strings + index, strings + tags[10])
        return data[strings + index:end].decode("ascii")

    needed = [name_at(value) for tag, value in live if tag == 1]
    expected = RETAIN if patched else RETAIN | OPTIONAL
    require(len(needed) == len(expected) and set(needed) == expected,
            f"unexpected, duplicate or missing DT_NEEDED: {needed}")
    buckets, count = struct.unpack_from("<II", data, offset_at(tags[4], 8))
    offset_at(tags[4], 4 * (2 + buckets + count))
    symbols = offset_at(tags[6], 24 * count)
    require(count and data[symbols:symbols + 24] == bytes(24), "bad null symbol")
    imports = {}
    for index in range(1, count):
        offset = symbols + index * 24
        name, info, _, section, _, _ = struct.unpack_from("<IBBHQQ", data, offset)
        if section:
            continue
        name = name_at(name)
        require(name in IMPORTS and name not in imports, f"unexpected import: {name}")
        weak = patched and name.startswith(PREFIXES)
        require(info >> 4 == (2 if weak else 1), f"unexpected binding: {name}")
        imports[name] = offset + 4
    require(imports.keys() == IMPORTS, "missing import")
    keep = [entry for entry in live if entry[0] != 1 or name_at(entry[1]) in RETAIN]
    return start, len(entries), keep, imports


def patch(data):
    start, count, keep, imports = parse_elf(data)
    entries = keep + [(0, 0)] * (count - len(keep))
    data[start:start + count * 16] = b"".join(struct.pack("<qQ", *entry) for entry in entries)
    for name, offset in imports.items():
        if name.startswith(PREFIXES):
            data[offset] = (data[offset] & 15) | 0x20
    require(parse_elf(data, patched=True) == (start, count, keep, imports),
            "patched ELF did not pass verification")


# These build traces occur in the supplied NeLisp artifacts, including
# diagnostic text in the heap. Keep string lengths and layout unchanged.
BUILD_ROOT = re.compile(rb"/home/[^/\s\x00\"]+/\.cache/tmp/[^\s\x00\"]+?/scratchpad/[\w.-]+(?=/)")
BUILD_TRACES = (
    b"/tmp/slot-auth/", b"/tmp/s6-survey-lex/", b"/tmp/preflight/disasm/",
    b"/tmp/eln-gnu-identity-investigation/", b"/tmp/secure-hash/timing-table.txt",
    b"/tmp/make-prelude.el", b"/tmp/sexp-perf/",
)


def redact(data):
    def replacement(value):
        return b"/.nelisp-build" + b"_" * (len(value) - len(b"/.nelisp-build"))

    data = BUILD_ROOT.sub(lambda match: replacement(match[0]), data)
    for trace in BUILD_TRACES:
        data = data.replace(trace, replacement(trace))
    return data


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("source", type=Path)
    parser.add_argument("destination", type=Path)
    args = parser.parse_args()
    try:
        source = args.source
        destination = args.destination
        outputs = (destination, Path(f"{destination}.cold"), Path(f"{destination}.cold.digest"))
        require(not any(path.exists() or path.is_symlink() for path in outputs),
                "output files must be new copies")
        data = bytearray(source.read_bytes())
        patch(data)
        data = redact(data)
        parse_elf(data, patched=True)
        cold = redact(Path(f"{source}.cold").read_bytes())
        digest = Path(f"{source}.cold.digest").read_bytes()
        require(re.fullmatch(rb"[0-9a-f]{64}\n", digest), "bad NeLisp cold digest")
        for path, contents, mode in zip(outputs, (data, cold, digest), (0o755, 0o644, 0o644)):
            with path.open("xb") as stream:
                stream.write(contents)
            path.chmod(mode)
    except (ValueError, OSError, struct.error) as error:
        parser.exit(1, f"bundle-elf: {error}\n")


if __name__ == "__main__":
    main()
