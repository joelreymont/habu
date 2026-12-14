"""Extract the real compiler's named bodies and table slots for the test."""
from pathlib import Path
import sys

source = Path(sys.argv[1]).read_bytes()
pos = 8
names, slots, bodies = {}, {}, []
imports = 0

def uleb():
    global pos
    result = 0
    for shift in range(0, 35, 7):
        byte = source[pos]
        pos += 1
        result |= (byte & 127) << shift
        if not byte & 128:
            return result
    raise ValueError("bad compiler fixture LEB")

def string():
    global pos
    size = uleb()
    text = source[pos:pos + size].decode("utf-8")
    pos += size
    return text

while pos < len(source):
    kind = source[pos]
    pos += 1
    size = uleb()
    end = pos + size
    if kind == 0 and string() == "name":
        while pos < end:
            form = source[pos]
            pos += 1
            size = uleb()
            next_subsection = pos + size
            if form == 1:
                for _ in range(uleb()):
                    fn = uleb()
                    names[fn] = string()
            pos = next_subsection
    elif kind == 2:
        imports = uleb()
        for _ in range(imports):
            assert string() == "habu.engine" and string() == "dispatch"
            assert source[pos] == 0
            pos += 1
            uleb()
    elif kind == 9:
        assert uleb() == 1 and uleb() == 0 and source[pos] == 0x41
        pos += 1
        start = uleb()
        assert start == 1 and source[pos] == 0x0B
        pos += 1
        for i in range(uleb()):
            slots[uleb()] = start + i
    elif kind == 10:
        for _ in range(uleb()):
            size = uleb()
            bodies.append(source[pos:pos + size])
            pos += size
    pos = end

selected = {"RISE", "TWOFOLD", "TWOFOLD-NEXT", "BRANCHED"}
seen = {}
for fn, name in names.items():
    if name not in selected:
        continue
    seen[name] = seen.get(name, 0) + 1
    tag = name.lower().replace("-", "_") + str(seen[name])
    print(f"static const unsigned char {tag}[] = {{{','.join(map(str, bodies[fn - imports]))}}};")
    print(f"static const unsigned int {tag}_slot = {slots[fn]};")
assert seen == {"RISE": 2, "TWOFOLD": 1, "TWOFOLD-NEXT": 1, "BRANCHED": 1}, seen
