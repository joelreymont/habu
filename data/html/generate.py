#!/usr/bin/env python3
"""Build the HTML named character reference trie from Python's HTML5 table.
Python html.entities.html5 is derived from https://html.spec.whatwg.org/entities.json
and includes the legacy spellings without a semicolon. The binary encoding is
little-endian: node count, edge count, nodes (first/count and offset/length),
packed sorted edges (ASCII byte high, destination low 24), UTF-8 values.
"""
from html.entities import html5
from pathlib import Path
from struct import pack

children = [{}]
values = [b'']
for name, text in sorted(html5.items()):
    n = 0
    for b in name.encode('ascii'):
        if b not in children[n]:
            children[n][b] = len(children)
            children.append({})
            values.append(b'')
        n = children[n][b]
    values[n] = text.encode('utf-8')
blob = bytearray()
value_offsets = {}
records = bytearray()
edges = bytearray()
for kids, value in zip(children, values):
    if value not in value_offsets:
        value_offsets[value] = len(blob)
        blob.extend(value)
    assert len(kids) < 256 and len(value) < 256
    first = len(edges) // 4
    offset = value_offsets[value]
    assert first < 1<<24 and offset < 1<<24
    records += pack('<II', first | len(kids)<<24, offset | len(value)<<24)
    for key, dst in sorted(kids.items()):
        assert dst < 1<<24
        edges += pack('<I', key<<24 | dst)
OUT = Path(__file__).parents[2] / 'src/lib/html'
path = OUT / 'entities.bin'
path.write_bytes(pack('<II', len(children),len(edges)//4)+records+edges+blob)
print(f'{len(html5)} references, {len(children)} nodes, {path.stat().st_size} bytes')

# Compact compatibility data for libxml2 2.15.4's legacy HTML tree repair.
# Runtime lookup confirms the spelling even if an unknown element hashes to a
# recognised tag. The matrix is indexed by tag IDs (tag 0 is unknown).
import json

def name_hash(name):
    n = 2166136261
    for b in name.encode('ascii'):
        n = ((n ^ b) * 16777619) & 0xFFFFFFFF
    return n

compat = json.loads(Path(__file__).with_name('recovery.json').read_text())
names = sorted(compat['tags'], key=name_hash)
hashes = [name_hash(n) for n in names]
assert len(set(hashes)) == len(names)
ids = {tag: i+1 for i,tag in enumerate(names)}
count = len(names)+1
rank = [100,150,160,170,180,190,200,220]
name_bytes = bytearray()
entries = bytearray(12) # ID 0 reserved
for tag in names:
    info = compat['tags'][tag]
    key = tag.encode('ascii')
    entries += pack('<IHBBBBH', name_hash(tag),len(name_bytes),len(key),rank.index(info.get('priority',100)),int(bool(info['void'])),0,0)
    name_bytes += key
matrix = bytearray(count*count)
for old,new in compat['start_close']:
    matrix[ids[old]*count+ids[new]] = 1
path.with_name('recovery.bin').write_bytes(pack('<I',count)+entries+matrix+name_bytes)
print(f'{count-1} known tags, {len(compat["start_close"])} automatic closing pairs')
