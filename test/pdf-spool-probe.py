"""Linux scratch-lifetime measurement for ordinary PDF object streams.
Usage: python3 test/pdf-spool-probe.py [bin/hb].  At most 128 KiB of
decoded object stream data per run. No external PDFs or stress workloads.
Filesystem free deltas include concurrent writers and are informational;
per-process mapping counts/bytes and release are hard assertions.
"""
import json, os, pathlib, re, select, subprocess, sys, tempfile, zlib
HB = str(pathlib.Path(sys.argv[1] if len(sys.argv) > 1 else "bin/hb").resolve())
BODY = 8192
def document(n, compressed):
    # Independent PDF writer, not an encoder round-trip from the reader.
    source = bytearray(b"%PDF-1.5\n")
    offsets = {}
    def obj(i, data):
        offsets[i] = len(source)
        source.extend(f"{i} 0 obj\n".encode() + data + b"\nendobj\n")
    obj(1, b"<< /Type /Catalog /Pages 2 0 R >>")
    obj(2, b"<< /Type /Pages /Count 1 /Kids [3 0 R] >>")
    obj(3, b"<< /Type /Page /Parent 2 0 R /MediaBox [0 0 100 100] /Resources << >> >>")
    for k in range(n):
        i, stream = k+4, k+n+4
        header = f"{i} 0 ".encode()
        prefix = f"<< /Marker {i} /Note (".encode()
        suffix = b") >>"
        plain = header + prefix + b"x"*(BODY-len(header)-len(prefix)-len(suffix)) + suffix
        data = zlib.compress(plain) if compressed else plain
        dictionary = f"<< /Type /ObjStm /N 1 /First {len(header)} /Length {len(data)}".encode()
        if compressed:
            dictionary += b" /Filter /FlateDecode"
        obj(stream, dictionary + b" >>\nstream\n" + data + b"\nendstream")
    xref = 4+2*n
    offsets[xref] = len(source)
    rows = bytearray()
    for i in range(xref+1):
        if i == 0:
            kind, offset, third = 0, 0, 65535
        elif 4 <= i < 4+n:
            kind, offset, third = 2, i+n, 0
        else:
            kind, offset, third = 1, offsets[i], 0
        rows += bytes([kind]) + offset.to_bytes(4,"big") + third.to_bytes(2,"big")
    obj(xref, f"<< /Type /XRef /Size {xref+1} /Root 1 0 R /Info 4 0 R /W [1 4 2] /Length {len(rows)} >>\nstream\n".encode()+rows+b"\nendstream")
    source.extend(f"startxref\n{offsets[xref]}\n%%EOF\n".encode())
    return source
PROGRAM = r'''
require src/lib/pdf.f
require src/lib/fs.f
require src/lib/fd.f
require src/lib/span.f
require src/lib/arena.f
require src/lib/vector.f
require src/lib/allocator.f
require src/lib/cursor.f
package PDF-LIFETIME-PROBE
1 SPAN-BUFFER: ACK
: STEP ( str -- )
   1 >FD swap FD:WRITE-FULL 1 >FD S\" \n" FD:WRITE-FULL
   0 >FD ACK FD:READ-EXACT drop ;
: MARKER ( ^PDF:index ^CURSOR:cursor n -- )
   {: ix:^ c:^ number:n :}
   ix number 0 PDF-REFERENCE:MAKE c PDF:OBJECT
   c PDF:TOKEN drop s" <<" STR:= 0= if PDF:E-SYNTAX throw then
   c PDF:TOKEN drop s" /Marker" STR:= 0= if PDF:E-SYNTAX throw then
   c PDF:TOKEN drop PDF:UNSIGNED number <> if PDF:E-REFERENCE throw then ;
: RUN ( -- )
   ARENA:NEW {: a:^ :}
   a ARENA:ALLOCATOR 0 [type] u8 VEC:NEW {: v:^ :}
   s" SOURCE" v FS:READ-FILE+ 0= if PDF:E-SYNTAX throw then
   v VEC:BYTES a PDF:INDEX {: ix:^ :}
   a ARENA:ALLOCATOR [type] CURSOR:cursor ALLOC:NEW {: c:^ :}
   s" BEFORE" STEP
   16 0 ?do ix c 4 MARKER loop s" REPEAT" STEP
   COUNT 0 ?do ix c 4 i + MARKER loop s" DISTINCT" STEP
   a ARENA:RELEASE s" RELEASED" STEP ;
RUN
;package
'''
def mapped(pid, directory):
    # Only this probe's anonymous scratch mappings. smaps reports the resident
    # file-backed pages separately from anonymous/private dirty pages.
    count = size = rss = anon = dirty = 0
    selected = False
    for line in pathlib.Path(f"/proc/{pid}/smaps").read_text().splitlines():
        if re.match(r"^[0-9a-f]+-[0-9a-f]+ ", line):
            selected = f"{directory}/" in line and "(deleted)" in line
            if selected:
                a,b = line.split()[0].split("-")
                count += 1; size += int(b,16)-int(a,16)
        elif selected:
            if line.startswith("Rss:"): rss += int(line.split()[1])*1024
            elif line.startswith("Anonymous:"): anon += int(line.split()[1])*1024
            elif line.startswith("Private_Dirty:"): dirty += int(line.split()[1])*1024
    return count,size,rss,anon,dirty
def free_bytes(directory):
    v=os.statvfs(directory)
    return v.f_bfree*v.f_frsize
def probe(n, compressed):
    with tempfile.TemporaryDirectory(prefix="habu-pdf-spool-probe-") as d:
        p=pathlib.Path(d); scratch=p/"scratch";scratch.mkdir()
        source=p/"source.pdf";source.write_bytes(document(n,compressed))
        code=p/"probe.f";code.write_text(PROGRAM.replace("SOURCE",str(source)).replace("COUNT",str(n)))
        env=os.environ.copy();env["TMPDIR"]=str(scratch)
        proc=subprocess.Popen([HB,"--load",str(code)],stdin=subprocess.PIPE,stdout=subprocess.PIPE,stderr=subprocess.PIPE,env=env)
        states={}
        try:
            for phase in ("BEFORE","REPEAT","DISTINCT","RELEASED"):
                ready,_,_=select.select([proc.stdout],[],[],10)
                assert ready, f"timeout waiting for {phase}"
                line=proc.stdout.readline().decode().strip()
                assert line==phase,(phase,line,proc.poll())
                states[phase]=(*mapped(proc.pid,scratch),free_bytes(scratch))
                proc.stdin.write(b"x");proc.stdin.flush()
            assert proc.wait(timeout=10)==0,proc.stderr.read().decode()
            count1=1 if compressed else 0;countn=n if compressed else 0
            assert states["BEFORE"][:2]==(0,0)
            assert states["REPEAT"][:2]==(count1,count1*BODY)
            assert states["DISTINCT"][:2]==(countn,countn*BODY)
            assert states["RELEASED"][:2]==(0,0)
            assert all(v[3]==0 for v in states.values()), "scratch must be file-backed, not anonymous"
            base=states["BEFORE"][5]
            print(json.dumps({"streams":n,"flate":compressed,"states":{k:{"maps":v[0],"mapped_bytes":v[1],"rss_bytes":v[2],"anonymous_bytes":v[3],"private_dirty_bytes":v[4],"fs_free_delta_bytes":v[5]-base} for k,v in states.items()}}))
        finally:
            if proc.poll() is None:
                proc.kill();proc.wait()
for n in (1,4,16):
    probe(n, True)
probe(16, False)
