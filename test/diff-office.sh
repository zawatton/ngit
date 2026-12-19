#!/bin/sh
# diff.<driver>.ngitTextconv = office: Word, Excel, PowerPoint and OpenDocument
# files as text, read inside ngit.  Git has no counterpart, so the expected text
# is written out here.  Python builds the documents.
set -u
: "${TMPDIR:?set TMPDIR to a writable directory outside any repository}"
root=$(cd "$(dirname "$0")/.." && pwd)
ulimit -v 8388608 || exit 1
sh "$root/tools/build-elc.sh" >/dev/null || exit 1
ngit=${NGIT:-$root/bin/ngit}
out=$(mktemp -d "$TMPDIR/diff-office.XXXXXX") || exit 2
trap 'rm -rf "$out"' 0
export GIT_CONFIG_NOSYSTEM=1 GIT_CONFIG_GLOBAL="$out/config" LC_ALL=C
export GIT_AUTHOR_DATE='1700000000 +0000' GIT_COMMITTER_DATE='1700000000 +0000'
printf '[user]\n\tname = t\n\temail = t@example.com\n' > "$out/config"
pass=0 fail=0
check() { # NAME: compare out/want with out/got
  if cmp -s "$out/want" "$out/got"; then pass=$((pass + 1))
  else fail=$((fail + 1)); echo "FAIL $1"; diff "$out/want" "$out/got"; fi
}

cat > "$out/make.py" <<'P'
import sys, zipfile
to, v = sys.argv[1], int(sys.argv[2])
W = 'xmlns:w="http://schemas.openxmlformats.org/wordprocessingml/2006/main"'
def pack(name, parts, method=zipfile.ZIP_DEFLATED):
    with zipfile.ZipFile(f'{to}/{name}', 'w', method) as z:
        for part, data in parts:
            info = zipfile.ZipInfo(part, (2024, 1, v, 0, 0, 0))
            info.compress_type = method
            z.writestr(info, data)
def p(text): return f'<w:p><w:r><w:t xml:space="preserve">{text}</w:t></w:r></w:p>'
cell = lambda text: f'<w:tc>{p(text)}</w:tc>'
doc = (f'<?xml version="1.0" encoding="UTF-8"?><!-- a > b --><w:document {W}><w:body>'
  + p('見出し &amp; &lt;title&gt; &#x3042;&#12356;')
  + '<w:p><w:pPr><w:tabs><w:tab w:val="left"/></w:tabs></w:pPr><w:r><w:t>a</w:t><w:tab/><w:t>b</w:t><w:br/><w:t>c</w:t></w:r></w:p>'
  + p('old price' if v == 1 else 'new price')
  + '<w:p><w:r><w:t>kept</w:t></w:r><w:del><w:r><w:delText>gone</w:delText></w:r></w:del></w:p>'
  + '<w:tbl><w:tr>' + cell('k1') + cell('v%d' % v) + '</w:tr><w:tr>' + cell('k2') + f'<w:tc>{p("x")}{p("y")}</w:tc></w:tr></w:tbl>'
  + '<w:p/></w:body></w:document>')
parts = [('word/document.xml', doc), ('word/header1.xml', f'<w:hdr {W}>{p("Header")}</w:hdr>'),
         ('word/footer1.xml', f'<w:ftr {W}><w:p/></w:ftr>'), ('word/media/image1.png', b'\x89PNG' + bytes([v]))]
pack('a.docx', parts); pack('stored.docx', parts, zipfile.ZIP_STORED)
if v == 2:  # repacked, same content
    pack('same.docx', [('docProps/app.xml', '<a/>')] + [x for x in parts0])
else:
    pack('same.docx', parts)
R = 'xmlns:r="http://schemas.openxmlformats.org/officeDocument/2006/relationships"'
rel = lambda *x: '<Relationships>' + ''.join(f'<Relationship Id="{i}" Type="t" Target="{t}"/>' for i, t in x) + '</Relationships>'
pack('b.xlsx', [
  ('xl/workbook.xml', f'<workbook {R}><sheets><sheet name="売上" sheetId="1" r:id="rId1"/><sheet name="H" sheetId="2" state="hidden" r:id="rId2"/></sheets><definedNames><definedName name="Rate">H!$A$1</definedName></definedNames></workbook>'),
  ('xl/_rels/workbook.xml.rels', rel(('rId2', '/xl/worksheets/sheet2.xml'), ('rId1', 'worksheets/sheet1.xml'))),
  ('xl/sharedStrings.xml', '<sst><si><t>品名</t><rPh sb="0" eb="2"><t>ヒンメイ</t></rPh></si><si><r><t>two </t></r><r><t>runs</t></r></si><si><t>line1\nline2</t></si></sst>'),
  ('xl/worksheets/sheet1.xml', f'<worksheet><sheetData><row r="1"><c r="A1" t="s"><v>0</v></c><c r="B1" t="s"><v>1</v></c><c r="C1" s="3"/><c r="D1" t="s" /><c r="E1" t="b"><v/></c></row><row r="2"><c r="A2" t="s"><v>2</v></c><c r="B2"><v>{v * 10}</v></c><c r="C2"><f>B2*Rate</f><v>{v * 11}</v></c><c r="D2" t="b"><v>1</v></c><c r="E2" t="inlineStr"><is><t>in</t></is></c><c r="F2"><f t="shared" si="0"/><v>7</v></c></row></sheetData></worksheet>'),
  ('xl/worksheets/sheet2.xml', '<worksheet><sheetData><row r="1"><c r="A1"><v>1.1</v></c></row></sheetData></worksheet>')])
A = lambda *t: '<p:sld>' + ''.join(f'<a:p><a:r><a:t>{x}</a:t></a:r></a:p>' for x in t) + '</p:sld>'
pack('c.pptx', [
  ('ppt/presentation.xml', f'<p:presentation {R}><p:sldIdLst><p:sldId id="256" r:id="rId2"/><p:sldId id="257" r:id="rId1"/></p:sldIdLst></p:presentation>'),
  ('ppt/_rels/presentation.xml.rels', rel(('rId1', 'slides/slide1.xml'), ('rId2', 'slides/slide2.xml'))),
  ('ppt/slides/slide1.xml', A('last')), ('ppt/slides/slide2.xml', A('first', f'v{v}')),
  ('ppt/slides/_rels/slide2.xml.rels', rel(('rId1', '../notesSlides/notesSlide1.xml'))),
  ('ppt/notesSlides/notesSlide1.xml', A('say this'))])
pack('d.ods', [('mimetype', 'application/vnd.oasis.opendocument.spreadsheet'), ('content.xml',
  '<office:document-content><table:table table:name="S1"><table:table-row><table:table-cell><text:p>a</text:p></table:table-cell>'
  f'<table:table-cell table:number-columns-repeated="2"><text:p>{v}</text:p></table:table-cell><table:table-cell table:number-columns-repeated="16000"/></table:table-row>'
  '<table:table-row table:number-rows-repeated="1000000"><table:table-cell table:number-columns-repeated="16384"/></table:table-row></table:table></office:document-content>')])
pack('e.odt', [('content.xml', f'<office:document-content><text:tracked-changes><text:p>gone</text:p></text:tracked-changes><text:h>T</text:h><text:p>a<text:s text:c="3"/>b <text:span>v{v}</text:span><text:line-break/>c</text:p></office:document-content>')])
open(f'{to}/broken.docx', 'wb').write(b'PK\3\4' + bytes([v]) * 50)
open(f'{to}/empty.docx', 'wb').write(b'' if v == 1 else open(f'{to}/a.docx', 'rb').read())
raw = open(f'{to}/a.docx', 'rb').read()
open(f'{to}/cut.docx', 'wb').write(raw[:200])
at = raw.index(b'word/document.xml') + 60
open(f'{to}/crc.docx', 'wb').write(raw[:at] + bytes([raw[at] ^ 255]) + raw[at + 1:])
pack('other.docx', [('readme.txt', f'v{v}')])
P
# same.docx keeps its text in a differently packed archive.
sed -i 's/for x in parts0\]/for x in first]/; s/^parts = /first = None\nparts = /' "$out/make.py"
sed -i "s/^if v == 2:/first = [(n, d.replace('new price', 'old price').replace('>v2<', '>v1<') if isinstance(d, str) else b'\\\\x89PNG\\\\x01') for n, d in parts]\nif v == 2:/" "$out/make.py"

mkdir "$out/r" && cd "$out/r" && git init -q -b main . || exit 2
printf '%s\n' '*.docx diff=office' '*.xlsx diff=office' '*.pptx diff=office' '*.od? diff=office' > .gitattributes
python3 "$out/make.py" . 1 && git add . && git commit -qm one || exit 2
python3 "$out/make.py" . 2 && git add . && git commit -qm two || exit 2
git config diff.office.ngitTextconv office
# The conversion of ngit must win, and no program may start.
git config diff.office.textconv "echo ran >> '$out/ran'; cat"

body() { "$ngit" "$@" 2>&1 | sed '/^index /d'; }
whole() { "$ngit" show --textconv "HEAD:$1" > "$out/got" 2>&1; }

whole a.docx; cat > "$out/want" <<'X'
見出し & <title> あい
a	b
c
new price
kept
| k1 | v2 |
| k2 | x y |

== header1
Header
== Media
X
python3 -c "import zlib; print('word/media/image1.png\t5 bytes\tcrc32 %08x' % zlib.crc32(b'\x89PNG\x02'))" >> "$out/want"
check 'docx text'
cp "$out/want" "$out/docx"; whole stored.docx; cp "$out/docx" "$out/want"; check 'stored docx'

whole b.xlsx; printf '%s\n' '== Sheet 売上' 'A1	品名' 'B1	two runs' 'A2	line1\nline2' 'B2	20' 'C2	=B2*Rate	22' \
  'D2	TRUE' 'E2	in' 'F2	=[shared 0]	7' '== Sheet H (hidden)' 'A1	1.1' '== Names' 'Rate	=H!$A$1' > "$out/want"
check 'xlsx text'
whole c.pptx; printf '%s\n' '== Slide 1' first v2 '== Notes 1' 'say this' '== Slide 2' last > "$out/want"; check 'pptx text'
whole d.ods; printf '%s\n' '== Table S1' '| a | 2 | 2 |' > "$out/want"; check 'ods text'
whole e.odt; printf '%s\n' T 'a   b v2' c > "$out/want"; check 'odt text'
whole empty.docx; cp "$out/docx" "$out/want"; check 'docx after empty'

body diff HEAD~1 HEAD -- a.docx > "$out/got"; cat > "$out/want" <<'X'
diff --git a/a.docx b/a.docx
--- a/a.docx
+++ b/a.docx
@@ -1,12 +1,12 @@
 見出し & <title> あい
 a	b
 c
-old price
+new price
 kept
-| k1 | v1 |
+| k1 | v2 |
 | k2 | x y |
 
 == header1
 Header
 == Media
X
python3 -c "
import zlib
for s, v in ('-', 1), ('+', 2): print('%sword/media/image1.png\t5 bytes\tcrc32 %08x' % (s, zlib.crc32(b'\x89PNG' + bytes([v]))))" >> "$out/want"
check 'docx diff'
body show --format= HEAD -- c.pptx > "$out/got"; cat > "$out/want" <<'X'
diff --git a/c.pptx b/c.pptx
--- a/c.pptx
+++ b/c.pptx
@@ -1,6 +1,6 @@
 == Slide 1
 first
-v1
+v2
 == Notes 1
 say this
 == Slide 2
X
check 'pptx in show'

# Repacked without a change of text: nothing to show.
: > "$out/want"; body diff HEAD~1 HEAD -- same.docx > "$out/got"; check 'repacked docx'
"$ngit" diff --quiet HEAD~1 HEAD -- same.docx; echo "rc $?" > "$out/got"; echo 'rc 0' > "$out/want"; check 'repacked docx --quiet'

# Unreadable files still show that they differ.
for f in broken.docx cut.docx crc.docx other.docx; do
  whole $f
  python3 - "$f" > "$out/want" <<'P'
import hashlib, sys
d = open(sys.argv[1], 'rb').read()
why = {'broken.docx': 'not a ZIP archive', 'cut.docx': 'not a ZIP archive',
       'crc.docx': 'damaged ZIP entry', 'other.docx': 'unknown kind of ZIP archive'}[sys.argv[1]]
print(f'[not a readable Office document: {why}; {len(d)} bytes, SHA-1 {hashlib.sha1(d).hexdigest()}]')
P
  check "unreadable $f"
done
body diff HEAD~1 HEAD -- broken.docx | grep -c '^[-+]\[not a readable' > "$out/got"; echo 2 > "$out/want"; check 'broken docx diff'

# Elsewhere: the work tree, searches, blame, history.
cp a.docx keep && git show HEAD~1:a.docx > a.docx
body diff | grep '^[-+][no]' > "$out/got"; printf '%s\n' '-new price' '+old price' > "$out/want"; check 'work tree'
"$ngit" diff -S'old price' --name-only > "$out/got"; echo a.docx > "$out/want"; check 'diff -S'
mv keep a.docx
"$ngit" log -S'new price' --format=%s -- a.docx > "$out/got"; echo two > "$out/want"; check 'log -S'
"$ngit" blame -s a.docx 2>&1 | grep -c 'price' > "$out/got"; echo 1 > "$out/want"; check 'blame'
"$ngit" grep --textconv 'new price' > "$out/got"; printf '%s:new price\n' a.docx crc.docx empty.docx stored.docx | grep -v crc > "$out/want"; check 'grep --textconv'
"$ngit" diff --stat HEAD~1 HEAD -- a.docx | grep -c Bin > "$out/got"; echo 1 > "$out/want"; check '--stat stays binary'

# Off by request, without the setting, and in patches to apply.
for o in --no-textconv; do
  git diff --no-textconv HEAD~1 HEAD -- a.docx > "$out/want"; "$ngit" diff $o HEAD~1 HEAD -- a.docx > "$out/got"; check "diff $o"
done
git format-patch --stdout -1 HEAD -- a.docx | sed '/^2\.[0-9.]*$/d' > "$out/want"
"$ngit" format-patch --stdout -1 HEAD -- a.docx | sed '/^2\.[0-9.]*$/d' > "$out/got"; check 'format-patch'
if [ -e "$out/ran" ]; then fail=$((fail + 1)); echo 'FAIL a program ran'; else pass=$((pass + 1)); fi
"$ngit" -c diff.office.ngitTextconv= diff HEAD~1 HEAD -- a.docx > /dev/null 2>&1
if [ -e "$out/ran" ]; then pass=$((pass + 1)); else fail=$((fail + 1)); echo 'FAIL an empty value gives way to textconv'; fi
git config --unset diff.office.textconv; git config --unset diff.office.ngitTextconv
git diff HEAD~1 HEAD > "$out/want"; "$ngit" diff HEAD~1 HEAD > "$out/got"; check 'without the setting'
"$ngit" -c diff.office.ngitTextconv=word diff HEAD~1 HEAD > "$out/got" 2>&1; echo "rc $?" >> "$out/got"
printf '%s\n' "fatal: unknown value 'word' for 'diff.office.ngittextconv'; ngit has the conversion 'office'" 'rc 128' > "$out/want"; check 'unknown value'

echo "$pass passed, $fail failed"
[ "$fail" = 0 ]
