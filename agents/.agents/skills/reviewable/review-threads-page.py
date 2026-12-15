#!/usr/bin/env python3
"""Render open PR review threads as one decision page (light mode, responsive).

usage: review-threads-page.py spec.json out.html

List-and-detail layout. Left: one line per thread, grouped by PR, with pills and the
pick. Right: the selected thread in full: the reviewer's text and replies, a link to
the thread, a "what I found" box, the current code, one radio choice per option (fix,
alternative, leave it and reply, skip) and a note box. Picking moves to the next
undecided thread in the filtered list; j/k also move.
Pills: verdict, trivial / not trivial, test / not test. Filters (segmented controls):
status, change (code fix vs reply only, from the recommended option), trivial, test,
verdict, author (human vs bot) and PR. Stat tiles and a progress bar sit on top.
Top bar: Send to agent (dashy://send), Copy picks, "Pick recommended for the rest",
Clear. Picks live in localStorage. Optional thread field "bot": true|false overrides
the author guess (bot = login ends with [bot] or is coderabbitai/claude/github-actions).

spec.json:
{
  "title": "...", "intro": "one or two sentences",
  "repo_url": "https://github.com/<owner>/<repo>",
  "repo_root": "/abs/path/to/checkout (for the code snippets; optional)",
  "agent": "dashy agent id (optional; without it only Copy is offered)",
  "storage_key": "unique-per-page",
  "threads": [{
    "no": 101, "pr": 8219, "branch": "optional", "path": "a/b.go", "line": 82,
    "title": "short topic", "verdict": "valid|partly valid|already fixed|wrong",
    "trivial": false, "test": null,          # test defaults to path ending in _test.go
    "target_pr": 8219, "thread_url": "https://github.com/.../pull/8219#discussion_r1",
    "comments": [{"author": "tford-veeam", "body": "..."}],   # first, then replies
    "found": "what the code check showed, with file:line", "ripple": "none or short",
    "options": [
      {"kind": "fix", "title": "...", "desc": "html allowed", "mockup": "plain text",
       "size": "small|medium|large", "recommended": true, "meta": "test to add"},
      {"kind": "reply", "title": "Leave it, reply", "desc": "why", "reply_text": "exact reply"}
    ]}]
}
"""
import html
import json
import os
import re
import sys

spec = json.load(open(sys.argv[1]))
out = sys.argv[2]
e = html.escape
repo_url = spec["repo_url"].rstrip("/")
root = spec.get("repo_root", "")
threads = sorted(spec["threads"], key=lambda t: (t["pr"], t["no"]))
LET = "ABCDEFG"


def clean(body):
    b = re.sub(r"<!--.*?-->", "", body, flags=re.S)
    b = re.sub(r"<picture>.*?</picture>", "", b, flags=re.S)
    b = re.sub(r"<details>.*?</details>", "", b, flags=re.S)
    b = re.sub(r"</?(summary|sub|sup|p|br|b|i|strong)[^>]*>", "", b)
    return re.sub(r"\n{3,}", "\n\n", b).strip()


def md(s):
    s = e(s)
    s = re.sub(r"```(.*?)```", lambda m: "<pre>" + m.group(1).strip("\n") + "</pre>", s, flags=re.S)
    s = re.sub(r"`([^`\n]+)`", r"<code>\1</code>", s)
    s = re.sub(r"\*\*([^*\n]+)\*\*", r"<b>\1</b>", s)
    return s.replace("\n\n", "<br><br>").replace("\n", "<br>")


def short(c, n=700):
    return c if len(c) <= n else c[:n].rsplit(" ", 1)[0] + " …"


def snippet(path, line):
    p = os.path.join(root, path)
    if not root or not os.path.exists(p) or not line:
        return ""
    lines = open(p, errors="replace").read().split("\n")
    a, b = max(1, line - 6), min(len(lines), line + 6)
    return "\n".join(("▶" if i == line else " ") + f"{i:5d}  " + lines[i - 1] for i in range(a, b + 1))


BOTS = {"coderabbitai", "claude", "github-actions", "copilot"}
def is_bot(t):
    if "bot" in t:
        return bool(t["bot"])
    a = t["comments"][0]["author"].lower()
    return a in BOTS or a.endswith("[bot]")

prs = sorted({t["pr"] for t in threads})
meta, lis, dets = {}, [], []
for p in prs:
    br = next((t.get("branch", "") for t in threads if t["pr"] == p), "")
    lis.append(f'<div class="ph" data-pr="{p}">#{p} <span class="muted">{e(br.replace("meain/", ""))}</span></div>')
    for t in [x for x in threads if x["pr"] == p]:
        no = t["no"]
        cs = t["comments"]
        vclass = {"valid": "ok", "partly valid": "warn"}.get(t["verdict"], "bad")
        is_test = t.get("test")
        if is_test is None:
            is_test = t["path"].endswith("_test.go")
        triv = bool(t.get("trivial"))
        rec = next((o for o in t["options"] if o.get("recommended")), t["options"][0])
        meta[no] = {"title": t["title"], "pr": p, "triv": triv, "tst": bool(is_test), "verdict": t["verdict"],
                    "bot": is_bot(t), "change": rec["kind"],
                    "opts": {LET[i]: {"title": o["title"], "kind": o["kind"], "rec": bool(o.get("recommended"))}
                             for i, o in enumerate(t["options"])}}
        pills = f'<span class="chip {vclass}">{e(t["verdict"])}</span>'
        pills += ('<span class="chip triv">trivial</span>' if triv else '<span class="chip off">not trivial</span>')
        pills += ('<span class="chip tst">test</span>' if is_test else '<span class="chip off">not test</span>')
        pills += ('<span class="chip off">bot</span>' if meta[no]["bot"] else '<span class="chip off">human</span>')
        mini = (f'<span class="chip {vclass}">{"✓" if vclass == "ok" else "~" if vclass == "warn" else "✗"}</span>'
                + ('<span class="chip triv">T</span>' if triv else "") + ('<span class="chip tst">test</span>' if is_test else ""))
        lis.append(f'<div class="li" data-no="{no}"><span class="no">{no}</span><span class="lt">{e(t["title"])}</span>'
                   f'{mini}<span class="pk"></span></div>')
        target = t.get("target_pr", p)
        h = [f'<section class="detail" data-no="{no}" hidden>',
             f'<div class="thead"><span class="no">{no}</span><h3>{e(t["title"])}</h3></div><div class="pills">{pills}</div>',
             f'<div class="where"><code>{e(t["path"])}:{t["line"]}</code> · by <b>{e(cs[0]["author"])}</b>'
             + (f' · <a href="{e(t["thread_url"])}">open thread on GitHub</a>' if t.get("thread_url") else "")
             + f' · PR <a href="{repo_url}/pull/{p}">#{p}</a>' + (f' · fix lands in <a href="{repo_url}/pull/{target}">#{target}</a>' if target != p else "") + '</div>']
        for i, c in enumerate(cs):
            txt = clean(c["body"])
            lab = ("Reply from " if i else "Comment from ") + c["author"]
            full = (f'<details><summary>full text</summary><div class="cb">{md(txt)}</div></details>'
                    if len(txt) > 700 else "")
            h.append(f'<div class="cm{" reply" if i else ""}"><div class="cl">{e(lab)}</div>'
                     f'<div class="cb">{md(short(txt))}</div>{full}</div>')
        ripple = t.get("ripple", "")
        h.append(f'<div class="check"><b>What I found:</b> {e(t["found"])}'
                 + (f' <b>Ripple:</b> {e(ripple)}' if ripple and ripple.lower() != "none" else "") + "</div>")
        sn = snippet(t["path"], t["line"])
        if sn:
            h.append(f'<details class="code"><summary>current code around line {t["line"]}</summary><pre>{e(sn)}</pre></details>')
        h.append('<div class="opts">')
        for i, o in enumerate(t["options"]):
            L = LET[i]
            tags = (f'<span class="tag">{e(o.get("size", "small"))}</span>' if o["kind"] == "fix"
                    else '<span class="tag">no code change</span>')
            if o.get("recommended"):
                tags += '<span class="tag recd">recommended</span>'
            inner = f'<div class="ot"><b>{L}.</b> {e(o["title"])} {tags}</div>'
            if o["kind"] == "fix":
                inner += f'<div class="od">{o["desc"]}</div>'
                if o.get("mockup"):
                    inner += f'<pre>{e(o["mockup"])}</pre>'
                if o.get("meta"):
                    inner += f'<div class="muted">{e(o["meta"])}</div>'
            else:
                inner += f'<div class="od">{e(o["desc"])}</div><div class="rq">Reply: {e(o["reply_text"])}</div>'
            h.append(f'<label class="opt{" rec" if o.get("recommended") else ""}">'
                     f'<input type="radio" name="t{no}" value="{L}"><div>{inner}</div></label>')
        h.append(f'<label class="opt"><input type="radio" name="t{no}" value="skip"><div><div class="ot"><b>Skip</b> '
                 '<span class="tag">leave open</span></div><div class="od">Do nothing now; the thread stays open.</div></div></label>')
        h.append("</div>")
        h.append(f'<textarea name="n{no}" placeholder="Note for me on this thread (optional)"></textarea></section>')
        dets.append("\n".join(h))

FILTERS = [
    ("status", "Status", [("all", "all"), ("pending", "pending"), ("decided", "decided")]),
    ("change", "Change", [("all", "all"), ("fix", "code fix"), ("reply", "reply only")]),
    ("triv", "Trivial", [("all", "all"), ("yes", "trivial"), ("no", "not trivial")]),
    ("tst", "Test", [("all", "all"), ("yes", "test"), ("no", "not test")]),
    ("verdict", "Verdict", [("all", "all"), ("valid", "valid"), ("partly valid", "partly"), ("other", "other")]),
    ("bot", "Author", [("all", "all"), ("human", "human"), ("bot", "bot")]),
]
fhtml = "".join(
    f'<div class="seg"><span class="sl">{lab}</span>' + "".join(
        f'<button data-f="{k}" data-v="{v}"{" class=on" if v == "all" else ""}>{t}</button>' for v, t in vals) + "</div>"
    for k, lab, vals in FILTERS)
fhtml += '<div class="seg"><span class="sl">PR</span><button data-f="pr" data-v="all" class=on>all</button>' + "".join(
    f'<button data-f="pr" data-v="{p}">#{p}</button>' for p in prs) + "</div>"

CSS = """
*{box-sizing:border-box}body{margin:0;font:16px/1.5 system-ui,-apple-system,Segoe UI,sans-serif;color:#1a1d21;background:#f6f7f9}
a{color:#0b5bd3}code,pre{font-family:ui-monospace,Menlo,monospace;font-size:13px}pre{white-space:pre-wrap;word-break:break-word;background:#f1f3f5;border:1px solid #e1e4e8;border-radius:6px;padding:8px 10px;margin:8px 0 0}
.muted{color:#6a737d;font-size:14px}.wrap{max-width:1280px;margin:0 auto;padding:0 16px 32px}
.top{background:#fff;border-bottom:1px solid #d8dce1;position:sticky;top:0;z-index:5}.top .in{max-width:1280px;margin:0 auto;padding:8px 16px}
.row1{display:flex;flex-wrap:wrap;gap:8px;align-items:center}.row1 h1{margin:0;font-size:19px;flex:1;min-width:200px}
button{font:inherit;font-size:14px;padding:4px 10px;border:1px solid #c5cbd3;border-radius:6px;background:#fff;cursor:pointer}button.p{background:#0b5bd3;border-color:#0b5bd3;color:#fff}
.stats{display:flex;flex-wrap:wrap;gap:6px;margin:8px 0 4px}.stat{background:#f6f7f9;border:1px solid #d8dce1;border-radius:8px;padding:2px 10px}.stat b{font-size:18px;margin-right:4px}.stat span{font-size:13px;color:#57606a}.stat.pend b{color:#cf222e}.stat.dn b{color:#1a7f37}
.bar{height:8px;background:#e4e8ec;border-radius:4px;overflow:hidden}.bar i{display:block;height:100%;width:0;background:#2da44e;transition:width .2s}
.filters{display:flex;flex-wrap:wrap;gap:6px 14px;margin-top:8px}.seg{display:flex;align-items:center;gap:2px}.sl{font-size:12px;color:#6a737d;margin-right:4px}
.seg button{padding:1px 8px;font-size:13px;border-radius:0;margin-left:-1px}.seg button:first-of-type{border-radius:6px 0 0 6px}.seg button:last-of-type{border-radius:0 6px 6px 0}.seg button.on{background:#0b5bd3;border-color:#0b5bd3;color:#fff;position:relative}
.main{display:grid;grid-template-columns:minmax(260px,1fr) minmax(0,2.4fr);gap:14px;margin-top:14px;align-items:start}
.list{background:#fff;border:1px solid #d8dce1;border-radius:8px;padding:6px;position:sticky;top:var(--topH,150px);max-height:calc(100vh - var(--topH,150px) - 16px);overflow:auto}
.ph{font-size:13px;font-weight:600;color:#57606a;padding:6px 6px 2px}.li{display:flex;gap:6px;align-items:center;padding:5px 6px;border:1px solid transparent;border-radius:6px;cursor:pointer}.li:hover{background:#f6f7f9}
.li.active{background:#eef5ff;border-color:#0b5bd3}.li.done .lt{color:#6a737d}.li .lt{flex:1;font-size:14px;min-width:0;overflow:hidden;text-overflow:ellipsis;white-space:nowrap}
.pk{font-size:12px;font-weight:700;color:#fff;background:#2da44e;border-radius:9px;padding:0 7px}.pk:empty{display:none}.li[hidden],.ph[hidden]{display:none}
.no{background:#eef1f5;border-radius:6px;padding:0 8px;font-weight:600;font-size:14px}
.chip{font-size:12px;border-radius:10px;padding:0 8px;border:1px solid;white-space:nowrap}.chip.ok{color:#1a7f37;border-color:#1a7f37}.chip.warn{color:#9a6700;border-color:#9a6700}.chip.bad{color:#cf222e;border-color:#cf222e}
.chip.triv{color:#57606a;border-color:#8c959f;background:#f6f8fa}.chip.tst{color:#6f42c1;border-color:#6f42c1;background:#f5f0ff}.chip.off{color:#8c959f;border-color:#d8dce1;border-style:dashed;background:#fff}
.detail{background:#fff;border:1px solid #d8dce1;border-radius:8px;padding:12px 16px}.detail[hidden]{display:none}
.thead{display:flex;gap:8px;align-items:center}.thead h3{margin:0;font-size:18px}.pills{display:flex;flex-wrap:wrap;gap:6px;margin:6px 0}
.where{font-size:14px;color:#57606a;margin:6px 0}.cm{border-left:3px solid #c5cbd3;padding:2px 10px;margin:8px 0;background:#fafbfc}.cm.reply{margin-left:18px}
.cl{font-size:13px;color:#57606a;font-weight:600}.cb{font-size:15px;overflow-wrap:anywhere}.check{background:#fff8e1;border:1px solid #f0dca0;border-radius:6px;padding:6px 10px;margin:8px 0;font-size:15px}
details summary{cursor:pointer;color:#0b5bd3;font-size:14px;margin:4px 0}
.opts{display:grid;grid-template-columns:repeat(auto-fit,minmax(240px,1fr));gap:8px;margin-top:8px}
.opt{display:flex;gap:8px;min-width:0;overflow-wrap:anywhere;border:1px solid #d8dce1;border-radius:8px;padding:8px 10px;cursor:pointer;background:#fff}.opt.rec{border-color:#2da44e;background:#f3fbf5}
.opt:has(input:checked){outline:2px solid #0b5bd3;background:#eef5ff}.opt>div{flex:1;min-width:0}.opt pre{overflow-x:auto;max-width:100%}.opt input{margin-top:4px;flex:none}.ot{font-weight:500}.od{font-size:14px;margin-top:2px}.rq{font-size:14px;margin-top:6px;padding:4px 8px;border-left:3px solid #c5cbd3;color:#444}
.tag{font-size:12px;border:1px solid #c5cbd3;border-radius:9px;padding:0 7px;color:#57606a;margin-left:4px;white-space:nowrap}.tag.recd{border-color:#2da44e;color:#1a7f37}
textarea{width:100%;margin-top:8px;font:inherit;font-size:14px;border:1px solid #d8dce1;border-radius:6px;padding:6px 8px;min-height:36px}
.empty{padding:20px;color:#6a737d;text-align:center}
@media(max-width:800px){.main{grid-template-columns:1fr}.list{position:static;max-height:260px}}
"""
JS = """
const $=id=>document.getElementById(id);
const META=__META__, AGENT=__AGENT__, KEY=__KEY__;
let S=JSON.parse(localStorage.getItem(KEY)||'{}'), F={status:'all',change:'all',triv:'all',tst:'all',verdict:'all',bot:'all',pr:'all'}, cur=null;
const save=()=>localStorage.setItem(KEY,JSON.stringify(S));
const yn=b=>b?'yes':'no';
function vis(no){const m=META[no],v=S['t'+no];
 if(F.status==='pending'&&v)return false;if(F.status==='decided'&&!v)return false;
 if(F.change!=='all'&&m.change!==F.change)return false;
 if(F.triv!=='all'&&yn(m.triv)!==F.triv)return false;if(F.tst!=='all'&&yn(m.tst)!==F.tst)return false;
 if(F.verdict==='other'){if(m.verdict==='valid'||m.verdict==='partly valid')return false;}else if(F.verdict!=='all'&&m.verdict!==F.verdict)return false;
 if(F.bot!=='all'&&(m.bot?'bot':'human')!==F.bot)return false;
 if(F.pr!=='all'&&String(m.pr)!==F.pr)return false;return true;}
function sync(){let n=0,pt=0,pv=0,ptr=0,pts=0,prp=0,shown=0;const tot=Object.keys(META).length;
 document.querySelectorAll('.li').forEach(li=>{const no=li.dataset.no,v=S['t'+no],m=META[no];
  li.classList.toggle('done',!!v);li.querySelector('.pk').textContent=v?(v==='skip'?'skip':v):'';
  const ok=vis(no);li.hidden=!ok;if(ok)shown++;
  if(v)n++;else{pt++;if(m.verdict==='valid')pv++;if(m.triv)ptr++;if(m.tst)pts++;if(m.change==='reply')prp++;}});
 document.querySelectorAll('.ph').forEach(h=>{h.hidden=![...document.querySelectorAll('.li')].some(l=>!l.hidden&&String(META[l.dataset.no].pr)===h.dataset.pr);});
 document.querySelectorAll('.detail').forEach(d=>{const no=d.dataset.no,v=S['t'+no];d.querySelectorAll('input').forEach(i=>i.checked=(i.value===v));
  const ta=d.querySelector('textarea');if(S['n'+no]!==undefined&&ta.value!==S['n'+no])ta.value=S['n'+no];});
 $('s-pend').textContent=pt;$('s-done').textContent=n;$('s-valid').textContent=pv;$('s-triv').textContent=ptr;$('s-test').textContent=pts;$('s-reply').textContent=prp;
 $('prog').style.width=(100*n/tot)+'%';$('cnt').textContent='showing '+shown+' of '+tot;
 if(!cur||document.querySelector('.li[data-no="'+cur+'"]').hidden){const f=[...document.querySelectorAll('.li')].find(l=>!l.hidden);select(f?f.dataset.no:null);}}
function select(no){cur=no;document.querySelectorAll('.li').forEach(l=>l.classList.toggle('active',l.dataset.no===no));
 document.querySelectorAll('.detail').forEach(d=>d.hidden=(d.dataset.no!==no));$('empty').hidden=!!no;
 const a=document.querySelector('.li.active');if(a)a.scrollIntoView({block:'nearest'});}
function step(d){const l=[...document.querySelectorAll('.li')].filter(x=>!x.hidden);const i=l.findIndex(x=>x.dataset.no===cur);const j=Math.max(0,Math.min(l.length-1,i+d));if(l[j])select(l[j].dataset.no);}
function nextUndecided(){const l=[...document.querySelectorAll('.li')].filter(x=>!x.hidden);const i=l.findIndex(x=>x.dataset.no===cur);
 const n=[...l.slice(i+1),...l.slice(0,i)].find(x=>!S['t'+x.dataset.no]);if(n)select(n.dataset.no);}
document.addEventListener('change',e=>{if(e.target.type==='radio'){const was=!!S[e.target.name];S[e.target.name]=e.target.value;save();const c=cur;sync();
 if(F.status==='pending'){nextUndecided();}else if(!was){nextUndecided();}else select(c);}});
document.addEventListener('input',e=>{if(e.target.tagName==='TEXTAREA'){S[e.target.name]=e.target.value;save();}});
document.addEventListener('click',e=>{const li=e.target.closest('.li');if(li)select(li.dataset.no);
 const b=e.target.closest('.seg button');if(b){F[b.dataset.f]=b.dataset.v;b.parentElement.querySelectorAll('button').forEach(x=>x.classList.toggle('on',x===b));sync();}});
document.addEventListener('keydown',e=>{if(/INPUT|TEXTAREA/.test(e.target.tagName))return;if(e.key==='j')step(1);if(e.key==='k')step(-1);});
function summary(){const l=['Review picks (thread: pick):'],notes=[];
 for(const no in META){const v=S['t'+no],m=META[no];
  if(v&&v!=='skip'){const o=m.opts[v];l.push(no+' (#'+m.pr+') '+v+' = '+o.kind+': '+o.title);}else if(v==='skip')l.push(no+' skip');
  const n=(S['n'+no]||'').trim();if(n)notes.push(no+': '+n);}
 l.push('Undecided threads are left alone.');if(notes.length){l.push('Notes:');l.push(...notes);}return l.join('\\n');}
if(!AGENT)$('send').style.display='none';
$('send').onclick=()=>{const t=summary();if(t.length>7000){alert('Too long to send ('+t.length+' chars). Use Copy.');return;}
 location.href='dashy://send?agent='+AGENT+'&text='+encodeURIComponent(t);};
$('copy').onclick=async()=>{await navigator.clipboard.writeText(summary());$('copy').textContent='Copied';setTimeout(()=>$('copy').textContent='Copy picks',1500);};
$('rec').onclick=()=>{for(const no in META){if(S['t'+no])continue;for(const L in META[no].opts)if(META[no].opts[L].rec)S['t'+no]=L;}save();sync();};
$('clr').onclick=()=>{if(confirm('Clear all picks and notes?')){S={};save();document.querySelectorAll('textarea').forEach(t=>t.value='');sync();}};
function topH(){document.documentElement.style.setProperty('--topH',document.querySelector('.top').offsetHeight+8+'px');}
addEventListener('resize',topH);topH();sync();topH();
"""
js = (JS.replace("__META__", json.dumps(meta)).replace("__AGENT__", json.dumps(spec.get("agent", "")))
      .replace("__KEY__", json.dumps(spec.get("storage_key", "review-threads"))))
page = f"""<!doctype html><html lang="en"><head><meta charset="utf-8"><meta name="viewport" content="width=device-width, initial-scale=1"><title>{e(spec["title"])}</title><style>{CSS}</style></head><body>
<div class="top"><div class="in">
<div class="row1"><h1>{e(spec["title"])}</h1><span id="cnt" class="muted"></span><button id="rec">Pick recommended for the rest</button><button id="clr">Clear</button><button id="copy">Copy picks</button><button id="send" class="p">Send to agent</button></div>
<div class="stats"><div class="stat pend"><b id="s-pend"></b><span>pending</span></div><div class="stat dn"><b id="s-done"></b><span>decided</span></div><div class="stat"><b id="s-valid"></b><span>pending valid</span></div><div class="stat"><b id="s-triv"></b><span>pending trivial</span></div><div class="stat"><b id="s-test"></b><span>pending test</span></div><div class="stat"><b id="s-reply"></b><span>pending reply-only</span></div></div>
<div class="bar"><i id="prog"></i></div>
<div class="filters">{fhtml}</div>
</div></div>
<div class="wrap"><p class="muted">{e(spec.get("intro", ""))} Pills: verdict, <b>trivial</b> when the fix is a nit, <b>test</b> when the issue is in test code (dashed means no). Click a thread, or press j and k; picking moves to the next undecided one. Nothing is applied until you send picks.</p>
<div class="main"><div class="list">{"".join(lis)}</div><div>{"".join(dets)}<div id="empty" class="empty" hidden>No thread matches these filters.</div></div></div></div>
<script>{js}</script></body></html>"""
open(out, "w").write(page)
print(out, len(page))
