import{t as e}from"../chunks/DK3Fl9T5.js";import{A as t,B as n,C as r,D as i,H as a,I as o,M as s,N as c,S as l,U as u,_ as d,g as f,h as p,j as m,m as h,p as g,v as _,x as v,z as y}from"../chunks/DRb3lXvE.js";import"../chunks/xihTtKlq.js";import{t as b}from"../chunks/Bin8K3vy.js";import{t as x}from"../chunks/qTVSSYEr.js";import{t as S}from"../chunks/Bfss3Oeq.js";import{r as C,t as w}from"../chunks/B37Iv05L.js";var T=e({load:()=>E,prerender:()=>!1});async function E({fetch:e,params:t}){let n=Number(t.id);if(!Number.isInteger(n)||n<=0)throw b(404,`Run not found: ${t.id}`);return{detail:await x(n,e)}}function D(e){return e.replaceAll(`&`,`&amp;`).replaceAll(`<`,`&lt;`).replaceAll(`>`,`&gt;`).replaceAll(`"`,`&quot;`).replaceAll(`'`,`&#39;`)}function O(e){if(!e)return``;try{let t=atob(e),n=Uint8Array.from(t,e=>e.charCodeAt(0));return new TextDecoder(`utf-8`,{fatal:!1}).decode(n)}catch{return e}}function k(e){return e==null?`N/A`:new Date(e*1e3).toLocaleString()}function A(e){return e.length===0?``:`<div class="headers">${e.map(e=>`<div class="header"><span class="dir">${D(e.direction)}</span><strong>${D(e.name)}:</strong> ${D(e.value)}</div>`).join(`
`)}</div>`}function j(e){return e.length===0?``:`<div class="bodies">${e.map(e=>{let t=e.truncated?` <em>(truncated)</em>`:``;return`<div class="body"><span class="dir">${D(e.direction)} body</span>${t}<pre>${D(O(e.content))}</pre></div>`}).join(`
`)}</div>`}function M(e){let t=e.error?`<p class="error">error: ${D(e.error)}</p>`:``;return`<details class="request">
  <summary>
    <span class="seq">#${e.seq}</span>
    <span class="method">${D(e.method)}</span>
    <span class="url">${D(e.url)}</span>
    <span class="status">${e.status_code??`—`}</span>
    <span class="dur">${e.duration_ms??`—`} ms</span>
  </summary>
  ${t}
  ${A(e.headers)}
  ${j(e.bodies)}
</details>`}var N=(e,t)=>`<dt>${D(e)}</dt><dd>${t}</dd>`;function P(e){let{run:t,requests:n}=e,r=n.map(M).join(`
`);return`<!doctype html>
<html lang="en">
<head>
<meta charset="utf-8">
<meta name="viewport" content="width=device-width, initial-scale=1">
<title>${D(t.name)} — Run detail</title>
<style>
:root { color-scheme: light dark; }
* { box-sizing: border-box; }
body { font-family: system-ui, -apple-system, "Segoe UI", Roboto, sans-serif; margin: 2rem auto; max-width: 60rem; padding: 0 1rem; color: #1f2937; }
header.page { display: flex; align-items: baseline; gap: 1rem; border-bottom: 1px solid #e5e7eb; padding-bottom: .75rem; }
h1 { margin: 0; font-size: 1.75rem; }
.badge { padding: .1rem .5rem; border-radius: 999px; font-size: .85em; }
.badge.running { background: #fff7e6; color: #b45309; }
.badge.completed { background: #ecfdf5; color: #047857; }
.badge.failed { background: #fef2f2; color: #b91c1c; }
.badge.cancelled { background: #f3f4f6; color: #4b5563; }
dl.meta { display: grid; grid-template-columns: max-content 1fr; gap: .25rem 1rem; margin: 1rem 0; }
dt { color: #6b7280; }
dd { margin: 0; }
details.request { border: 1px solid #e5e7eb; border-radius: .5rem; margin: .5rem 0; padding: .5rem .75rem; }
summary { cursor: pointer; display: flex; flex-wrap: wrap; gap: 1rem; font-family: monospace; }
.method { font-weight: 700; }
.url { color: #2563eb; overflow-wrap: anywhere; }
.seq { color: #6b7280; }
.status { font-weight: 600; }
.dir { display: inline-block; margin-right: .5rem; text-transform: uppercase; font-size: .8em; color: #6b7280; }
.header, .body { font-family: monospace; margin: .25rem 0; }
pre { white-space: pre-wrap; word-break: break-all; margin: .25rem 0 0; padding: .5rem; background: #f9fafb; border-radius: .25rem; }
.error { color: #b91c1c; font-family: monospace; }
@media (prefers-color-scheme: dark) { body { color: #e5e7eb; } pre { background: #1f2937; } details.request { border-color: #374151; } }
</style>
</head>
<body>
<header class="page">
  <h1>${D(t.name)}</h1>
  <span class="badge ${D(t.status)}">${D(t.status)}</span>
</header>
<dl class="meta">
  ${N(`Script path`,D(t.script_path))}
  ${N(`Started at`,k(t.started_at))}
  ${N(`Ended at`,k(t.ended_at))}
  ${N(`Concurrency`,String(t.concurrency))}
  ${N(`Rate limit`,String(t.rate_limit))}
  ${N(`Control socket`,D(t.control_socket))}
</dl>
<h2>Requests</h2>
${n.length?r:`<p>No requests recorded.</p>`}
</body>
</html>`}function F(e,t=`run.html`){let n=P(e),r=new Blob([n],{type:`text/html`}),i=URL.createObjectURL(r),a=document.createElement(`a`);a.href=i,a.download=t,document.body.appendChild(a),a.click(),a.remove(),URL.revokeObjectURL(i)}var I=_(`<p>No requests recorded.</p>`),L=_(`<p class="error svelte-1tucxyh"> </p>`),R=_(`<div class="kv svelte-1tucxyh"><span class="dir svelte-1tucxyh"> </span> <strong> </strong> </div>`),z=_(`<em>(truncated)</em>`),B=_(`<div class="body svelte-1tucxyh"><span class="dir svelte-1tucxyh"> </span> <!> <pre class="svelte-1tucxyh"> </pre></div>`),V=_(`<tr class="svelte-1tucxyh"><td class="detail svelte-1tucxyh" colspan="9"><!> <!> <!></td></tr>`),H=_(`<tr class="svelte-1tucxyh"><td class="svelte-1tucxyh"> </td><td class="svelte-1tucxyh"> </td><td class="url svelte-1tucxyh"> </td><td class="svelte-1tucxyh"> </td><td class="svelte-1tucxyh"> </td><td class="svelte-1tucxyh"> </td><td class="svelte-1tucxyh"> </td><td class="svelte-1tucxyh"> </td><td class="svelte-1tucxyh"><button class="button svelte-1tucxyh"> </button></td></tr> <!>`,1),U=_(`<div class="table-wrap svelte-1tucxyh"><table class="svelte-1tucxyh"><thead><tr><th class="svelte-1tucxyh">Seq</th><th class="svelte-1tucxyh">Method</th><th class="svelte-1tucxyh">URL</th><th class="svelte-1tucxyh">Status</th><th class="svelte-1tucxyh">Duration (ms)</th><th class="svelte-1tucxyh">Bytes in</th><th class="svelte-1tucxyh">Bytes out</th><th class="svelte-1tucxyh">Worker</th><th class="svelte-1tucxyh"></th></tr></thead><tbody class="svelte-1tucxyh"></tbody></table></div>`);function W(e,a){n(a,!0);let o=c({});function _(e){o[e]=!o[e]}var v=d(),b=m(v),x=e=>{f(e,I())},S=e=>{var n=U(),c=t(n),d=s(t(c));g(d,21,()=>a.requests,e=>e.id,(e,n)=>{var a=H(),c=m(a),d=t(c),v=t(d,!0);u(d);var y=s(d),b=t(y,!0);u(y);var x=s(y),S=t(x,!0);u(x);var C=s(x),w=t(C,!0);u(C);var T=s(C),E=t(T,!0);u(T);var D=s(T),k=t(D,!0);u(D);var A=s(D),j=t(A,!0);u(A);var M=s(A),N=t(M,!0);u(M);var P=s(M),F=t(P),I=t(F,!0);u(F),u(P),u(c);var U=s(c,2),W=e=>{var a=V(),o=t(a),c=t(o),l=e=>{var a=L(),o=t(a);u(a),i(()=>p(o,`error: ${r(n).error??``}`)),f(e,a)};h(c,e=>{r(n).error&&e(l)});var d=s(c,2);g(d,17,()=>r(n).headers,e=>e.id,(e,n)=>{var a=R(),o=t(a),c=t(o,!0);u(o);var l=s(o,2),d=t(l);u(l);var m=s(l);u(a),i(()=>{p(c,r(n).direction),p(d,`${r(n).name??``}:`),p(m,` ${r(n).value??``}`)}),f(e,a)}),g(s(d,2),17,()=>r(n).bodies,e=>e.id,(e,n)=>{var a=B(),o=t(a),c=t(o);u(o);var l=s(o,2),d=e=>{f(e,z())};h(l,e=>{r(n).truncated&&e(d)});var m=s(l,2),g=t(m,!0);u(m),u(a),i(e=>{p(c,`${r(n).direction??``} body`),p(g,e)},[()=>O(r(n).content)]),f(e,a)}),u(o),u(a),f(e,a)};h(U,e=>{o[r(n).id]&&e(W)}),i(e=>{p(v,r(n).seq),p(b,r(n).method),p(S,r(n).url),p(w,r(n).status_code??`—`),p(E,e),p(k,r(n).bytes_in??`—`),p(j,r(n).bytes_out??`—`),p(N,r(n).worker_id??`—`),p(I,o[r(n).id]?`hide`:`show`)},[()=>r(n).duration_ms?.toFixed(1)??`—`]),l(`click`,F,()=>_(r(n).id)),f(e,a)}),u(d),u(c),u(n),f(e,n)};h(b,e=>{a.requests.length===0?e(x):e(S,-1)}),f(e,v),y()}v([`click`]);var G=_(`<header class="page-head svelte-1eidjaf"><h1 class="svelte-1eidjaf"> </h1> <button class="button svelte-1eidjaf" type="button">Download HTML</button></header> <dl class="card svelte-1eidjaf"><div><dt class="svelte-1eidjaf">Status</dt> <dd class="svelte-1eidjaf"><!></dd></div> <div><dt class="svelte-1eidjaf">Script path</dt> <dd class="svelte-1eidjaf"> </dd></div> <div><dt class="svelte-1eidjaf">Started at</dt> <dd class="svelte-1eidjaf"> </dd></div> <div><dt class="svelte-1eidjaf">Ended at</dt> <dd class="svelte-1eidjaf"> </dd></div> <div><dt class="svelte-1eidjaf">Concurrency</dt> <dd class="svelte-1eidjaf"> </dd></div> <div><dt class="svelte-1eidjaf">Rate limit</dt> <dd class="svelte-1eidjaf"> </dd></div> <div><dt class="svelte-1eidjaf">Control socket</dt> <dd class="svelte-1eidjaf"> </dd></div></dl> <h2 class="svelte-1eidjaf">Concurrency</h2> <div class="card"><!></div> <h2 class="svelte-1eidjaf">Requests</h2> <!> <a class="back svelte-1eidjaf" href="/runs">&larr; Back to runs</a>`,1);function K(e,c){n(c,!0);let d=o(()=>c.data.detail.run),h=o(()=>w(c.data.detail.requests));function g(){let e=(r(d).name||`run`).trim().replace(/[^\w.-]+/g,`_`)||`run`;F(c.data.detail,`${e}-${r(d).id}.html`)}var _=G(),v=m(_),b=t(v),x=t(b,!0);u(b);var T=s(b,2);u(v);var E=s(v,2),D=t(E),O=s(t(D),2);S(t(O),{get status(){return r(d).status}}),u(O),u(D);var k=s(D,2),A=s(t(k),2),j=t(A,!0);u(A),u(k);var M=s(k,2),N=s(t(M),2),P=t(N,!0);u(N),u(M);var I=s(M,2),L=s(t(I),2),R=t(L,!0);u(L),u(I);var z=s(I,2),B=s(t(z),2),V=t(B,!0);u(B),u(z);var H=s(z,2),U=s(t(H),2),K=t(U,!0);u(U),u(H);var q=s(H,2),J=s(t(q),2),Y=t(J,!0);u(J),u(q),u(E);var X=s(E,4);C(t(X),{get points(){return r(h)}}),u(X),W(s(X,4),{get requests(){return c.data.detail.requests}}),a(2),i((e,t)=>{p(x,r(d).name),p(j,r(d).script_path),p(P,e),p(R,t),p(V,r(d).concurrency),p(K,r(d).rate_limit),p(Y,r(d).control_socket)},[()=>new Date(r(d).started_at*1e3).toLocaleString(),()=>r(d).ended_at?new Date(r(d).ended_at*1e3).toLocaleString():`N/A`]),l(`click`,T,g),f(e,_),y()}v([`click`]);export{K as component,T as universal};