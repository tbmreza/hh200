import{B as e,C as t,D as n,E as r,G as i,H as a,I as o,K as s,L as c,M as l,R as u,S as d,T as f,V as p,X as m,Y as h,_ as g,b as _,d as v,g as y,h as b,i as x,l as S,o as C,v as w,w as T,x as E,y as D}from"./rLUcIwxT.js";import{n as O}from"./BuFlayix.js";import"./xihTtKlq.js";import{a as k,c as A,i as j,p as M,u as N}from"./DAAD0Flh.js";function P(e,t){throw new O(e,t)}function F(e){return e.replaceAll(`&`,`&amp;`).replaceAll(`<`,`&lt;`).replaceAll(`>`,`&gt;`).replaceAll(`"`,`&quot;`).replaceAll(`'`,`&#39;`)}function I(e){if(!e)return``;try{let t=atob(e),n=Uint8Array.from(t,e=>e.charCodeAt(0));return new TextDecoder(`utf-8`,{fatal:!1}).decode(n)}catch{return e}}function L(e){return e==null?`N/A`:new Date(e*1e3).toLocaleString()}function R(e){return e.length===0?``:`<div class="headers">${e.map(e=>`<div class="header"><span class="dir">${F(e.direction)}</span><strong>${F(e.name)}:</strong> ${F(e.value)}</div>`).join(`
`)}</div>`}function z(e){return e.length===0?``:`<div class="bodies">${e.map(e=>{let t=e.truncated?` <em>(truncated)</em>`:``;return`<div class="body"><span class="dir">${F(e.direction)} body</span>${t}<pre>${F(I(e.content))}</pre></div>`}).join(`
`)}</div>`}function B(e){let t=e.error?`<p class="error">error: ${F(e.error)}</p>`:``;return`<details class="request">
  <summary>
    <span class="seq">#${e.seq}</span>
    <span class="method">${F(e.method)}</span>
    <span class="url">${F(e.url)}</span>
    <span class="status">${e.status_code??`—`}</span>
    <span class="dur">${e.duration_ms??`—`} ms</span>
  </summary>
  ${t}
  ${R(e.headers)}
  ${z(e.bodies)}
</details>`}var V=(e,t)=>`<dt>${F(e)}</dt><dd>${t}</dd>`;function H(e){let{run:t,requests:n}=e,r=n.map(B).join(`
`);return`<!doctype html>
<html lang="en">
<head>
<meta charset="utf-8">
<meta name="viewport" content="width=device-width, initial-scale=1">
<title>${F(t.name)} — Run detail</title>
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
.badge.inconclusive { background: #fef9c3; color: #854d0e; }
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
  <h1>${F(t.name)}</h1>
  <span class="badge ${F(t.status)}">${F(t.status)}</span>
</header>
<dl class="meta">
  ${V(`Script path`,F(t.script_path))}
  ${V(`Started at`,L(t.started_at))}
  ${V(`Ended at`,L(t.ended_at))}
  ${V(`Concurrency`,String(t.concurrency))}
  ${V(`Rate limit`,String(t.rate_limit))}
  ${V(`Control socket`,F(t.control_socket))}
</dl>
<h2>Requests</h2>
${n.length?r:`<p>No requests recorded.</p>`}
</body>
</html>`}function U(e){let{question:t,run:n}=e,r=M(e),i=A(e),a=(t?.asked??[]).map(e=>`<blockquote>${e.map(e=>e.about?`<b>${F(e.text)}</b>`:F(e.text)).join(``)}</blockquote>`).join(`
`),o=(t?.asked??[]).flat(),s=(t?.lines??[]).map(e=>{let t=o.filter(t=>t.about?.includes(e.name)).map(e=>e.text).join(`, `),{agreement:n}=e,r=e.difference===`same`?`The same`:k(e)&&n?`Agreed${n.by?` by ${n.by}`:``}, ${n.at}`:`Not agreed`;return`<tr><td>${F(t||`Not in the question`)}</td><td>${F(j(e))}</td><td>${F(r)}</td></tr>`}).join(`
`);return`<!doctype html>
<html lang="en">
<head>
<meta charset="utf-8">
<meta name="viewport" content="width=device-width, initial-scale=1">
<title>${F(t?.title??n.name)}</title>
<style>
body { font-family: system-ui, -apple-system, "Segoe UI", Roboto, sans-serif; margin: 3rem auto; max-width: 46rem; padding: 0 1rem; color: #172033; line-height: 1.5; }
blockquote { margin: 0 0 1.5rem; font-size: 1.3rem; }
.answer { padding: 1rem 1.25rem; border-radius: .75rem; background: #eef1f6; }
.answer.yes { background: #e2f8ed; }
.answer.no { background: #fef2f2; }
.answer.maybe { background: #fff7e6; }
.answer h2 { margin: 0 0 .25rem; }
.answer p { margin: 0; }
table { width: 100%; margin: 1.5rem 0; border-collapse: collapse; }
th, td { padding: .6rem 1rem .6rem 0; border-bottom: 1px solid #e6eaf1; text-align: left; vertical-align: top; }
footer { color: #64748b; font-size: .85rem; }
</style>
</head>
<body>
<h1>${F(t?.title??n.name)}</h1>
${a}
<div class="answer ${r.tone}"><h2>${F(r.headline)}</h2><p>${F(r.detail)}</p></div>
${s?`<table><thead><tr><th>The words</th><th>Our test</th><th>Agreed</th></tr></thead><tbody>${s}</tbody></table>`:``}
${i?`<p><strong>Not shown:</strong> ${F(i)}</p>`:``}
<footer>Tested ${L(n.started_at)}</footer>
</body>
</html>`}var W=e=>e.trim().replace(/[^\w.-]+/g,`_`)||`run`;function G(e){q(U(e),`${W(e.question?.title??e.run.name)}-${e.run.id}.html`)}function K(e,t=`run.html`){q(H(e),t)}function q(e,t){let n=new Blob([e],{type:`text/html`}),r=URL.createObjectURL(n),i=document.createElement(`a`);i.href=r,i.download=t,document.body.appendChild(i),i.click(),i.remove(),URL.revokeObjectURL(r)}var J=d(`<line class="cross svelte-e96e5z"></line><circle r="4" class="svelte-e96e5z"></circle>`,1),Y=E(`<tr><td class="svelte-e96e5z"> </td><td class="svelte-e96e5z"> </td><td class="svelte-e96e5z"> </td></tr>`),ee=E(`<figure class="svelte-e96e5z"><figcaption class="svelte-e96e5z"><strong class="svelte-e96e5z">Users started</strong> <span><i class="due svelte-e96e5z"></i>Due</span> <span><i class="started svelte-e96e5z"></i>Started</span> <output class="svelte-e96e5z"><!></output></figcaption> <svg role="img" aria-label="Users due and users started over time" class="svelte-e96e5z"><line class="grid svelte-e96e5z"></line><line class="grid svelte-e96e5z"></line><text text-anchor="end" class="svelte-e96e5z"> </text><text text-anchor="end" class="svelte-e96e5z">0</text><text class="svelte-e96e5z">0 s</text><text text-anchor="end" class="svelte-e96e5z"> </text><path class="started svelte-e96e5z"></path><path class="due svelte-e96e5z"></path><!></svg> <details class="svelte-e96e5z"><summary class="svelte-e96e5z">As a table</summary> <table><thead><tr><th class="svelte-e96e5z">Time</th><th class="svelte-e96e5z">Due</th><th class="svelte-e96e5z">Started</th></tr></thead><tbody></tbody></table></details></figure>`);function X(d,v){s(v,!0);let y=p(640),x={top:12,right:12,bottom:26,left:48},T=a(()=>v.starts.at(-1)?.[0]??1),E=a(()=>Math.max(1,...v.starts.map(([,e])=>e))),O=e=>x.left+e/n(T)*(n(y)-x.left-x.right),k=e=>x.top+(1-e/n(E))*(190-x.top-x.bottom),A=e=>v.starts.map((t,n)=>`${n===0?`M`:`L`}${O(t[0])} ${k(t[e])}`).join(` `),j=e=>`${e<10?e.toFixed(1):Math.round(e)} s`,M=p(null),N=a(()=>n(M)===null?null:v.starts[n(M)]);function P(t){let r=t.currentTarget.getBoundingClientRect(),i=((t.clientX-r.left)/r.width*n(y)-x.left)/(n(y)-x.left-x.right)*n(T);e(M,Math.min(v.starts.length-1,Math.max(0,Math.round(i/n(T)*(v.starts.length-1)))),!0)}var F=_(),I=c(F),L=i=>{var s=ee(),d=o(s),p=u(o(d),6),_=o(p),F=e=>{var r=t();l((e,t,n)=>w(r,`${e??``}: ${t??``} due, ${n??``} started`),[()=>j(n(N)[0]),()=>n(N)[1].toLocaleString(`en`),()=>n(N)[2].toLocaleString(`en`)]),D(e,r)};g(_,e=>{n(N)&&e(F)}),h(p),h(d);var I=u(d,2),L=o(I),R=u(L),z=u(R),B=o(z,!0);h(z);var V=u(z),H=u(V);S(H,`y`,184);var U=u(H);S(U,`y`,184);var W=o(U,!0);h(U);var G=u(U),K=u(G),q=u(K),X=e=>{var t=J(),r=c(t),i=u(r);l((e,t,n,a,o)=>{S(r,`x1`,e),S(r,`x2`,t),S(r,`y1`,x.top),S(r,`y2`,n),S(i,`cx`,a),S(i,`cy`,o)},[()=>O(n(N)[0]),()=>O(n(N)[0]),()=>k(0),()=>O(n(N)[0]),()=>k(n(N)[2])]),D(e,t)};g(q,e=>{n(N)&&e(X)}),h(I);var Z=u(I,2),Q=u(o(Z),2),$=u(o(Q));b($,21,()=>v.starts.filter((e,t)=>t%4==0),([e,t,n])=>e,(e,t)=>{var r=a(()=>m(n(t),3));let i=()=>n(r)[0],s=()=>n(r)[1],c=()=>n(r)[2];var d=Y(),f=o(d),p=o(f,!0);h(f);var g=u(f),_=o(g,!0);h(g);var v=u(g),y=o(v,!0);h(v),h(d),l((e,t,n)=>{w(p,e),w(_,t),w(y,n)},[()=>j(i()),()=>s().toLocaleString(`en`),()=>c().toLocaleString(`en`)]),D(e,d)}),h($),h(Q),h(Z),h(s),l((e,t,r,i,a,o,s,c,l,u,d,f)=>{S(I,`viewBox`,`0 0 ${n(y)??``} 190`),S(L,`x1`,x.left),S(L,`x2`,n(y)-x.right),S(L,`y1`,e),S(L,`y2`,t),S(R,`x1`,x.left),S(R,`x2`,n(y)-x.right),S(R,`y1`,r),S(R,`y2`,i),S(z,`x`,x.left-8),S(z,`y`,a),w(B,o),S(V,`x`,x.left-8),S(V,`y`,s),S(H,`x`,c),S(U,`x`,l),w(W,u),S(G,`d`,d),S(K,`d`,f)},[()=>k(n(E)),()=>k(n(E)),()=>k(0),()=>k(0),()=>k(n(E))+4,()=>n(E).toLocaleString(`en`),()=>k(0)+4,()=>O(0),()=>O(n(T)),()=>j(n(T)),()=>A(2),()=>A(1)]),f(`pointermove`,I,P),r(`pointerleave`,I,()=>e(M,null)),C(s,`clientWidth`,t=>e(y,t)),D(i,s)};g(I,e=>{v.starts.length>0&&e(L)}),D(d,F),i()}T([`pointermove`]);var Z=E(`<tr><td class="svelte-i1tke8"><code> </code></td><td class="svelte-i1tke8"> </td><td> </td></tr>`),Q=E(`<p class="untested svelte-i1tke8"><strong>Not shown:</strong> </p>`),$=E(`<button class="button svelte-i1tke8" type="button">Download the answer</button>`),te=E(`<table class="svelte-i1tke8"><thead><tr><th class="svelte-i1tke8">Check</th><th class="svelte-i1tke8">What happened</th><th class="svelte-i1tke8">Result</th></tr></thead><tbody><!><tr><td class="svelte-i1tke8">Users started on time</td><td class="svelte-i1tke8"> </td><td> </td></tr></tbody></table> <!> <!> <!>`,1),ne=E(`<section class="card"><div><h2 class="svelte-i1tke8"> </h2> <p class="svelte-i1tke8"> </p></div> <!></section>`);function re(e,t){s(t,!0);let r=a(()=>M(t.answer)),d=a(()=>A(t.answer)),p=a(()=>t.answer.verdict?`Latest ${Math.ceil(t.answer.verdict.latestMs).toLocaleString(`en`)} ms late`:``),m=a(()=>t.answer.verdict?.outcome===`inconclusive`);var _=ne(),y=o(_),x=o(y),S=o(x,!0);h(x);var C=u(x,2),T=o(C,!0);h(C),h(y);var E=u(y,2),O=e=>{var r=te(),i=c(r),a=u(o(i)),s=o(a);b(s,17,()=>t.answer.verdict.checks,e=>e.line,(e,t)=>{var r=Z(),i=o(r),a=o(i),s=o(a,!0);h(a),h(i);var c=u(i),d=o(c,!0);h(c);var f=u(c);let p;var g=o(f,!0);h(f),h(r),l(()=>{w(s,n(t).line),w(d,n(t).measured),p=v(f,1,`svelte-i1tke8`,null,p,{broken:!n(t).holds}),w(g,n(t).holds?n(m)?`Holds, but proves nothing`:`Holds`:`Broken`)}),D(e,r)});var _=u(s),y=u(o(_)),x=o(y,!0);h(y);var S=u(y);let C;var T=o(S,!0);h(S),h(_),h(a),h(i);var E=u(i,2),O=e=>{var t=Q(),r=u(o(t));h(t),l(()=>w(r,` ${n(d)??``}`)),D(e,t)};g(E,e=>{n(d)&&e(O)});var k=u(E,2);X(k,{get starts(){return t.answer.verdict.starts}});var A=u(k,2),j=e=>{var n=$();f(`click`,n,()=>G(t.answer)),D(e,n)};g(A,e=>{t.answer.question&&e(j)}),l(()=>{w(x,n(p)),C=v(S,1,`svelte-i1tke8`,null,C,{broken:t.answer.verdict.latestMs>100}),w(T,t.answer.verdict.latestMs>100?`Too late for a fair test`:`Fair test`)}),D(e,r)};g(E,e=>{t.answer.verdict&&e(O)}),h(_),l(()=>{v(y,1,`headline ${n(r).tone??``}`,`svelte-i1tke8`),w(S,n(r).headline),w(T,n(r).detail)}),D(e,_),i()}T([`click`]);var ie=E(`<button type="button"> <small class="svelte-1tlidvs"> </small></button>`),ae=E(`<span> <small class="svelte-1tlidvs"> </small></span>`),oe=E(`<span> </span>`),se=E(`<blockquote class="svelte-1tlidvs"></blockquote>`);function ce(e,t){s(t,!0);let d=x(t,`selected`,3,null);var p=_();b(c(p),17,()=>t.reading.asked,y,(e,i)=>{var s=se();b(s,21,()=>n(i),y,(e,i)=>{var s=_(),p=c(s),m=e=>{let s=a(()=>N(n(i),t.reading.lines));var p=_(),m=c(p),y=e=>{var a=ie(),c=o(a,!0),p=u(c),m=o(p,!0);h(p),h(a),l(()=>{v(a,1,`phrase ${n(s).tone??``}`,`svelte-1tlidvs`),S(a,`aria-pressed`,d()===n(i)),w(c,n(i).text),w(m,n(s).label)}),r(`mouseenter`,a,()=>t.onhover?.(n(i))),r(`mouseleave`,a,()=>t.onhover?.(null)),r(`focus`,a,()=>t.onselect(n(i))),f(`click`,a,()=>t.onselect(n(i))),D(e,a)},b=e=>{var t=ae(),r=o(t,!0),a=u(r),c=o(a,!0);h(a),h(t),l(()=>{v(t,1,`phrase ${n(s).tone??``}`,`svelte-1tlidvs`),w(r,n(i).text),w(c,n(s).label)}),D(e,t)};g(m,e=>{t.onselect?e(y):e(b,-1)}),D(e,p)},y=e=>{var t=oe(),r=o(t,!0);h(t),l(()=>w(r,n(i).text)),D(e,t)};g(p,e=>{n(i).about?e(m):e(y,-1)}),D(e,s)}),h(s),D(e,s)}),D(e,p),i()}T([`click`]);export{P as a,K as i,re as n,I as r,ce as t};