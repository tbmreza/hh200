import{B as e,C as t,E as n,F as r,G as i,I as a,J as o,L as s,S as c,T as l,V as u,W as d,Y as f,_ as p,b as m,g as h,h as g,i as _,j as v,l as y,m as b,o as x,u as S,v as C,w,x as T,y as E,z as D}from"./CirjKtTc.js";import{n as O}from"./BuFlayix.js";import"./xihTtKlq.js";import{a as k,c as A,i as j,p as M,u as N}from"./DAAD0Flh.js";function P(e,t){throw new O(e,t)}function F(e){return e.replaceAll(`&`,`&amp;`).replaceAll(`<`,`&lt;`).replaceAll(`>`,`&gt;`).replaceAll(`"`,`&quot;`).replaceAll(`'`,`&#39;`)}function I(e){if(!e)return``;try{let t=atob(e),n=Uint8Array.from(t,e=>e.charCodeAt(0));return new TextDecoder(`utf-8`,{fatal:!1}).decode(n)}catch{return e}}function L(e){return e==null?`N/A`:new Date(e*1e3).toLocaleString()}function R(e){return e.length===0?``:`<div class="headers">${e.map(e=>`<div class="header"><span class="dir">${F(e.direction)}</span><strong>${F(e.name)}:</strong> ${F(e.value)}</div>`).join(`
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
</html>`}var W=e=>e.trim().replace(/[^\w.-]+/g,`_`)||`run`;function G(e){q(U(e),`${W(e.question?.title??e.run.name)}-${e.run.id}.html`)}function K(e,t=`run.html`){q(H(e),t)}function q(e,t){let n=new Blob([e],{type:`text/html`}),r=URL.createObjectURL(n),i=document.createElement(`a`);i.href=r,i.download=t,document.body.appendChild(i),i.click(),i.remove(),URL.revokeObjectURL(r)}var J=T(`<line class="cross svelte-e96e5z"></line><circle r="4" class="svelte-e96e5z"></circle>`,1),Y=m(`<tr><td class="svelte-e96e5z"> </td><td class="svelte-e96e5z"> </td><td class="svelte-e96e5z"> </td></tr>`),ee=m(`<figure class="svelte-e96e5z"><figcaption class="svelte-e96e5z"><strong class="svelte-e96e5z">Users started</strong> <span><i class="due svelte-e96e5z"></i>Due</span> <span><i class="started svelte-e96e5z"></i>Started</span> <output class="svelte-e96e5z"><!></output></figcaption> <svg role="img" aria-label="Users due and users started over time" class="svelte-e96e5z"><line class="grid svelte-e96e5z"></line><line class="grid svelte-e96e5z"></line><text text-anchor="end" class="svelte-e96e5z"> </text><text text-anchor="end" class="svelte-e96e5z">0</text><text class="svelte-e96e5z">0 s</text><text text-anchor="end" class="svelte-e96e5z"> </text><path class="started svelte-e96e5z"></path><path class="due svelte-e96e5z"></path><!></svg> <details class="svelte-e96e5z"><summary class="svelte-e96e5z">As a table</summary> <table><thead><tr><th class="svelte-e96e5z">Time</th><th class="svelte-e96e5z">Due</th><th class="svelte-e96e5z">Started</th></tr></thead><tbody></tbody></table></details></figure>`);function X(t,m){i(m,!0);let g=e(640),_={top:12,right:12,bottom:26,left:48},S=u(()=>m.starts.at(-1)?.[0]??1),T=u(()=>Math.max(1,...m.starts.map(([,e])=>e))),O=e=>_.left+e/n(S)*(n(g)-_.left-_.right),k=e=>_.top+(1-e/n(T))*(190-_.top-_.bottom),A=e=>m.starts.map((t,n)=>`${n===0?`M`:`L`}${O(t[0])} ${k(t[e])}`).join(` `),j=e=>`${e<10?e.toFixed(1):Math.round(e)} s`,M=e(null),N=u(()=>n(M)===null?null:m.starts[n(M)]);function P(e){let t=e.currentTarget.getBoundingClientRect(),r=((e.clientX-t.left)/t.width*n(g)-_.left)/(n(g)-_.left-_.right)*n(S);D(M,Math.min(m.starts.length-1,Math.max(0,Math.round(r/n(S)*(m.starts.length-1)))),!0)}var F=E(),I=a(F),L=e=>{var t=ee(),i=r(t),d=s(r(i),6),E=r(d),F=e=>{var t=c();v((e,n,r)=>p(t,`${e??``}: ${n??``} due, ${r??``} started`),[()=>j(n(N)[0]),()=>n(N)[1].toLocaleString(`en`),()=>n(N)[2].toLocaleString(`en`)]),C(e,t)};h(E,e=>{n(N)&&e(F)}),o(d),o(i);var I=s(i,2),L=r(I),R=s(L),z=s(R),B=r(z,!0);o(z);var V=s(z),H=s(V);y(H,`y`,184);var U=s(H);y(U,`y`,184);var W=r(U,!0);o(U);var G=s(U),K=s(G),q=s(K),X=e=>{var t=J(),r=a(t),i=s(r);v((e,t,n,a,o)=>{y(r,`x1`,e),y(r,`x2`,t),y(r,`y1`,_.top),y(r,`y2`,n),y(i,`cx`,a),y(i,`cy`,o)},[()=>O(n(N)[0]),()=>O(n(N)[0]),()=>k(0),()=>O(n(N)[0]),()=>k(n(N)[2])]),C(e,t)};h(q,e=>{n(N)&&e(X)}),o(I);var Z=s(I,2),Q=s(r(Z),2),$=s(r(Q));b($,21,()=>m.starts.filter((e,t)=>t%4==0),([e,t,n])=>e,(e,t)=>{var i=u(()=>f(n(t),3));let a=()=>n(i)[0],c=()=>n(i)[1],l=()=>n(i)[2];var d=Y(),m=r(d),h=r(m,!0);o(m);var g=s(m),_=r(g,!0);o(g);var y=s(g),b=r(y,!0);o(y),o(d),v((e,t,n)=>{p(h,e),p(_,t),p(b,n)},[()=>j(a()),()=>c().toLocaleString(`en`),()=>l().toLocaleString(`en`)]),C(e,d)}),o($),o(Q),o(Z),o(t),v((e,t,r,i,a,o,s,c,l,u,d,f)=>{y(I,`viewBox`,`0 0 ${n(g)??``} 190`),y(L,`x1`,_.left),y(L,`x2`,n(g)-_.right),y(L,`y1`,e),y(L,`y2`,t),y(R,`x1`,_.left),y(R,`x2`,n(g)-_.right),y(R,`y1`,r),y(R,`y2`,i),y(z,`x`,_.left-8),y(z,`y`,a),p(B,o),y(V,`x`,_.left-8),y(V,`y`,s),y(H,`x`,c),y(U,`x`,l),p(W,u),y(G,`d`,d),y(K,`d`,f)},[()=>k(n(T)),()=>k(n(T)),()=>k(0),()=>k(0),()=>k(n(T))+4,()=>n(T).toLocaleString(`en`),()=>k(0)+4,()=>O(0),()=>O(n(S)),()=>j(n(S)),()=>A(2),()=>A(1)]),w(`pointermove`,I,P),l(`pointerleave`,I,()=>D(M,null)),x(t,`clientWidth`,e=>D(g,e)),C(e,t)};h(I,e=>{m.starts.length>0&&e(L)}),C(t,F),d()}t([`pointermove`]);var Z=m(`<tr><td class="svelte-i1tke8"><code> </code></td><td class="svelte-i1tke8"> </td><td> </td></tr>`),Q=m(`<p class="untested svelte-i1tke8"><strong>Not shown:</strong> </p>`),$=m(`<button class="button svelte-i1tke8" type="button">Download the answer</button>`),te=m(`<table class="svelte-i1tke8"><thead><tr><th class="svelte-i1tke8">Check</th><th class="svelte-i1tke8">What happened</th><th class="svelte-i1tke8">Result</th></tr></thead><tbody><!><tr><td class="svelte-i1tke8">Users started on time</td><td class="svelte-i1tke8"> </td><td> </td></tr></tbody></table> <!> <!> <!>`,1),ne=m(`<section class="card"><div><h2 class="svelte-i1tke8"> </h2> <p class="svelte-i1tke8"> </p></div> <!></section>`);function re(e,t){i(t,!0);let c=u(()=>M(t.answer)),l=u(()=>A(t.answer)),f=u(()=>t.answer.verdict?`Latest ${Math.ceil(t.answer.verdict.latestMs).toLocaleString(`en`)} ms late`:``),m=u(()=>t.answer.verdict?.outcome===`inconclusive`);var g=ne(),_=r(g),y=r(_),x=r(y,!0);o(y);var T=s(y,2),E=r(T,!0);o(T),o(_);var D=s(_,2),O=e=>{var i=te(),c=a(i),u=s(r(c)),d=r(u);b(d,17,()=>t.answer.verdict.checks,e=>e.line,(e,t)=>{var i=Z(),a=r(i),c=r(a),l=r(c,!0);o(c),o(a);var u=s(a),d=r(u,!0);o(u);var f=s(u);let h;var g=r(f,!0);o(f),o(i),v(()=>{p(l,n(t).line),p(d,n(t).measured),h=S(f,1,`svelte-i1tke8`,null,h,{broken:!n(t).holds}),p(g,n(t).holds?n(m)?`Holds, but proves nothing`:`Holds`:`Broken`)}),C(e,i)});var g=s(d),_=s(r(g)),y=r(_,!0);o(_);var x=s(_);let T;var E=r(x,!0);o(x),o(g),o(u),o(c);var D=s(c,2),O=e=>{var t=Q(),i=s(r(t));o(t),v(()=>p(i,` ${n(l)??``}`)),C(e,t)};h(D,e=>{n(l)&&e(O)});var k=s(D,2);X(k,{get starts(){return t.answer.verdict.starts}});var A=s(k,2),j=e=>{var n=$();w(`click`,n,()=>G(t.answer)),C(e,n)};h(A,e=>{t.answer.question&&e(j)}),v(()=>{p(y,n(f)),T=S(x,1,`svelte-i1tke8`,null,T,{broken:t.answer.verdict.latestMs>100}),p(E,t.answer.verdict.latestMs>100?`Too late for a fair test`:`Fair test`)}),C(e,i)};h(D,e=>{t.answer.verdict&&e(O)}),o(g),v(()=>{S(_,1,`headline ${n(c).tone??``}`,`svelte-i1tke8`),p(x,n(c).headline),p(E,n(c).detail)}),C(e,g),d()}t([`click`]);var ie=m(`<button type="button"> <small class="svelte-1tlidvs"> </small></button>`),ae=m(`<span> <small class="svelte-1tlidvs"> </small></span>`),oe=m(`<span> </span>`),se=m(`<blockquote class="svelte-1tlidvs"></blockquote>`);function ce(e,t){i(t,!0);let c=_(t,`selected`,3,null);var f=E();b(a(f),17,()=>t.reading.asked,g,(e,i)=>{var d=se();b(d,21,()=>n(i),g,(e,i)=>{var d=E(),f=a(d),m=e=>{let d=u(()=>N(n(i),t.reading.lines));var f=E(),m=a(f),g=e=>{var a=ie(),u=r(a,!0),f=s(u),m=r(f,!0);o(f),o(a),v(()=>{S(a,1,`phrase ${n(d).tone??``}`,`svelte-1tlidvs`),y(a,`aria-pressed`,c()===n(i)),p(u,n(i).text),p(m,n(d).label)}),l(`mouseenter`,a,()=>t.onselect(n(i))),l(`focus`,a,()=>t.onselect(n(i))),w(`click`,a,()=>t.onselect(n(i))),C(e,a)},_=e=>{var t=ae(),a=r(t,!0),c=s(a),l=r(c,!0);o(c),o(t),v(()=>{S(t,1,`phrase ${n(d).tone??``}`,`svelte-1tlidvs`),p(a,n(i).text),p(l,n(d).label)}),C(e,t)};h(m,e=>{t.onselect?e(g):e(_,-1)}),C(e,f)},g=e=>{var t=oe(),a=r(t,!0);o(t),v(()=>p(a,n(i).text)),C(e,t)};h(f,e=>{n(i).about?e(m):e(g,-1)}),C(e,d)}),o(d),C(e,d)}),C(e,f),d()}t([`click`]);export{P as a,K as i,re as n,I as r,ce as t};