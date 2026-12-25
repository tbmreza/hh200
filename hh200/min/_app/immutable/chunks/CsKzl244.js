import{C as e,D as t,E as n,H as r,K as i,L as a,N as o,O as s,R as c,S as l,T as u,U as d,V as f,X as p,Z as m,_ as h,b as g,f as _,g as v,i as y,l as b,o as x,q as S,v as C,w,x as T,y as E,z as D}from"./C0tiiOHB.js";import{n as O}from"./BuFlayix.js";import"./xihTtKlq.js";import{f as k,l as A,n as j,o as M,r as N}from"./xvQ9YDkW.js";function P(e,t){throw new O(e,t)}function F(e){return e.replaceAll(`&`,`&amp;`).replaceAll(`<`,`&lt;`).replaceAll(`>`,`&gt;`).replaceAll(`"`,`&quot;`).replaceAll(`'`,`&#39;`)}function I(e){if(!e)return``;try{let t=atob(e),n=Uint8Array.from(t,e=>e.charCodeAt(0));return new TextDecoder(`utf-8`,{fatal:!1}).decode(n)}catch{return e}}function L(e){return e==null?`N/A`:new Date(e*1e3).toLocaleString()}function R(e){return e.length===0?``:`<div class="headers">${e.map(e=>`<div class="header"><span class="dir">${F(e.direction)}</span><strong>${F(e.name)}:</strong> ${F(e.value)}</div>`).join(`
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
</html>`}function U(e){let{question:t,run:n}=e,r=k(e),i=M(e),a=(t?.asked??[]).map(e=>`<blockquote>${e.map(e=>e.about?`<b>${F(e.text)}</b>`:F(e.text)).join(``)}</blockquote>`).join(`
`),o=(t?.asked??[]).flat(),s=(t?.lines??[]).map(e=>{let t=o.filter(t=>t.about?.includes(e.name)).map(e=>e.text).join(`, `),{agreement:n}=e,r=e.difference===`same`?`The same`:N(e)&&n?`Agreed${n.by?` by ${n.by}`:``}, ${n.at}`:`Not agreed`;return`<tr><td>${F(t||`Not in the question`)}</td><td>${F(j(e))}</td><td>${F(r)}</td></tr>`}).join(`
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
</html>`}var W=e=>e.trim().replace(/[^\w.-]+/g,`_`)||`run`;function G(e){q(U(e),`${W(e.question?.title??e.run.name)}-${e.run.id}.html`)}function K(e,t=`run.html`){q(H(e),t)}function q(e,t){let n=new Blob([e],{type:`text/html`}),r=URL.createObjectURL(n),i=document.createElement(`a`);i.href=r,i.download=t,document.body.appendChild(i),i.click(),i.remove(),URL.revokeObjectURL(r)}var J=e(`<line class="cross svelte-e96e5z"></line><circle r="4" class="svelte-e96e5z"></circle>`,1),Y=l(`<tr><td class="svelte-e96e5z"> </td><td class="svelte-e96e5z"> </td><td class="svelte-e96e5z"> </td></tr>`),ee=l(`<figure class="svelte-e96e5z"><figcaption class="svelte-e96e5z"><strong class="svelte-e96e5z">Users started</strong> <span><i class="due svelte-e96e5z"></i>Due</span> <span><i class="started svelte-e96e5z"></i>Started</span> <output class="svelte-e96e5z"><!></output></figcaption> <svg role="img" aria-label="Users due and users started over time" class="svelte-e96e5z"><line class="grid svelte-e96e5z"></line><line class="grid svelte-e96e5z"></line><text text-anchor="end" class="svelte-e96e5z"> </text><text text-anchor="end" class="svelte-e96e5z">0</text><text class="svelte-e96e5z">0 s</text><text text-anchor="end" class="svelte-e96e5z"> </text><path class="started svelte-e96e5z"></path><path class="due svelte-e96e5z"></path><!></svg> <details class="svelte-e96e5z"><summary class="svelte-e96e5z">As a table</summary> <table><thead><tr><th class="svelte-e96e5z">Time</th><th class="svelte-e96e5z">Due</th><th class="svelte-e96e5z">Started</th></tr></thead><tbody></tbody></table></details></figure>`);function X(e,l){S(l,!0);let u=r(640),h={top:12,right:12,bottom:26,left:48},_=d(()=>l.starts.at(-1)?.[0]??1),y=d(()=>Math.max(1,...l.starts.map(([,e])=>e))),O=e=>h.left+e/s(_)*(s(u)-h.left-h.right),k=e=>h.top+(1-e/s(y))*(190-h.top-h.bottom),A=e=>l.starts.map((t,n)=>`${n===0?`M`:`L`}${O(t[0])} ${k(t[e])}`).join(` `),j=e=>`${e<10?e.toFixed(1):Math.round(e)} s`,M=r(null),N=d(()=>s(M)===null?null:l.starts[s(M)]);function P(e){let t=e.currentTarget.getBoundingClientRect(),n=((e.clientX-t.left)/t.width*s(u)-h.left)/(s(u)-h.left-h.right)*s(_);f(M,Math.min(l.starts.length-1,Math.max(0,Math.round(n/s(_)*(l.starts.length-1)))),!0)}var F=T(),I=c(F),L=e=>{var r=ee(),i=a(r),S=D(a(i),6),T=a(S),F=e=>{var t=w();o((e,n,r)=>E(t,`${e??``}: ${n??``} due, ${r??``} started`),[()=>j(s(N)[0]),()=>s(N)[1].toLocaleString(`en`),()=>s(N)[2].toLocaleString(`en`)]),g(e,t)};C(T,e=>{s(N)&&e(F)}),p(S),p(i);var I=D(i,2),L=a(I),R=D(L),z=D(R),B=a(z,!0);p(z);var V=D(z),H=D(V);b(H,`y`,184);var U=D(H);b(U,`y`,184);var W=a(U,!0);p(U);var G=D(U),K=D(G),q=D(K),X=e=>{var t=J(),n=c(t),r=D(n);o((e,t,i,a,o)=>{b(n,`x1`,e),b(n,`x2`,t),b(n,`y1`,h.top),b(n,`y2`,i),b(r,`cx`,a),b(r,`cy`,o)},[()=>O(s(N)[0]),()=>O(s(N)[0]),()=>k(0),()=>O(s(N)[0]),()=>k(s(N)[2])]),g(e,t)};C(q,e=>{s(N)&&e(X)}),p(I);var Z=D(I,2),Q=D(a(Z),2),$=D(a(Q));v($,21,()=>l.starts.filter((e,t)=>t%4==0),([e,t,n])=>e,(e,t)=>{var n=d(()=>m(s(t),3));let r=()=>s(n)[0],i=()=>s(n)[1],c=()=>s(n)[2];var l=Y(),u=a(l),f=a(u,!0);p(u);var h=D(u),_=a(h,!0);p(h);var v=D(h),y=a(v,!0);p(v),p(l),o((e,t,n)=>{E(f,e),E(_,t),E(y,n)},[()=>j(r()),()=>i().toLocaleString(`en`),()=>c().toLocaleString(`en`)]),g(e,l)}),p($),p(Q),p(Z),p(r),o((e,t,n,r,i,a,o,c,l,d,f,p)=>{b(I,`viewBox`,`0 0 ${s(u)??``} 190`),b(L,`x1`,h.left),b(L,`x2`,s(u)-h.right),b(L,`y1`,e),b(L,`y2`,t),b(R,`x1`,h.left),b(R,`x2`,s(u)-h.right),b(R,`y1`,n),b(R,`y2`,r),b(z,`x`,h.left-8),b(z,`y`,i),E(B,a),b(V,`x`,h.left-8),b(V,`y`,o),b(H,`x`,c),b(U,`x`,l),E(W,d),b(G,`d`,f),b(K,`d`,p)},[()=>k(s(y)),()=>k(s(y)),()=>k(0),()=>k(0),()=>k(s(y))+4,()=>s(y).toLocaleString(`en`),()=>k(0)+4,()=>O(0),()=>O(s(_)),()=>j(s(_)),()=>A(2),()=>A(1)]),n(`pointermove`,I,P),t(`pointerleave`,I,()=>f(M,null)),x(r,`clientWidth`,e=>f(u,e)),g(e,r)};C(I,e=>{l.starts.length>0&&e(L)}),g(e,F),i()}u([`pointermove`]);var Z=l(`<tr><td class="svelte-i1tke8"><code> </code></td><td class="svelte-i1tke8"> </td><td> </td></tr>`),Q=l(`<p class="untested svelte-i1tke8"><strong>Not shown:</strong> </p>`),$=l(`<button class="button svelte-i1tke8" type="button">Download the answer</button>`),te=l(`<table class="svelte-i1tke8"><thead><tr><th class="svelte-i1tke8">Check</th><th class="svelte-i1tke8">What happened</th><th class="svelte-i1tke8">Result</th></tr></thead><tbody><!><tr><td class="svelte-i1tke8">Users started on time</td><td class="svelte-i1tke8"> </td><td> </td></tr></tbody></table> <!> <!> <!>`,1),ne=l(`<section class="card"><div><h2 class="svelte-i1tke8"> </h2> <p class="svelte-i1tke8"> </p></div> <!></section>`);function re(e,t){S(t,!0);let r=d(()=>k(t.answer)),l=d(()=>M(t.answer)),u=d(()=>t.answer.verdict?`Latest ${Math.ceil(t.answer.verdict.latestMs).toLocaleString(`en`)} ms late`:``),f=d(()=>t.answer.verdict?.outcome===`inconclusive`);var m=ne(),h=a(m),y=a(h),b=a(y,!0);p(y);var x=D(y,2),w=a(x,!0);p(x),p(h);var T=D(h,2),O=e=>{var r=te(),i=c(r),d=D(a(i)),m=a(d);v(m,17,()=>t.answer.verdict.checks,e=>e.line,(e,t)=>{var n=Z(),r=a(n),i=a(r),c=a(i,!0);p(i),p(r);var l=D(r),u=a(l,!0);p(l);var d=D(l);let m;var h=a(d,!0);p(d),p(n),o(()=>{E(c,s(t).line),E(u,s(t).measured),m=_(d,1,`svelte-i1tke8`,null,m,{broken:!s(t).holds}),E(h,s(t).holds?s(f)?`Holds, but proves nothing`:`Holds`:`Broken`)}),g(e,n)});var h=D(m),y=D(a(h)),b=a(y,!0);p(y);var x=D(y);let S;var w=a(x,!0);p(x),p(h),p(d),p(i);var T=D(i,2),O=e=>{var t=Q(),n=D(a(t));p(t),o(()=>E(n,` ${s(l)??``}`)),g(e,t)};C(T,e=>{s(l)&&e(O)});var k=D(T,2);X(k,{get starts(){return t.answer.verdict.starts}});var A=D(k,2),j=e=>{var r=$();n(`click`,r,()=>G(t.answer)),g(e,r)};C(A,e=>{t.answer.question&&e(j)}),o(()=>{E(b,s(u)),S=_(x,1,`svelte-i1tke8`,null,S,{broken:t.answer.verdict.latestMs>100}),E(w,t.answer.verdict.latestMs>100?`Too late for a fair test`:`Fair test`)}),g(e,r)};C(T,e=>{t.answer.verdict&&e(O)}),p(m),o(()=>{_(h,1,`headline ${s(r).tone??``}`,`svelte-i1tke8`),E(b,s(r).headline),E(w,s(r).detail)}),g(e,m),i()}u([`click`]);var ie=l(`<button type="button"> <small class="svelte-1tlidvs"> </small></button>`),ae=l(`<span> <small class="svelte-1tlidvs"> </small></span>`),oe=l(`<span> </span>`),se=l(`<blockquote class="svelte-1tlidvs"></blockquote>`);function ce(e,r){S(r,!0);let l=y(r,`selected`,3,null);var u=T();v(c(u),17,()=>r.reading.asked,h,(e,i)=>{var u=se();v(u,21,()=>s(i),h,(e,i)=>{var u=T(),f=c(u),m=e=>{let u=d(()=>A(s(i),r.reading.lines));var f=T(),m=c(f),h=e=>{var c=ie(),d=a(c,!0),f=D(d),m=a(f,!0);p(f),p(c),o(()=>{_(c,1,`phrase ${s(u).tone??``}`,`svelte-1tlidvs`),b(c,`aria-pressed`,l()===s(i)),E(d,s(i).text),E(m,s(u).label)}),t(`mouseenter`,c,()=>r.onhover?.(s(i))),t(`mouseleave`,c,()=>r.onhover?.(null)),t(`focus`,c,()=>r.onselect(s(i))),n(`click`,c,()=>r.onselect(s(i))),g(e,c)},v=e=>{var t=ae(),n=a(t,!0),r=D(n),c=a(r,!0);p(r),p(t),o(()=>{_(t,1,`phrase ${s(u).tone??``}`,`svelte-1tlidvs`),E(n,s(i).text),E(c,s(u).label)}),g(e,t)};C(m,e=>{r.onselect?e(h):e(v,-1)}),g(e,f)},h=e=>{var t=oe(),n=a(t,!0);p(t),o(()=>E(n,s(i).text)),g(e,t)};C(f,e=>{s(i).about?e(m):e(h,-1)}),g(e,u)}),p(u),g(e,u)}),g(e,u),i()}u([`click`]);export{P as a,K as i,re as n,I as r,ce as t};