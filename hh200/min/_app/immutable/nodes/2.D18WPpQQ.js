import{K as e,L as t,N as n,O as r,Q as i,R as a,S as o,U as s,X as c,Y as l,b as u,f as d,g as f,l as p,q as m,v as h,y as g,z as _}from"../chunks/C0tiiOHB.js";import"../chunks/xihTtKlq.js";import{r as v}from"../chunks/zrYNwq1O.js";import{f as y,n as b,t as x,u as S}from"../chunks/xvQ9YDkW.js";var C=i({load:()=>w,prerender:()=>!1});async function w({fetch:e}){return v(e)}var T=o(`<p class="note svelte-1uha8ag" role="status">There are too many folders here to search them all. Start <code>hh200 browse</code> closer to your documents,
		or set <code>HH200_SCRIPT_ROOT</code>.</p>`),E=o(`<section class="card"><h2>No questions yet</h2> <p>A question is a Markdown file ending in <code>.hhs.md</code>: the words of whoever asked, and the script that
			tests them.</p> <pre class="svelte-1uha8ag"></pre></section>`),D=o(`<span> </span> <small class="svelte-1uha8ag"> </small>`,1),O=o(`<span class="answer svelte-1uha8ag">Not run yet</span>`),k=o(`<tr class="svelte-1uha8ag"><td class="svelte-1uha8ag"><a class="svelte-1uha8ag"> </a> <small class="svelte-1uha8ag"> </small></td><td class="svelte-1uha8ag"> </td><td class="svelte-1uha8ag"><!></td><td class="svelte-1uha8ag"> </td></tr>`),A=o(`<div class="table-wrap svelte-1uha8ag"><table class="svelte-1uha8ag"><thead><tr><th class="svelte-1uha8ag">What was asked</th><th class="svelte-1uha8ag">What we test</th><th class="svelte-1uha8ag">Latest answer</th><th class="svelte-1uha8ag">Runs</th></tr></thead><tbody class="svelte-1uha8ag"></tbody></table></div>`),j=o(`<h1 class="svelte-1uha8ag">Questions</h1> <p class="intro svelte-1uha8ag">One row for each <code>.hhs.md</code> file in <code> </code>, with the answer its latest run gave.</p> <!> <!>`,1);function M(i,o){m(o,!0);let v=e=>e.lines.filter(e=>e.name===`users`||e.name===`within`).map(b).join(` `);var C=j(),w=_(a(C),2),M=_(t(w),3),N=t(M,!0);c(M),l(),c(w);var P=_(w,2),F=e=>{u(e,T())};h(P,e=>{o.data.complete||e(F)});var I=_(P,2),L=e=>{var n=E(),r=_(t(n),4);r.textContent=`# Can checkout take payday?

> It has to [work](#failed,p95) for [1,200 users](#users) [at the same time](#within).

\`\`\`hhs
[Load]
users: 1200
within: 10s

[Specs]
p95 <= 1s

POST http://localhost:8080/orders
{ "item": "mug" }
\`\`\``,c(n),u(e,n)},R=e=>{var i=A(),l=t(i),m=_(t(l));f(m,21,()=>o.data.questions,e=>e.path,(e,i)=>{let o=s(()=>r(i).runs[0]),l=s(()=>r(o)&&y(r(o)));var f=k(),m=t(f),b=t(m),C=t(b,!0);c(b);var w=_(b,2),T=t(w,!0);c(w),c(m);var E=_(m),A=t(E,!0);c(E);var j=_(E),M=t(j),N=e=>{var i=D(),s=a(i),f=t(s,!0);c(s);var p=_(s,2),m=t(p);c(p),n(e=>{d(s,1,`answer ${r(l).tone??``}`,`svelte-1uha8ag`),g(f,r(l).headline),g(m,`${e??``}${r(o).sameScript?``:`, before the document changed`}`)},[()=>new Date(r(o).run.started_at*1e3).toLocaleString()]),u(e,i)},P=e=>{u(e,O())};h(M,e=>{r(o)&&r(l)?e(N):e(P,-1)}),c(j);var F=_(j),I=t(F,!0);c(F),c(f),n((e,t,n)=>{p(b,`href`,e),g(C,r(i).title),g(T,t),g(A,n),g(I,r(i).runCount)},[()=>S(r(i).path),()=>x(r(i))||r(i).path,()=>r(i).error?`Can’t be read: open it to see why`:v(r(i))||`Runs once`]),u(e,f)}),c(m),c(l),c(i),u(e,i)};h(I,e=>{o.data.questions.length===0?e(L):e(R,-1)}),n(()=>g(N,o.data.root)),u(i,C),e()}export{M as component,C as universal};