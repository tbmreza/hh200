import{D as e,G as t,H as n,I as r,J as i,K as a,L as o,M as s,R as c,Y as l,Z as u,_ as d,d as f,h as p,l as m,v as h,x as g,y as _}from"../chunks/rLUcIwxT.js";import"../chunks/xihTtKlq.js";import{r as v}from"../chunks/zrYNwq1O.js";import{d as y,i as b,p as x,t as S}from"../chunks/DAAD0Flh.js";var C=u({load:()=>w,prerender:()=>!1});async function w({fetch:e}){return v(e)}var T=g(`<p class="note svelte-1uha8ag" role="status">There are too many folders here to search them all. Start <code>hh200 browse</code> closer to your documents,
		or set <code>HH200_SCRIPT_ROOT</code>.</p>`),E=g(`<section class="card"><h2>No questions yet</h2> <p>A question is a Markdown file ending in <code>.hhs.md</code>: the words of whoever asked, and the script that
			tests them.</p> <pre class="svelte-1uha8ag"></pre></section>`),D=g(`<span> </span> <small class="svelte-1uha8ag"> </small>`,1),O=g(`<span class="answer svelte-1uha8ag">Not run yet</span>`),k=g(`<tr class="svelte-1uha8ag"><td class="svelte-1uha8ag"><a class="svelte-1uha8ag"> </a> <small class="svelte-1uha8ag"> </small></td><td class="svelte-1uha8ag"> </td><td class="svelte-1uha8ag"><!></td><td class="svelte-1uha8ag"> </td></tr>`),A=g(`<div class="table-wrap svelte-1uha8ag"><table class="svelte-1uha8ag"><thead><tr><th class="svelte-1uha8ag">What was asked</th><th class="svelte-1uha8ag">What we test</th><th class="svelte-1uha8ag">Latest answer</th><th class="svelte-1uha8ag">Runs</th></tr></thead><tbody class="svelte-1uha8ag"></tbody></table></div>`),j=g(`<h1 class="svelte-1uha8ag">Questions</h1> <p class="intro svelte-1uha8ag">One row for each <code>.hhs.md</code> file in <code> </code>, with the answer its latest run gave.</p> <!> <!>`,1);function M(u,g){a(g,!0);let v=e=>e.lines.filter(e=>e.name===`users`||e.name===`within`).map(b).join(` `);var C=j(),w=c(o(C),2),M=c(r(w),3),N=r(M,!0);l(M),i(),l(w);var P=c(w,2),F=e=>{_(e,T())};d(P,e=>{g.data.complete||e(F)});var I=c(P,2),L=e=>{var t=E(),n=c(r(t),4);n.textContent=`# Can checkout take payday?

> It has to [work](#failed,p95) for [1,200 users](#users) [at the same time](#within).

\`\`\`hhs
[Load]
users: 1200
within: 10s

[Specs]
p95 <= 1s

POST http://localhost:8080/orders
{ "item": "mug" }
\`\`\``,l(t),_(e,t)},R=t=>{var i=A(),a=r(i),u=c(r(a));p(u,21,()=>g.data.questions,e=>e.path,(t,i)=>{let a=n(()=>e(i).runs[0]),u=n(()=>e(a)&&x(e(a)));var p=k(),g=r(p),b=r(g),C=r(b,!0);l(b);var w=c(b,2),T=r(w,!0);l(w),l(g);var E=c(g),A=r(E,!0);l(E);var j=c(E),M=r(j),N=t=>{var n=D(),i=o(n),d=r(i,!0);l(i);var p=c(i,2),m=r(p);l(p),s(t=>{f(i,1,`answer ${e(u).tone??``}`,`svelte-1uha8ag`),h(d,e(u).headline),h(m,`${t??``}${e(a).sameScript?``:`, before the document changed`}`)},[()=>new Date(e(a).run.started_at*1e3).toLocaleString()]),_(t,n)},P=e=>{_(e,O())};d(M,t=>{e(a)&&e(u)?t(N):t(P,-1)}),l(j);var F=c(j),I=r(F,!0);l(F),l(p),s((t,n,r)=>{m(b,`href`,t),h(C,e(i).title),h(T,n),h(A,r),h(I,e(i).runCount)},[()=>y(e(i).path),()=>S(e(i))||e(i).path,()=>e(i).error?`Can’t be read: open it to see why`:v(e(i))||`Runs once`]),_(t,p)}),l(u),l(a),l(i),_(t,i)};d(I,e=>{g.data.questions.length===0?e(L):e(R,-1)}),s(()=>h(N,g.data.root)),_(u,C),t()}export{M as component,C as universal};