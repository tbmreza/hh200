import{E as e,F as t,G as n,I as r,J as i,L as a,V as o,W as s,X as c,_ as l,b as u,g as d,j as f,l as p,m,q as h,u as g,v as _}from"../chunks/CirjKtTc.js";import"../chunks/xihTtKlq.js";import{r as v}from"../chunks/31qh3Qrm.js";import{d as y,i as b,p as x,t as S}from"../chunks/DAAD0Flh.js";var C=c({load:()=>w,prerender:()=>!1});async function w({fetch:e}){return v(e)}var T=u(`<p class="note svelte-1uha8ag" role="status">There are too many folders here to search them all. Start <code>hh200 browse</code> closer to your documents,
		or set <code>HH200_SCRIPT_ROOT</code>.</p>`),E=u(`<section class="card"><h2>No questions yet</h2> <p>A question is a Markdown file ending in <code>.hhs.md</code>: the words of whoever asked, and the script that
			tests them.</p> <pre class="svelte-1uha8ag"></pre></section>`),D=u(`<span> </span> <small class="svelte-1uha8ag"> </small>`,1),O=u(`<span class="answer svelte-1uha8ag">Not run yet</span>`),k=u(`<tr class="svelte-1uha8ag"><td class="svelte-1uha8ag"><a class="svelte-1uha8ag"> </a> <small class="svelte-1uha8ag"> </small></td><td class="svelte-1uha8ag"> </td><td class="svelte-1uha8ag"><!></td><td class="svelte-1uha8ag"> </td></tr>`),A=u(`<div class="table-wrap svelte-1uha8ag"><table class="svelte-1uha8ag"><thead><tr><th class="svelte-1uha8ag">What was asked</th><th class="svelte-1uha8ag">What we test</th><th class="svelte-1uha8ag">Latest answer</th><th class="svelte-1uha8ag">Runs</th></tr></thead><tbody class="svelte-1uha8ag"></tbody></table></div>`),j=u(`<h1 class="svelte-1uha8ag">Questions</h1> <p class="intro svelte-1uha8ag">One row for each <code>.hhs.md</code> file in <code> </code>, with the answer its latest run gave.</p> <!> <!>`,1);function M(c,u){n(u,!0);let v=e=>e.lines.filter(e=>e.name===`users`||e.name===`within`).map(b).join(` `);var C=j(),w=a(r(C),2),M=a(t(w),3),N=t(M,!0);i(M),h(),i(w);var P=a(w,2),F=e=>{_(e,T())};d(P,e=>{u.data.complete||e(F)});var I=a(P,2),L=e=>{var n=E(),r=a(t(n),4);r.textContent=`# Can checkout take payday?

> It has to [work](#failed,p95) for [1,200 users](#users) [at the same time](#within).

\`\`\`hhs
[Load]
users: 1200
within: 10s

[Specs]
p95 <= 1s

POST http://localhost:8080/orders
{ "item": "mug" }
\`\`\``,i(n),_(e,n)},R=n=>{var s=A(),c=t(s),h=a(t(c));m(h,21,()=>u.data.questions,e=>e.path,(n,s)=>{let c=o(()=>e(s).runs[0]),u=o(()=>e(c)&&x(e(c)));var m=k(),h=t(m),b=t(h),C=t(b,!0);i(b);var w=a(b,2),T=t(w,!0);i(w),i(h);var E=a(h),A=t(E,!0);i(E);var j=a(E),M=t(j),N=n=>{var o=D(),s=r(o),d=t(s,!0);i(s);var p=a(s,2),m=t(p);i(p),f(t=>{g(s,1,`answer ${e(u).tone??``}`,`svelte-1uha8ag`),l(d,e(u).headline),l(m,`${t??``}${e(c).sameScript?``:`, before the document changed`}`)},[()=>new Date(e(c).run.started_at*1e3).toLocaleString()]),_(n,o)},P=e=>{_(e,O())};d(M,t=>{e(c)&&e(u)?t(N):t(P,-1)}),i(j);var F=a(j),I=t(F,!0);i(F),i(m),f((t,n,r)=>{p(b,`href`,t),l(C,e(s).title),l(T,n),l(A,r),l(I,e(s).runCount)},[()=>y(e(s).path),()=>S(e(s))||e(s).path,()=>e(s).error?`Can’t be read: open it to see why`:v(e(s))||`Runs once`]),_(n,m)}),i(h),i(c),i(s),_(n,s)};d(I,e=>{u.data.questions.length===0?e(L):e(R,-1)}),f(()=>l(N,u.data.root)),_(c,C),s()}export{M as component,C as universal};