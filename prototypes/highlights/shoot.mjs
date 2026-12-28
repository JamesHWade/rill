// PROTOTYPE. Takes the pictures: the real demo app, with this folder's scripts in place of its own.
import {chromium} from 'playwright'; import fs from 'node:fs'; import path from 'node:path';
const P=process.env.P, OUT=process.env.OUT, only=process.env.ONLY; fs.mkdirSync(OUT,{recursive:true});
const read=f=>fs.readFileSync(path.join(P,f),'utf8');
const b=await chromium.launch({channel:'chrome',headless:true});
async function open({width,height,dark,touch}) {
  const c=await b.newContext({viewport:{width,height},deviceScaleFactor:2,reducedMotion:'reduce',colorScheme:dark?'dark':'light',hasTouch:!!touch,isMobile:!!touch});
  const p=await c.newPage(); p.on('pageerror',e=>console.log('ERR',e.message));
  await p.route(/\/(notes|passage)\.js/, r=>r.fulfill({contentType:'text/javascript',body:r.request().url().includes('notes')?(touch?'window.TOUCH=true;':'')+read('prototype.js'):''}));
  await p.goto(process.env.URL); 
  const btn=p.locator('.pick button, button').filter({hasText:'Start from this passage'}).first();
  await btn.waitFor({state:'attached'});
  await p.evaluate(()=>{ window.rillStartAtPassage??=(b,o)=>o(); window.rillOpensAtPassage??=()=>false; window.rillForgetPassage??=()=>{}; window.rillShowPassage??=()=>{}; });
  await btn.evaluate(e=>e.click()); await p.locator('#reader-document').waitFor({state:'attached'}); await p.waitForTimeout(900);
  await p.addStyleTag({content:read('prototype.css')}); await p.addScriptTag({content:read('story.js')});
  await p.evaluate(()=>{
    const icon=document.querySelector('.story-notes-toggle svg').outerHTML;
    const nav=document.querySelector('.library-views [data-rill-page=newsletter]');
    const item=nav.cloneNode(true); item.dataset.rillPage='highlights'; item.classList.remove('is-active'); item.innerHTML=icon+'<span>Highlights</span>'; item.removeAttribute('aria-current'); nav.after(item);
    const h=document.querySelector('.article-header');
    h.innerHTML=`<p class="article-source"><span class="source-mark" style="--source-hue:42" aria-hidden="true">LK</span><a href="#">${STORY.source}</a></p><h1>${STORY.title}</h1><div class="article-byline"><span>${STORY.author}</span><span>2d</span><span>2 min read</span></div><div class="article-copy-status"><strong>Full article</strong></div>`;
    const a=document.getElementById('reader-document'); const f=a.querySelector('.article-footer');
    [...a.childNodes].forEach(n=>n!==f&&n.remove()); f.insertAdjacentHTML('beforebegin',storyHtml());
    const t=document.querySelector('.story-notes-toggle'); t.hidden=false; t.title='Show or hide notes and highlights'; t.onclick=()=>proto.toggle();
    proto.start({rills:STORY.rills,mine:STORY.mine});
  });
  await p.waitForTimeout(200);
  return p;
}
async function list(p,html) {
  await p.evaluate(()=>window.rillShowNewsletter()); await p.locator('#rill-newsletter .newsletter-masthead').waitFor(); await p.waitForTimeout(700);
  await p.evaluate(html=>{
    document.querySelector('#rill-newsletter').innerHTML=window[html]();
    const css=document.createElement('style'); css.textContent='.library-views .feed-link[data-rill-page]:not([data-rill-page=highlights]){background:none!important;color:var(--sidebar-copy)!important;font-weight:400!important}.library-views .feed-link[data-rill-page=highlights]{background:var(--sidebar-active);color:var(--green-deep);font-weight:700}'; document.head.append(css);
    css.textContent+='.compact-navigation [data-rill-nav=newsletter]{background:none!important;color:var(--muted)!important;font-weight:400!important}.compact-navigation [data-rill-nav=newsletter] :is(span,svg){font-weight:400!important}.compact-navigation [data-rill-nav=library]{color:var(--green-deep);background:var(--green-soft);font-weight:700}';
    document.querySelector('.reader-scroll').scrollTop=0;
  },html); await p.waitForTimeout(250);
}
const shots={
  async select(){ const p=await open({width:1440,height:860}); await p.evaluate(()=>{proto.select('It was meant to get you to the one moment where you had to pay attention');}); await p.waitForTimeout(400); return p; },
  async read(){ const p=await open({width:1440,height:860}); await p.evaluate(()=>{window.SHOW_ACTIONS=true;proto.draw();}); return p; },
  async write(){ const p=await open({width:1440,height:940}); await p.evaluate(()=>{proto.select('It was meant to get you to the one moment where you had to pay attention');proto.add(true);proto.type('Good docs do this. They get you to the decision and stop.');}); return p; },
  async mark(){ const p=await open({width:1440,height:860}); await p.evaluate(()=>proto.menuFor(1)); return p; },
  async undo(){ const p=await open({width:1440,height:860}); await p.evaluate(()=>{window.HOLD_NOTICE=true;proto.remove(0);}); return p; },
  async fail(){ const p=await open({width:1440,height:940}); await p.evaluate(()=>{proto.select('It was meant to get you to the one moment where you had to pay attention');proto.add(true);proto.type('Good docs do this. They get you to the decision and stop.');proto.fail(true);proto.save();}); return p; },
  async changed(){ const p=await open({width:1440,height:860}); await p.evaluate(()=>{proto.start({rills:STORY.rills,mine:[STORY.mine[1]]});document.querySelector('.article-header').insertAdjacentHTML('beforeend','<p class="copy-highlights">This story has changed. One of your highlights isn’t in the new text. <button type="button">Show the copy you highlighted</button></p>');proto.draw();}); return p; },
  async dark(){ const p=await open({width:1440,height:860,dark:true}); await p.evaluate(()=>{window.SHOW_ACTIONS=true;proto.draw();}); return p; },
  async list(){ const p=await open({width:1440,height:860}); await list(p,'listHtml'); return p; },
  async empty(){ const p=await open({width:1440,height:860}); await list(p,'emptyHtml'); return p; },
  async 'phone-select'(){ const p=await open({width:390,height:800,touch:true}); await p.evaluate(()=>{document.querySelector('.reader-scroll').scrollTop=520;proto.select('It was meant to get you to the one moment where you had to pay attention');}); await p.waitForTimeout(500); return p; },
  async 'phone-read'(){ const p=await open({width:390,height:800,touch:true}); await p.evaluate(()=>{window.SHOW_ACTIONS=true;proto.draw();document.querySelector('.reader-scroll').scrollTop=430;}); await p.waitForTimeout(300); return p; },
  async 'phone-list'(){ const p=await open({width:390,height:800,touch:true}); await list(p,'listHtml'); return p; }
};
await Promise.all(Object.entries(shots).filter(([n])=>!only||only.split(',').includes(n)).map(async([n,f])=>{ try{ const p=await f(); await p.evaluate(()=>{const a=document.activeElement; if(a&&!a.matches('textarea'))a.blur();}); await p.waitForTimeout(250); await p.screenshot({path:path.join(OUT,n+'.png')}); await p.context().close(); console.log(n,'ok'); }catch(e){console.log(n,'FAILED',e.message.split('\n')[0]);} }));
await b.close();
