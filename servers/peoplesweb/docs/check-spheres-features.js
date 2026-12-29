const {chromium}=require('playwright');(async()=>{const b=await chromium.launch();
async function lab(u){const p=await b.newPage();
// No font of Google: where it answers slowly, a page is not idle for 30 s (2026-12-29); no text or count here depends on it.
await p.route(/^https:\/\/fonts\.(googleapis|gstatic)\.com\//, r => r.abort());await p.goto(u,{waitUntil:'networkidle'});await p.waitForTimeout(1500);const t=await p.evaluate(()=>document.body.innerText);await p.close();return [...new Set(t.split('\n').map(x=>x.trim()).filter(x=>x&&x.length<28&&!/\d{2}/.test(x)))];}
const base=process.argv[2];
for (const [m,s] of [['/#Guardians','/abstract/#Guardians'],['/#Friendship','/digital/#Digital-Friendship'],['/','/abstract/']]){const a=await lab(base+m),c=await lab(base+s);
console.log('==',m,'main only:',a.filter(x=>!c.includes(x)).join(' | '));console.log('==',s,'sphere only:',c.filter(x=>!a.includes(x)).join(' | '));}
await b.close();})();
