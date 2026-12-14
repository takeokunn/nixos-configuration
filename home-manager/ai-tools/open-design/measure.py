import argparse
import json
import os
from pathlib import Path

from playwright.sync_api import sync_playwright

parser = argparse.ArgumentParser()
parser.add_argument("html", type=Path)
parser.add_argument("screenshot", type=Path)
args = parser.parse_args()

with sync_playwright() as playwright:
    browser = playwright.chromium.launch(channel="chrome", headless=True)
    page = browser.new_page(viewport={"width": 1440, "height": 900}, color_scheme="light")
    page.clock.set_fixed_time("2026-12-14T00:00:00Z")
    errors = []
    page.on("console", lambda message: errors.append(message.text) if message.type == "error" else None)
    page.goto(args.html.resolve(strict=True).as_uri(), wait_until="networkidle")
    page.screenshot(path=str(args.screenshot))
    layout = page.evaluate('''() => {
      const clip = (r, e) => {
        let x1=Math.max(0,r.left), y1=Math.max(0,r.top), x2=Math.min(innerWidth,r.right), y2=Math.min(innerHeight,r.bottom);
        for (let p=e; p; p=p.parentElement) {
          const s=getComputedStyle(p), b=p.getBoundingClientRect();
          if (s.overflowX !== 'visible') {x1=Math.max(x1,b.left); x2=Math.min(x2,b.right)}
          if (s.overflowY !== 'visible') {y1=Math.max(y1,b.top); y2=Math.min(y2,b.bottom)}
        }
        return {left:x1,top:y1,right:x2,bottom:y2};
      };
      const items=[];
      const walker=document.createTreeWalker(document.body,NodeFilter.SHOW_TEXT);
      while(walker.nextNode()) {
        const node=walker.currentNode, e=node.parentElement, s=getComputedStyle(e);
        if (!node.textContent.trim() || s.visibility==='hidden' || s.display==='none') continue;
        const r=document.createRange(); r.selectNodeContents(node);
        for(const box of r.getClientRects()) {const b=clip(box,e); if(b.right-b.left>2 && b.bottom-b.top>2) items.push({e,b,label:node.textContent.trim().slice(0,30)});}
      }
      for(const e of document.querySelectorAll('img,svg,canvas')) {
        if(e.closest('svg') && e.tagName.toLowerCase()!=='svg') continue;
        const s=getComputedStyle(e); if(s.visibility==='hidden'||s.display==='none') continue;
        const b=clip(e.getBoundingClientRect(),e); if(b.right-b.left>2&&b.bottom-b.top>2) items.push({e,b,label:e.tagName});
      }
      const pairs=[];
      for(let i=0;i<items.length;i++) for(let j=i+1;j<items.length;j++) {
        const a=items[i],c=items[j]; if(a.e===c.e||a.e.contains(c.e)||c.e.contains(a.e)) continue;
        if(Math.min(a.b.right,c.b.right)-Math.max(a.b.left,c.b.left)>0 && Math.min(a.b.bottom,c.b.bottom)-Math.max(a.b.top,c.b.top)>0) pairs.push([a.label,c.label]);
      }
      const clipped=[...document.querySelectorAll('body *')].filter(e=>{const s=getComputedStyle(e);return e.children.length===0 && e.textContent.trim() && e.scrollWidth>e.clientWidth+1 && (s.overflow!=='visible'||s.textOverflow==='ellipsis')}).length;
      return {overlaps:pairs.length,pairs,clipped,hOverflow:document.documentElement.scrollWidth>innerWidth};
    }''')
    page.add_script_tag(path=os.environ["OPEN_DESIGN_AXE"])
    axe = page.evaluate("async () => (await axe.run(document, {runOnly:{type:'tag',values:['wcag2a','wcag2aa','wcag21a','wcag21aa','wcag22aa']}})).violations.map(v=>({id:v.id,impact:v.impact,nodes:v.nodes.length}))")
    browser.close()
    print(json.dumps({**layout, "axe": axe, "consoleErrors": len(errors)}, ensure_ascii=False, indent=2))
