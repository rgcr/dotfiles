// Rounded local window search. HTML stays local; messages select known window IDs.
const html = String.raw`<!doctype html><html><head><meta charset="utf-8"><style>
*{box-sizing:border-box}html,body{margin:0;background:transparent;color:#edf0f7;font-family:-apple-system,BlinkMacSystemFont,sans-serif;font-size:13px}
body{height:100vh}main{height:100%;display:flex;flex-direction:column;background:#20232b;overflow:hidden}
header{display:flex;flex-shrink:0;align-items:center;gap:12px;padding:19px 20px;border-bottom:1px solid #ffffff0c}
.search-icon{width:16px;height:16px;border:1.7px solid #9ba6bb;border-radius:50%;position:relative;margin-right:3px}.search-icon:after{content:'';position:absolute;width:6px;height:1.7px;background:#9ba6bb;right:-5px;bottom:-2px;transform:rotate(45deg)}
input{flex:1;min-width:0;background:none;border:0;outline:none;font:400 17px -apple-system;color:#f4f6fb}input::placeholder{color:#8791a4}
kbd{font:10px -apple-system;color:#a5aec0;border:1px solid #ffffff1b;border-radius:5px;padding:3px 5px}
#list{flex:1;min-height:0;overflow-y:auto;padding:6px 8px}.group{padding:9px 12px 5px;color:#8d98ad;font-size:10px;font-weight:600;letter-spacing:.08em;text-transform:uppercase}
.row{display:flex;width:100%;align-items:center;gap:12px;padding:10px 12px;border:0;border-radius:10px;background:none;color:inherit;text-align:left;cursor:pointer}
.row.selected{background:#749cf526}.row img{width:32px;height:32px;object-fit:contain}.copy{flex:1;min-width:0}.app{font-size:13px;font-weight:600}.title{font-size:12px;color:#a0aabd;margin-top:3px;white-space:nowrap;overflow:hidden;text-overflow:ellipsis}.row.selected .title{color:#bbc9e4}
.empty{padding:70px 15px;text-align:center;color:#8d98ad}footer{flex-shrink:0;border-top:1px solid #ffffff0c;display:flex;justify-content:space-between;align-items:center;padding:11px 20px;color:#8d98ad;font-size:11px}.keys{display:flex;gap:8px;align-items:center}
</style></head><body><main><header><span class="search-icon"></span><input id="query" placeholder="Find a window…" autocomplete="off" spellcheck="false" aria-label="Search windows"><kbd>ESC</kbd></header><div id="list" role="listbox" aria-label="Windows"></div><footer><span id="count"></span><span class="keys"><kbd>↑ ↓</kbd> navigate <kbd>↵</kbd> switch</span></footer></main><script>
let all=[],filtered=[],selected=0;
const query=document.getElementById('query'),list=document.getElementById('list');
const send=value=>window.webkit.messageHandlers.windowPicker.postMessage(value);
function pick(){if(filtered[selected])send({id:filtered[selected].windowID});}
function render(){
 list.replaceChildren();let group=null;
 filtered.forEach((item,index)=>{
  const label=item.currentDesktop?'Current desktop':'Other windows';
  if(label!==group){group=label;const heading=document.createElement('div');heading.className='group';heading.textContent=label;list.append(heading);}
  const row=document.createElement('button');row.type='button';row.tabIndex=-1;row.className='row'+(index===selected?' selected':'');row.setAttribute('role','option');row.setAttribute('aria-selected',String(index===selected));
  const icon=document.createElement('img');icon.src=item.icon;icon.alt='';
  const copy=document.createElement('div');copy.className='copy';
  const app=document.createElement('div');app.className='app';app.textContent=item.text;
  const title=document.createElement('div');title.className='title';title.textContent=item.subText||'Untitled window';
  copy.append(app,title);row.append(icon,copy);row.onclick=()=>send({id:item.windowID});list.append(row);
 });
 if(!filtered.length){const empty=document.createElement('div');empty.className='empty';empty.textContent='No matching windows';list.append(empty);}
 document.getElementById('count').textContent=filtered.length+' window'+(filtered.length===1?'':'s');
 const active=list.querySelector('.selected');if(active)active.scrollIntoView({block:'nearest'});
}
query.oninput=()=>{const terms=query.value.toLowerCase().trim().split(/\s+/);filtered=all.filter(x=>terms.every(t=>(x.text+' '+x.subText).toLowerCase().includes(t)));selected=0;render();};
document.onkeydown=e=>{
 if(e.key==='Escape'){e.preventDefault();send({cancel:true});}
 else if(e.key==='Enter'){e.preventDefault();pick();}
 else if(e.key==='ArrowDown'||e.key==='ArrowUp'||e.key==='Tab'){
  e.preventDefault();if(filtered.length){const step=e.key==='ArrowUp'||(e.key==='Tab'&&e.shiftKey)?-1:1;selected=(selected+step+filtered.length)%filtered.length;render();}
 }
};
window.setWindows=items=>{all=items;filtered=items;selected=0;query.value='';render();query.focus();};
</script></body></html>`;

module.exports.create = function (onChoose) {
  const picker = { visible: false, view: null, web: null };

  picker.hide = function (restore) {
    this.visible = false;
    // Destroying the window also releases its webview and callbacks.
    this.view?.destroy();
    this.view = this.web = null;
    if (restore && this.previous) {
      const previous = hs.window.forID(this.previous.id);
      if (previous?.pid === this.previous.pid) {
        previous.application?.activate(false);
        previous.raise();
        previous.focus();
      }
    }
  };

  picker.show = function (choices) {
    this.hide(false);
    this.previous = hs.window.focusedWindow();
    const frame = (this.previous?.screen || hs.screen.main()).frame;
    const width = Math.min(540, frame.w - 30);
    const height = Math.min(545, frame.h - 30);
    const byID = new Map(choices.map(choice => [choice.windowID, choice]));
    const items = choices.map(({ window, ...item }) => item);

    // Create the view on the active screen each time; v2 windows have fixed frames.
    // Beta 9's borderless windows cannot receive keyboard focus.
    const web = hs.ui.webview().contentBackground(false);
    this.web = web;
    this.view = hs.ui.window({
      x: frame.x + (frame.w - width) / 2,
      y: frame.y + Math.max(15, (frame.h - height) * 0.5),
      w: width, h: height,
    }).titled(true).windowTitle("Find a window").miniaturizable(false)
      .allowResize(false).backgroundColor("#20232b")
      .level("floating").behavior("moveToActiveSpace").webview(web);
    this.view.onHide(() => { if (this.visible) this.hide(true); });
    web.onMessage("windowPicker", body => {
      if (!this.visible || this.web !== web || !body) return;
      if (body.cancel) { this.hide(true); return; }
      const choice = byID.get(body.id);
      if (choice) { this.hide(false); onChoose(choice); }
    });
    // Ignore delayed callbacks from a previous picker window.
    web.onLoadChange(loading => {
      if (!loading && this.visible && this.web === web) {
        web.execJS("window.setWindows(" + JSON.stringify(items) + ")");
      }
    });
    web.loadHTML(html);
    this.visible = true;
    this.view.show();
    // Show the native window first, then explicitly bring the app forward.
    hs.application.matchingBundleID(hs.appinfo.bundleIdentifier)?.setFrontmost(false);
  };

  picker.destroy = function () { this.hide(false); };
  return picker;
};
