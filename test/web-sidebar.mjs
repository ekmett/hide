// SPDX-FileCopyrightText: 2026 Edward Kmett
// SPDX-License-Identifier: BSD-2-Clause OR Apache-2.0
// Exercise the production read-only sidebar consumer with its bounded DOM seam.
import fs from 'node:fs';
import vm from 'node:vm';
import assert from 'node:assert/strict';
const source=fs.readFileSync('assets/web/editor.js','utf8');
const start=source.indexOf('// Complete sidebar metadata');
assert.ok(start>=0,'browser semantic sidebar consumer is present');
class Element {
  constructor(tag='div'){this.tag=tag;this.tagName=tag.toUpperCase();this.children=[];this.attributes=new Map();this.dataset={};this.events=new Map();this.hidden=false;this.inert=false;}
  setAttribute(name,value){this.attributes.set(name,String(value));}
  getAttribute(name){return this.attributes.get(name)??null;}
  removeAttribute(name){this.attributes.delete(name);}
  addEventListener(name,callback){this.events.set(name,callback);}
  append(...children){for(const child of children){child.parentElement=this;this.children.push(child);}}
  replaceChildren(...children){for(const child of this.children)child.parentElement=null;this.children=[];this.append(...children);}
  remove(){if(this.parentElement)this.parentElement.children=this.parentElement.children.filter(child=>child!==this);this.parentElement=null;}
  insertBefore(child,before){child.remove();child.parentElement=this;this.children.splice(this.children.indexOf(before),0,child);}
  contains(target){return target===this||this.children.some(child=>child.contains(target));}
  querySelectorAll(){return this.children.flatMap(child=>[...(child.getAttribute('role')==='treeitem'?[child]:[]),...child.querySelectorAll()]);}
}
const sidebarAccess=new Element(),dialogAccess=new Element(),menuAccess=new Element(),imageAccess=new Element(),sourceAccess=new Element(),sourceText=new Element('textarea'),document={activeElement:{},createElement:tag=>new Element(tag)};
const helpAnnouncements=[];
const dialogAnnouncements=[],editorInput=new Element('textarea');
const dialogFocusStatus={
 get textContent(){return dialogAnnouncements.at(-1)??'';},
 set textContent(value){dialogAnnouncements.push(value);}
};
const helpLinkStatus={
 get textContent(){return helpAnnouncements.at(-1)??'';},
 set textContent(value){helpAnnouncements.push(value);}
};
sourceAccess.append(sourceText);sourceAccess.hidden=true;
assert.match(fs.readFileSync('assets/web/index.html','utf8'),/id="semantic-sidebar"[^>]*role="tree"[^>]*aria-description="Read-only visible sidebar/);
sidebarAccess.setAttribute('role','tree');sidebarAccess.hidden=true;
assert.match(fs.readFileSync('assets/web/index.html','utf8'),/id="semantic-menu"[^>]*role="menu"/);
assert.match(fs.readFileSync('assets/web/index.html','utf8'),/id="help-link-status"[^>]*role="status"[^>]*aria-live="polite"[^>]*aria-atomic="true"/);
assert.match(fs.readFileSync('assets/web/index.html','utf8'),/id="dialog-focus-status"[^>]*role="status"[^>]*aria-live="polite"[^>]*aria-atomic="true"/);
menuAccess.setAttribute('role','menu');menuAccess.hidden=true;
const packets=[];
const context=vm.createContext({sidebarAccess,dialogAccess,dialogFocusStatus,menuAccess,imageAccess,sourceAccess,sourceText,helpLinkStatus,document,input:editorInput,status:{textContent:''},cols:80,lines:25,send:packet=>packets.push(packet)});
vm.runInContext(source.slice(start,source.indexOf('// Authorized download bytes',start)),context);
const token='a'.repeat(48),id=name=>['tree',token,name];
const root={id:['sidebar'],parent:null,role:'tree',name:'Sidebar',bounds:null,selected:false,focused:false,expanded:null,loading:false,childrenKnown:1,moreChildren:false,index:null,generation:1,level:0,posInSet:0,setSize:1};
const folder={...root,id:id('folder'),parent:root.id,role:'treeitem',name:'Files',bounds:[1,2,22,1],expanded:true,index:0,level:1,posInSet:1};
const file={...root,id:id('file'),parent:folder.id,role:'treeitem',name:'λ <script>.hs',bounds:[1,3,22,1],selected:true,index:1,level:2,posInSet:1};
const snapshot={revision:1,layout:[80,25,24,0,1,1,0],visibleStart:0,visibleCount:2,logicalRows:2,readOnly:true,nodes:[root,folder,file]};
function receive(value){context.value=value;vm.runInContext('receiveSidebar(value)',context);}
function items(){return sidebarAccess.querySelectorAll();}
function key(name){const event={key:name,preventDefault(){this.prevented=true;}};sidebarAccess.events.get('keydown')(event);return event;}
receive(snapshot);assert.equal(sidebarAccess.hidden,false);
assert.equal(items().length,2);assert.equal(items()[1].children[0].textContent,file.name);
assert.equal(items()[0].getAttribute('aria-label'),'Files');assert.equal(items()[1].getAttribute('aria-label'),file.name);
assert.equal(items()[1].parentElement.getAttribute('role'),'group');assert.equal(items()[1].parentElement.parentElement,items()[0]);
assert.equal(items()[1].getAttribute('aria-selected'),'true');assert.equal(items()[1].getAttribute('aria-level'),'2');
assert.equal(items()[0].getAttribute('aria-expanded'),'true');assert.equal(items()[1].getAttribute('aria-expanded'),null);
document.activeElement=sidebarAccess;sidebarAccess.events.get('focus')();
assert.equal(sidebarAccess.getAttribute('aria-activedescendant'),items()[1].id);
assert.equal(key('ArrowLeft').prevented,true);assert.equal(sidebarAccess.getAttribute('aria-activedescendant'),items()[0].id);
key('ArrowRight');assert.equal(sidebarAccess.getAttribute('aria-activedescendant'),items()[1].id);key('Home');key('End');
assert.equal(packets.length,0);assert.equal(items()[1].getAttribute('aria-selected'),'true'); // Local reading focus grants no selection/action.
receive({...snapshot,nodes:[root,{...folder,loading:true,moreChildren:true}, {...file,name:'replacement.hs',selected:false}]});
assert.equal(items()[1].children[0].textContent,'replacement.hs');assert.equal(items()[1].getAttribute('aria-selected'),'false');
assert.equal(items()[0].getAttribute('aria-busy'),'true'); // Same revision still replaces names/selection/privacy.
receive({...snapshot,visibleStart:1,visibleCount:1,nodes:[root,{...folder,bounds:null,loading:true,moreChildren:true}]});
assert.equal(sidebarAccess.hidden,false);assert.equal(items().length,1);
assert.equal(items()[0].getAttribute('aria-busy'),'true');assert.match(items()[0].getAttribute('aria-description'),/Children are not fully loaded/);
// A visible state row has no exported placeholder text; its offscreen parent still explains loading.
receive({...snapshot,nodes:[root]});assert.equal(sidebarAccess.hidden,true);
receive({...snapshot,nodes:[]});assert.equal(sidebarAccess.hidden,true);assert.equal(items().length,0);
receive({...snapshot,visibleStart:65535,visibleCount:1,logicalRows:65536,nodes:[root,{...folder,bounds:null},{...file,index:65535}]});
assert.equal(sidebarAccess.hidden,false);assert.equal(items().length,2); // Node and state rows share the cached row budget.
receive(snapshot);vm.runInContext('clearSidebar()',context);assert.equal(sidebarAccess.hidden,true);assert.equal(items().length,0);
for(const invalid of [
  {...snapshot,logicalRows:65537},
  {...snapshot,nodes:[root,folder,{...file,bounds:[79,3,22,1]}]},
  {...snapshot,nodes:[root,folder,{...file,name:'x'.repeat(257)}]},
  {...snapshot,nodes:[root,{...folder,parent:file.id},file]},
  {...snapshot,nodes:Array(513).fill(root)},
]){receive(snapshot);assert.throws(()=>receive(invalid),/Invalid sidebar/);assert.equal(sidebarAccess.hidden,true);assert.equal(items().length,0);}
assert.equal(packets.length,0);
// Current modal semantics reuse this production bounded DOM seam.
const dialogRoot={id:['dialog'],parent:null,role:'dialog',name:'Safe λ <script> dialog',value:null,bounds:[4,2,60,20],focused:false,checked:null,selected:null,expanded:null,multiline:false};
const field={...dialogRoot,id:['dialog','field','0'],parent:dialogRoot.id,role:'textbox',name:'Current text',value:'λ <script> value',bounds:[7,5,54,3],focused:true};
const checkbox={...field,id:['dialog','field','1'],role:'checkbox',name:'Auto indent',value:null,checked:true,focused:false,bounds:[7,9,54,1]};
const button={...field,id:['dialog','button','0'],role:'button',name:'Accept',value:null,focused:false,bounds:[30,20,10,1]};
const modal={present:true,readOnly:true,truncated:false,nodes:[dialogRoot,field,checkbox,button]};
function dialog(value){context.value=value;vm.runInContext('receiveDialog(value)',context);}
function dialogItems(){return dialogAccess.children;}
function checkCovered(covered){
 for(const region of [sourceAccess,sidebarAccess,imageAccess]){
  assert.equal(region.inert,covered);
  assert.equal(region.getAttribute('aria-hidden'),covered?'true':null);
 }
}
const priorFocus=document.activeElement;
dialog(modal);assert.equal(dialogAccess.hidden,false);assert.equal(document.activeElement,priorFocus);
assert.equal(dialogAccess.getAttribute('aria-label'),dialogRoot.name);
assert.deepEqual(dialogAnnouncements,[]);
assert.equal(dialogItems()[0].value,field.value);assert.equal(dialogItems()[0].readOnly,true);assert.equal(dialogItems()[0].tabIndex,-1);
assert.match(dialogItems()[0].getAttribute('aria-description'),/Focused in editor/);
assert.equal(dialogItems()[1].getAttribute('aria-checked'),'true');assert.equal(dialogItems()[2].getAttribute('role'),'button');
checkCovered(true);assert.equal(dialogAccess.inert,false);
dialog({...modal,nodes:[dialogRoot,{...field,value:'Replacement at same structural ID',multiline:true},checkbox,button]});
assert.equal(dialogItems()[0].value,'Replacement at same structural ID');assert.equal(dialogItems()[0].getAttribute('aria-multiline'),'true');
const readingField=dialogItems()[0];document.activeElement=readingField;
dialog({...modal,nodes:[dialogRoot,{...field,value:'Changed while reading'},checkbox,button]});
assert.equal(dialogItems()[0],readingField);assert.equal(document.activeElement,readingField);assert.equal(readingField.value,'Changed while reading');
const combo={...field,id:['dialog','field','2'],role:'combobox',name:'Encoding',value:'UTF-8',expanded:true};
const option={...field,id:['dialog','field','2','option','0'],parent:combo.id,role:'option',name:'UTF-8',value:null,selected:true,focused:false};
document.activeElement=dialogAccess;dialog({...modal,nodes:[dialogRoot,combo,option]});
const readingCombo=dialogItems()[0].children[0],comboWrapper=dialogItems()[0];document.activeElement=readingCombo;
dialog({...modal,nodes:[dialogRoot,{...combo,value:'UTF-16'}, {...option,name:'UTF-16',selected:false}]});
assert.equal(dialogItems()[0],comboWrapper);assert.equal(comboWrapper.children[0],readingCombo);assert.equal(document.activeElement,readingCombo);
assert.equal(readingCombo.value,'UTF-16');assert.equal(comboWrapper.children[1].children[0].getAttribute('aria-selected'),'false');

document.activeElement=editorInput;editorInput.events.get('focus')();
assert.equal(dialogFocusStatus.textContent,`${dialogRoot.name}: ${combo.name}`);
const sameLabel={...field,id:['dialog','field','1'],focused:false};
const twoFields=[dialogRoot,field,sameLabel,{...button,value:'private button value'}];
dialog({...modal,nodes:twoFields});
assert.equal(dialogFocusStatus.textContent,`${dialogRoot.name}: ${field.name} (1 of 2)`);
const announcementsBeforeTyping=dialogAnnouncements.length;
dialog({...modal,nodes:[dialogRoot,{...field,value:'private text while typing'},sameLabel,button]});
assert.equal(dialogAnnouncements.length,announcementsBeforeTyping);
dialog({...modal,nodes:[dialogRoot,{...field,focused:false},{...sameLabel,focused:true},button]});
assert.equal(dialogFocusStatus.textContent,`${dialogRoot.name}: ${field.name} (2 of 2)`);
dialog({...modal,nodes:[dialogRoot,{...field,focused:false},sameLabel,{...button,value:'private button value',focused:true}]});
assert.equal(dialogFocusStatus.textContent,`${dialogRoot.name}: ${button.name}`);
document.activeElement=dialogAccess;editorInput.events.get('blur')();
assert.equal(dialogFocusStatus.textContent,'');
dialog(modal);assert.equal(dialogFocusStatus.textContent,'');
document.activeElement=editorInput;editorInput.events.get('focus')();
assert.equal(dialogFocusStatus.textContent,`${dialogRoot.name}: ${field.name}`);

dialog({...modal,nodes:[]});assert.equal(dialogAccess.hidden,true);assert.equal(dialogItems().length,0);
assert.equal(dialogFocusStatus.textContent,'');
checkCovered(true); // A private current modal still covers the underlying surface.
dialog(modal);dialog({present:false,readOnly:true,truncated:false,nodes:[]});checkCovered(false);
assert.equal(dialogFocusStatus.textContent,'');
for(const invalid of [
 {...modal,readOnly:false},{...modal,present:false}, {...modal,nodes:[dialogRoot,{...field,id:['dialog','field',0]}]}, {...modal,nodes:[dialogRoot,{...field,value:'x'.repeat(2049)}]},
 {...modal,nodes:[dialogRoot,{...field,name:'x'.repeat(257)}]}, {...modal,nodes:[dialogRoot,{...field,bounds:[79,2,2,1]}]},
 {...modal,nodes:[dialogRoot,{...field,parent:field.id}]},
 {...modal,nodes:[dialogRoot,...Array.from({length:17},(_,i)=>({...field,id:['dialog','field',String(i)],value:'x'.repeat(2048)}))]}, {...modal,nodes:Array(257).fill(dialogRoot)},
]){dialog(modal);assert.throws(()=>dialog(invalid),/Invalid dialog/);assert.equal(dialogAccess.hidden,true);assert.equal(dialogItems().length,0);assert.equal(dialogFocusStatus.textContent,'');}
assert.equal(packets.length,0);
// Use the production socket/frame merger to exercise delta, reset and reconnect invalidation.
const sockets=[],noOp=()=>{};
Object.assign(context,{URL,ArrayBuffer,location:{href:'http://localhost/'},navigator:{platform:'MacIntel'},
 WebSocket:class {static OPEN=1;constructor(){this.readyState=1;this.sent=[];sockets.push(this);}send(value){this.sent.push(value);}close(){this.readyState=3;this.onclose({code:1000,reason:''});}},
 closed:false,ready:false,sessionFrontend:false,peerAttachment:0,attachmentEpoch:0,glyphs:new Map(),tiles:new Map(),atlasEntries:new Map(),socket:null,
 images:{chunk:null,clear:noOp,receive:noOp,describe:noOp},downloadInfo:null,frame:null,mode:3,rows:[],unsaved:false,clipboard:'',mouse:[-1,-1],dirty:false,
 systemTheme:{matches:false},performance:{now:()=>0},console:{info:noOp},setTimeout:noOp,
 clearClipboardRequest:noOp,decodeRows:rows=>rows,updateTitle:noOp,guardLeave:noOp,allocate:()=>true,
 drawRows:noOp,resize:noOp});
vm.runInContext(source.slice(source.indexOf('function semanticReadingTarget('),source.indexOf("window.addEventListener('keydown'")),context);
vm.runInContext(source.slice(source.indexOf('function connect(){'),source.indexOf('function point(e)')),context);
async function message(packet){sockets.at(-1).onmessage({data:JSON.stringify(packet)});await new Promise(resolve=>setImmediate(resolve));}
const excerpt={present:true,readOnly:true,id:['source','1','2'],revision:0,name:'Source λ <script>.hs',bounds:[2,2,60,10],firstLine:11,firstColumn:4,lineCount:2,value:'first λ <script> line\nsecond line',truncated:false};
await message({type:'frame',size:[80,25],rows:[],mode:3,semanticSidebar:snapshot,semanticSource:excerpt});
assert.equal(sidebarAccess.hidden,false);
assert.equal(sourceAccess.hidden,false,'a visible source snapshot exposes its read-only excerpt');
assert.equal(sourceText.value,excerpt.value);assert.equal(sourceText.readOnly,true);
assert.match(sourceText.getAttribute('aria-label'),/Source λ <script>\.hs/);
assert.match(sourceText.getAttribute('aria-description'),/Lines 11 to 12, display column offset 4/);
assert.match(sourceText.getAttribute('aria-description'),/256 lines, 2,048 characters per line and 32,768 characters total/);
document.activeElement=sourceText;
await message({type:'frame',rows:[],semanticSource:{...excerpt,value:'changed\nwhile reading',truncated:true}});
assert.equal(document.activeElement,sourceText);assert.equal(sourceAccess.children[0],sourceText);
assert.equal(sourceText.value,'changed\nwhile reading');assert.match(sourceText.getAttribute('aria-description'),/More source text is not included/);
function sourceExcerpt(value){context.value=value;vm.runInContext('receiveSource(value)',context);}
for(const missing of [null,undefined,{present:false,readOnly:true}]){
 sourceExcerpt(excerpt);sourceExcerpt(missing);assert.equal(sourceAccess.hidden,true);assert.equal(sourceText.value,'');assert.equal(sourceText.getAttribute('aria-label'),null);
}
const boundedLines=[...Array(15).fill('😀'.repeat(2048)),'😀'.repeat(2033)].join('\n');
sourceExcerpt({...excerpt,name:'😀'.repeat(256),bounds:[2,2,60,16],value:boundedLines,lineCount:16});
assert.equal(sourceAccess.hidden,false);assert.equal(Array.from(sourceText.value).length,32768); // Budgets count scalars, not UTF-16 units.
for(const invalid of [
 {...excerpt,readOnly:false},{...excerpt,id:['source','01','2']},{...excerpt,id:['source','1',2]},
 {...excerpt,revision:Number.MAX_SAFE_INTEGER+1},{...excerpt,bounds:[79,2,2,10]},
 {...excerpt,firstLine:0},{...excerpt,firstColumn:-1},{...excerpt,firstLine:Number.MAX_SAFE_INTEGER},
 {...excerpt,lineCount:257},{...excerpt,bounds:[2,2,60,1]},{...excerpt,value:'only one line'},
 {...excerpt,name:'😀'.repeat(257)},{...excerpt,bounds:[2,2,60,16],lineCount:16,value:boundedLines+'😀'},
 {...excerpt,value:'x'.repeat(2049)+'\nline'},
 {...excerpt,name:'control\u0000'},{...excerpt,value:'control\u0085\nline'},{...excerpt,value:'unpaired\ud800\nline'},
 {...excerpt,truncated:1},
]){sourceExcerpt(excerpt);assert.throws(()=>sourceExcerpt(invalid),/Invalid source/);assert.equal(sourceAccess.hidden,true);assert.equal(sourceText.value,'');}
const helpExcerpt={...excerpt,id:['source','5','8'],name:'hide Help',firstLine:3,firstColumn:0,
 value:'  Install <here>  \nConnect an agent',help:{selectedLink:' Install <here> '}};
sourceExcerpt(helpExcerpt);
assert.equal(sourceText.value,helpExcerpt.value);
assert.equal(sourceText.readOnly,true);assert.equal(sourceText.getAttribute('aria-label'),'Help excerpt: hide Help');
assert.match(sourceText.getAttribute('aria-description'),/In the editor, Tab and Shift\+Tab select links/);
assert.equal(helpLinkStatus.textContent,'Selected Help link:  Install <here> ');
const helpCount=helpAnnouncements.length;
sourceExcerpt({...helpExcerpt,truncated:true});
assert.equal(helpAnnouncements.length,helpCount); // An unchanged selection in a new viewport does not speak twice.
sourceExcerpt({...helpExcerpt,help:{selectedLink:'Connect an agent'}});
assert.equal(helpAnnouncements.length,helpCount+1);assert.equal(helpLinkStatus.textContent,'Selected Help link: Connect an agent');
sourceExcerpt({...helpExcerpt,help:{selectedLink:null}});
assert.equal(helpLinkStatus.textContent,'');assert.equal(sourceText.value,helpExcerpt.value);
sourceExcerpt(helpExcerpt);
assert.equal(helpLinkStatus.textContent,'Selected Help link:  Install <here> ');
const boundedHelpLabel='😀'.repeat(256);
sourceExcerpt({...helpExcerpt,value:boundedHelpLabel+'\nsecond line',help:{selectedLink:boundedHelpLabel}});
assert.equal(helpLinkStatus.textContent,'Selected Help link: '+boundedHelpLabel);
for(const invalidHelp of [null,[],{}, {selectedLink:' '},{selectedLink:'not shown'},
 {selectedLink:'line\nbreak'},{selectedLink:'C1\u0085'},{selectedLink:'unpaired\ud800'},
 {selectedLink:'😀'.repeat(257)},{selectedLink:'Connect an agent',href:'file:///private'}]){
 sourceExcerpt(helpExcerpt);
 assert.throws(()=>sourceExcerpt({...helpExcerpt,help:invalidHelp}),/Invalid source/);
 assert.equal(helpLinkStatus.textContent,'');assert.equal(sourceAccess.hidden,true);
}
await message({type:'frame',rows:[],semanticSource:helpExcerpt});
assert.equal(helpLinkStatus.textContent,'Selected Help link:  Install <here> ');
await message({type:'frame',rows:[],semanticDialog:{...modal,nodes:[]},semanticSource:helpExcerpt});
assert.equal(helpLinkStatus.textContent,'');assert.equal(sourceText.value,'');
await message({type:'frame',rows:[],semanticDialog:{present:false,readOnly:true,truncated:false,nodes:[]}});
assert.equal(helpLinkStatus.textContent,''); // Dismissing an overlay cannot replay its covered selection.
await message({type:'frame',rows:[],semanticSource:helpExcerpt});
assert.equal(helpLinkStatus.textContent,'Selected Help link:  Install <here> ');
await message({type:'frame',rows:[],semanticSource:excerpt});document.activeElement=sourceText;
assert.equal(helpLinkStatus.textContent,'');
await message({type:'frame',rows:[[0,[]]],cursor:[3,4],semanticSidebar:{...snapshot,nodes:[root,folder,{...file,name:'same revision, new privacy mask'}]}});
assert.equal(items()[1].children[0].textContent,'same revision, new privacy mask');
assert.equal(sourceAccess.hidden,false);assert.equal(sourceText.value,excerpt.value);assert.equal(document.activeElement,sourceText);assert.equal(sourceAccess.children[0],sourceText); // Row/cursor deltas retain unchanged metadata and reading focus.
await message({type:'frame',rows:[]});assert.equal(sidebarAccess.hidden,false); // An omitted delta retains current semantics.
await message({type:'frame',rows:[],semanticDialog:{present:false,readOnly:true,truncated:false,nodes:[]}});assert.equal(sourceText.value,excerpt.value); // Independent dialog updates cannot erase source reading.
await message({type:'frame',rows:[],semanticSource:null});assert.equal(sourceText.value,'');
await message({type:'frame',rows:[],semanticSource:excerpt});await message({type:'frame',rows:[],semanticSource:{present:false,readOnly:true}});assert.equal(sourceText.value,'');
await message({type:'frame',rows:[],reset:true});assert.equal(sidebarAccess.hidden,true);
await message({type:'frame',rows:[],reset:true,semanticSidebar:snapshot,semanticSource:excerpt});assert.equal(sidebarAccess.hidden,false);assert.equal(sourceAccess.hidden,false);
await message({type:'frame',rows:[],reset:true});assert.equal(sourceAccess.hidden,true);assert.equal(sourceText.value,'');
await message({type:'frame',rows:[],semanticSource:excerpt});await message({type:'assets',glyphs:[]});assert.equal(sidebarAccess.hidden,true);assert.equal(sourceText.value,'');
await message({type:'frame',rows:[],semanticSidebar:snapshot,semanticSource:excerpt});await message({type:'connection',connected:false});
assert.equal(sidebarAccess.hidden,true);assert.equal(sourceText.value,'');
await message({type:'frame',rows:[],semanticSidebar:snapshot,semanticSource:excerpt});sockets.at(-1).close();assert.equal(sidebarAccess.hidden,true);assert.equal(sourceText.value,'');
vm.runInContext('connect()',context);
await message({type:'frame',size:[80,25],rows:[],semanticSidebar:snapshot,semanticSource:excerpt});assert.equal(sidebarAccess.hidden,false);
document.activeElement=editorInput;editorInput.events.get('focus')();
await message({type:'frame',rows:[],semanticDialog:modal,semanticSource:excerpt});assert.equal(dialogAccess.hidden,false);assert.equal(sourceText.value,'');
assert.equal(sourceAccess.hidden,true);assert.equal(sourceAccess.getAttribute('aria-hidden'),'true');
assert.equal(dialogFocusStatus.textContent,`${dialogRoot.name}: ${field.name}`);
await message({type:'frame',rows:[]});assert.equal(dialogAccess.hidden,false); // Omitted metadata retains the complete snapshot.
assert.equal(dialogFocusStatus.textContent,`${dialogRoot.name}: ${field.name}`);
await message({type:'frame',rows:[],semanticDialog:{...modal,nodes:[]},semanticSource:excerpt});assert.equal(sourceText.value,''); // Private modals also cover source text.
assert.equal(dialogFocusStatus.textContent,'');
await message({type:'frame',rows:[],semanticSource:excerpt});assert.equal(dialogAccess.hidden,true);assert.equal(sourceAccess.hidden,true);assert.equal(sourceText.value,'');
await message({type:'frame',rows:[],semanticDialog:{present:false,readOnly:true,truncated:false,nodes:[]}});assert.equal(dialogAccess.hidden,true);assert.equal(sourceText.value,'');
await message({type:'frame',rows:[],semanticSource:excerpt});assert.equal(sourceAccess.hidden,false); // A dismissed modal requires a fresh source snapshot.
for(const teardown of [{type:'frame',rows:[],reset:true},{type:'assets',glyphs:[]},{type:'connection',connected:false}]){
 await message({type:'frame',rows:[],semanticDialog:modal});assert.equal(dialogFocusStatus.textContent,`${dialogRoot.name}: ${field.name}`);
 await message(teardown);assert.equal(dialogAccess.hidden,true);assert.equal(dialogFocusStatus.textContent,'');
}
await message({type:'frame',rows:[],semanticDialog:modal});sockets.at(-1).close();assert.equal(dialogAccess.hidden,true);assert.equal(dialogFocusStatus.textContent,'');
assert.ok(packets.every(packet=>['frontend','theme'].includes(packet.type))); // Projection handling emits no actions.
console.log('Browser sidebar/dialog/source semantics, read-only reading, scalar and viewport bounds, focus and connection lifecycle checks passed');

// Ordinary human drops retain exact file bytes and their local attachment receipt.
const dropHandlers=new Map(),inputHandlers=new Map();let inputFocus=0;
Object.assign(context,{window:{addEventListener:(name,handler)=>dropHandlers.set(name,handler)},
 input:{focus:()=>inputFocus++,addEventListener:(name,handler)=>inputHandlers.set(name,handler),setSelectionRange:noOp},
 HTMLButtonElement:class{},downloadAction:{},fullscreen:{},serial:0,pendingEdit:0,detaching:false});
vm.runInContext(source.slice(source.indexOf('function send(value)'),source.indexOf('function mods(e)')),context);
vm.runInContext(source.slice(source.indexOf("window.addEventListener('keydown'"),source.indexOf("window.addEventListener('dragover'")),context);
vm.runInContext(source.slice(source.indexOf("window.addEventListener('dragover'"),source.indexOf("fullscreen.addEventListener('click'")),context);
vm.runInContext('connect()',context);await message({type:'assets',glyphs:[[65,1,[0]]],scale:2});
const pngBytes=Uint8Array.from([137,80,78,71,13,10,26,10,0,255,128]).buffer;
const uploadFile={name:'safe λ.unknown',type:'text/plain',size:pngBytes.byteLength,arrayBuffer:async()=>pngBytes};
function drop(files,target={}){return dropHandlers.get('drop')({target,preventDefault(){},dataTransfer:{files}});}
function uploads(){return sockets.flatMap(socket=>socket.sent).filter(value=>typeof value!=='string'||JSON.parse(value).type==='upload');}
function clearSent(){for(const socket of sockets)socket.sent.length=0;inputFocus=0;}
clearSent();await drop([uploadFile]);
assert.equal(uploads().length,2);assert.equal(JSON.parse(uploads()[0]).name,uploadFile.name);assert.equal(JSON.parse(uploads()[0]).type,'upload');
assert.deepEqual(Array.from(new Uint8Array(uploads()[1])),Array.from(new Uint8Array(pngBytes)));assert.equal(inputFocus,1);
// Browser MIME/extension hints do not decide whether the host opens an image.
clearSent();await drop([{...uploadFile,size:16777217,arrayBuffer:()=>{throw Error('oversize file was read');}}]);assert.equal(uploads().length,0);
clearSent();await drop([uploadFile],dialogAccess);assert.equal(uploads().length,0);assert.equal(inputFocus,0);
clearSent();await drop([uploadFile],sourceText);assert.equal(uploads().length,0);assert.equal(inputFocus,0);
for(const type of ['keydown','keyup','copy','cut','paste'])dropHandlers.get(type)({target:sourceText,key:'Enter'});
assert.equal(sockets.at(-1).sent.length,0);assert.equal(inputFocus,0); // Native reading/clipboard gestures never become editor packets.
let finishRead;
clearSent();const oldSocketDrop=drop([{...uploadFile,arrayBuffer:()=>new Promise(resolve=>{finishRead=resolve;})}]);
sockets.at(-1).close();vm.runInContext('connect()',context);await message({type:'assets',glyphs:[[65,1,[0]]],scale:2});clearSent();
finishRead(pngBytes);await oldSocketDrop;assert.equal(uploads().length,0);assert.equal(inputFocus,0);
clearSent();const relayDrop=drop([{...uploadFile,arrayBuffer:()=>new Promise(resolve=>{finishRead=resolve;})}]);
await message({type:'connection',connected:false});await message({type:'connection',connected:true});clearSent();
finishRead(pngBytes);await relayDrop;assert.equal(uploads().length,0);assert.equal(inputFocus,0);
clearSent();const resetDrop=drop([{...uploadFile,arrayBuffer:()=>new Promise(resolve=>{finishRead=resolve;})}]);
await message({type:'assets',glyphs:[[65,1,[0]]],scale:2});clearSent();finishRead(pngBytes);await resetDrop;
assert.equal(uploads().length,0);assert.equal(inputFocus,0);
clearSent();const resizeDrop=drop([{...uploadFile,arrayBuffer:()=>new Promise(resolve=>{finishRead=resolve;})}]);
await message({type:'frame',rows:[],reset:true});clearSent();finishRead(pngBytes);await resizeDrop;
assert.equal(uploads().length,2);assert.equal(inputFocus,1); // A normal display reset does not change attachment authority.
console.log('Browser ordinary raw-file drops, safe original names, size/read-only bounds and socket/relay/reset upload receipts passed');

// The same browser/socket survives a session handoff and waits for its RESET.
// Use the real resize publisher so rollback must resend the current viewport.
context.screen={clientWidth:1280,clientHeight:800};
vm.runInContext(source.slice(source.indexOf('function cellHeight()'),source.indexOf('function allocate()')),context);
vm.runInContext('connect()',context);
const switchingSocket=sockets.at(-1),socketCount=sockets.length;
await message({type:'remote',host:'host',attachment:0});
await message({type:'assets',glyphs:[[65,1,[0]]],scale:2});
await message({type:'connection',connected:true,attachment:0});
assert.equal(context.ready,false);
await message({type:'frame',size:[80,25],mode:3,rows:[],reset:true,semanticSidebar:snapshot,semanticSource:excerpt,
 selection:'old attachment selection',cutReceipt:'a'.repeat(48)});
assert.equal(context.ready,true);
const retainedFrame=context.frame;
assert.equal(sourceAccess.hidden,false);assert.equal(sourceText.value,excerpt.value);
await message({type:'connection',connected:false,switching:true,attachment:1});
assert.equal(sourceAccess.hidden,false);assert.equal(sourceText.value,excerpt.value);
context.screen.clientWidth=1456;context.screen.clientHeight=992;context.systemTheme.matches=true;
clearSent();vm.runInContext("resize();send({type:'theme',dark:systemTheme.matches});send({type:'key',key:'blocked'})",context);
assert.deepEqual(switchingSocket.sent.map(value=>JSON.parse(value).type),['resize','theme']);
assert.ok(switchingSocket.sent.every(value=>JSON.parse(value).attachment===1));
// Preparation remembers these settings without delivering them to the old session.
clearSent();await message({type:'connection',connected:true,attachment:1});
assert.equal(context.ready,true);assert.equal(context.frame,retainedFrame);assert.equal(sidebarAccess.hidden,false);
assert.equal(sourceAccess.hidden,false);assert.equal(sourceText.value,excerpt.value);
assert.equal(context.clipboard,'');assert.equal(context.frame.cutReceipt,undefined);
dropHandlers.get('cut')({isTrusted:true,preventDefault(){},clipboardData:{setData(){assert.fail('Cut must not write the previous attachment selection');}}});
assert.deepEqual(switchingSocket.sent.map(value=>JSON.parse(value)),[
 {type:'frontend',mode:3,mac:true,attachment:1,seq:context.serial-2},
 {type:'theme',dark:true,attachment:1,seq:context.serial-1},
 {type:'resize',width:91,height:31,attachment:1,seq:context.serial},
]);
clearSent();await message({type:'connection',connected:true,attachment:1});assert.equal(switchingSocket.sent.length,0);
await message({type:'frame',rows:[],semanticSource:helpExcerpt});
assert.equal(helpLinkStatus.textContent,'Selected Help link:  Install <here> ');
inputHandlers.get('compositionstart')();
clearSent();const switchingDrop=drop([{...uploadFile,arrayBuffer:()=>new Promise(resolve=>{finishRead=resolve;})}]);
await message({type:'connection',connected:false,switching:true,attachment:2});
assert.equal(sidebarAccess.hidden,false); // Failed admission can restore the retained surface.
assert.equal(helpLinkStatus.textContent,'');assert.equal(sourceText.value,'');
await message({type:'frame',rows:[],semanticSource:helpExcerpt});
assert.equal(helpLinkStatus.textContent,'');assert.equal(sourceText.value,''); // A late frame cannot restore Help during handoff.
vm.runInContext("send({type:'key',key:'x'});send({type:'theme',dark:true})",context);
assert.equal(switchingSocket.sent.length,1);assert.equal(JSON.parse(switchingSocket.sent[0]).type,'theme');assert.equal(JSON.parse(switchingSocket.sent[0]).attachment,2);
await message({type:'session',session:'b'.repeat(48),attachment:3});
assert.equal(sidebarAccess.hidden,true);assert.equal(context.frame,null);
assert.equal(sourceAccess.hidden,true);assert.equal(sourceText.value,'','session replacement retires the previous source before target assets arrive');
await message({type:'assets',glyphs:[[65,1,[0]]],scale:2});
await message({type:'connection',connected:true,attachment:3});
assert.equal(context.ready,false);
const targetExcerpt={...excerpt,id:['source','3','4'],value:'new session\nsource'};
await message({type:'frame',size:[91,31],mode:3,rows:[],reset:true,semanticSource:targetExcerpt});
assert.equal(context.ready,true);assert.equal(sidebarAccess.hidden,true);
assert.equal(sourceText.value,targetExcerpt.value);
clearSent();finishRead(pngBytes);await switchingDrop;assert.equal(uploads().length,0);
inputHandlers.get('compositionend')({data:'旧'});
context.input.value='\u200b旧';
inputHandlers.get('input')({data:'旧',inputType:'insertText'});
assert.equal(switchingSocket.sent.length,0); // Delayed IME events stay with their old attachment.
await message({type:'frame',rows:[],editorWindows:[{id:3,selected:true}]});
inputHandlers.get('compositionstart')();
await message({type:'frame',rows:[],editorWindows:[{id:4,selected:true}]});
await message({type:'frame',rows:[],editorWindows:[{id:3,selected:true}]});
inputHandlers.get('compositionend')({data:'別'});
assert.equal(switchingSocket.sent.length,0); // Returning to the old window cannot revive the composition.
vm.runInContext("send({type:'key',key:'y'})",context);
assert.equal(JSON.parse(switchingSocket.sent.at(-1)).attachment,3);
assert.equal(sockets.length,socketCount);assert.equal(sockets.at(-1),switchingSocket);
console.log('Browser session handoff retains its socket, gates keys until RESET, resends current settings after failed preparation and revokes old upload/semantic state');

const menuRoot={id:['menu','window'],parent:null,role:'menu',name:'Window',shortcut:'',bounds:[1,1,30,7],current:false,enabled:true,checked:null};
const menuItem={...menuRoot,id:['menu','window','builtin','hide.window.close','0'],parent:menuRoot.id,role:'menuitem',name:'Close <script>',shortcut:'Alt+F3',bounds:[2,2,28,1],current:true,enabled:false};
const radioItem={...menuItem,id:['menu','window','builtin','hide.view.current','0'],role:'menuitemradio',name:'Current',shortcut:'',bounds:[2,3,28,1],current:false,enabled:true,checked:true};
const openMenu={present:true,readOnly:true,truncated:false,nodes:[menuRoot,menuItem,radioItem]};
function menuSnapshot(value){context.value=value;vm.runInContext('receiveMenu(value)',context);}
vm.runInContext('clearDialog();clearMenu();',context);
const beforeMenuPackets=packets.length;
menuSnapshot(openMenu);assert.equal(menuAccess.hidden,false);assert.equal(menuAccess.getAttribute('role'),'menu');
checkCovered(true);assert.equal(menuAccess.inert,false);
const oldMenuItem=menuAccess.children[0],oldRadio=menuAccess.children[1];
assert.equal(oldMenuItem.textContent,'Close <script>');assert.equal(oldMenuItem.getAttribute('aria-disabled'),'true');
assert.equal(oldMenuItem.getAttribute('aria-current'),'true');assert.equal(oldMenuItem.getAttribute('aria-checked'),null);
assert.equal(oldRadio.getAttribute('aria-checked'),'true');assert.equal(oldRadio.getAttribute('aria-current'),null);
document.activeElement=menuAccess;
menuAccess.events.get('keydown')({key:'ArrowDown',preventDefault(){}});
assert.equal(menuAccess.getAttribute('aria-activedescendant'),oldRadio.id);
menuSnapshot({...openMenu,nodes:[menuRoot,{...menuItem,name:'Changed'},radioItem]});
assert.equal(menuAccess.children[0],oldMenuItem);assert.equal(menuAccess.children[1],oldRadio);
assert.equal(document.activeElement,menuAccess);assert.equal(menuAccess.getAttribute('aria-activedescendant'),oldRadio.id);
assert.equal(packets.length,beforeMenuPackets);
sourceExcerpt(excerpt);assert.equal(sourceText.value,'');assert.equal(sourceAccess.getAttribute('aria-hidden'),'true');
menuSnapshot({present:false,readOnly:true,truncated:false,nodes:[]});
checkCovered(false);
assert.equal(menuAccess.hidden,true);assert.equal(oldMenuItem.textContent,'');assert.equal(oldMenuItem.getAttribute('aria-label'),null);
assert.equal(oldMenuItem.parentElement,null);assert.equal(sourceText.value,'');
for(const bad of [{...openMenu,nodes:[menuRoot,menuItem,menuItem]},
 {...openMenu,nodes:[menuRoot,{...menuItem,bounds:[99,2,1,1]}]},
 {...openMenu,nodes:[menuRoot,{...menuItem,checked:true}]},
 {...openMenu,nodes:[menuRoot,{...menuItem,parent:['menu','file']}]},
 {...openMenu,nodes:[menuRoot,{...menuItem,name:'x'.repeat(257)}]}]){
 menuSnapshot(openMenu);const retired=menuAccess.children[0];assert.throws(()=>menuSnapshot(bad),/Invalid menu/);
 assert.equal(retired.textContent,'');assert.equal(menuAccess.hidden,true);assert.equal(sourceAccess.getAttribute('aria-hidden'),'true');
}
await message({type:'frame',rows:[],semanticMenu:openMenu});
await message({type:'frame',rows:[]});assert.equal(menuAccess.hidden,false);
await message({type:'frame',rows:[],reset:true});assert.equal(menuAccess.hidden,true);
await message({type:'frame',rows:[],semanticMenu:openMenu});
await message({type:'connection',connected:false});assert.equal(menuAccess.hidden,true);
menuSnapshot(openMenu);vm.runInContext('receiveDialog(value)',Object.assign(context,{value:modal}));assert.equal(menuAccess.hidden,true);
console.log('Browser menu reading preserves current/disabled/checked state, local focus, retired labels and overlay/reset/disconnect lifetimes without packets');
