// SPDX-FileCopyrightText: 2026 Edward Kmett
// SPDX-License-Identifier: BSD-2-Clause OR Apache-2.0
// Exercise production keyboard/clipboard event ownership using prepared frame
// chords. The protocol checks independently verify their resolved editor effects.
import fs from 'node:fs';
import vm from 'node:vm';
import assert from 'node:assert/strict';
const source=fs.readFileSync('assets/web/editor.js','utf8');
const handlers=new Map(),packets=[],commands=[];
const inputHandlers=new Map();
let focused;
const canvasHandlers=new Map(),timers=[];
class Button {
 constructor(hidden=false){this.hidden=hidden;}
 focus(){focused=this;}
}
const context=vm.createContext({
 window:{addEventListener:(name,handler)=>handlers.set(name,handler)},
 input:{addEventListener:(name,handler)=>inputHandlers.set(name,handler),value:'',setSelectionRange:()=>{},focus:()=>{}},
 navigator:{platform:'MacIntel'},HTMLButtonElement:Button,performance:{now:()=>0},
 sessionFrontend:false,ready:true,attachmentEpoch:1,peerAttachment:1,cursorEpoch:0,
 detaching:false,WebSocket:{OPEN:1},socket:{readyState:1},
 frame:{bindingsActive:true,bindings:[],editorWindows:[{id:1,selected:true},{id:2,selected:false}]},
 canvas:{addEventListener:(name,handler)=>canvasHandlers.set(name,handler),getBoundingClientRect:()=>({left:0,top:0,width:80,height:25}),setPointerCapture:()=>{}},
 document:{addEventListener(){}},ResizeObserver:class{observe(){}},screen:{},resize:()=>{},
 cols:80,lines:25,leftDown:false,dirty:false,mouse:[-1,-1],setTimeout:callback=>timers.push(callback),
 scale:2,initialScale:2,tiles:new Map(),
 status:{textContent:''},
 fullscreen:new Button(),clipboardAction:new Button(true),resourceAction:new Button(true),
 downloadAction:{focus(){focused=this;}},
 sidebarAccess:{contains:target=>target===context.sidebarAccess},dialogAccess:{contains:target=>target===context.dialogAccess||target===context.dialogChild},menuAccess:{contains:target=>target===context.menuAccess},sourceAccess:{contains:target=>target===context.sourceAccess},imageAccess:{contains:target=>target===context.imageAccess},dialogChild:{},clipboard:'selected',nativeCopies:[],send:packet=>packets.push(packet),command:name=>commands.push(name),
});
vm.runInContext(source.slice(source.indexOf('function mods(e)'),source.indexOf('function mods(e)')+source.slice(source.indexOf('function mods(e)')).indexOf('\n')),context);
vm.runInContext(source.slice(source.indexOf('function semanticReadingTarget('),source.indexOf("window.addEventListener('dragover'")),context);
vm.runInContext(source.slice(source.indexOf('function point(e)'),source.indexOf('function semanticReadingTarget(')),context);
function key(key,flags={}){
 packets.length=0;commands.length=0;
 const event={key,code:'',target:{},ctrlKey:false,metaKey:false,altKey:false,shiftKey:false,getModifierState:()=>false,preventDefault(){this.prevented=true;},...flags};
 handlers.get('keydown')(event);return event;
}
context.frame.bindings=[['Cmd+C','hide.edit.copy'],['Cmd+V','hide.edit.paste']];
context.sessionFrontend=true;
for(const target of [context.fullscreen,context.clipboardAction,context.resourceAction,context.downloadAction]){
 for(const chord of ['Enter','Tab',']']){
  assert.equal(key(chord,{target,ctrlKey:chord===']'}).prevented,undefined);
  assert.equal(packets.length,0);
 }
 handlers.get('keyup')({target});
 for(const type of ['copy','cut','paste'])handlers.get(type)({target});
 assert.equal(packets.length,0);assert.equal(commands.length,0);
}
context.sessionFrontend=false;
const editorKey=(name,flags={})=>key(name,{target:context.input,...flags});
const clipboardBindings=context.frame.bindings;
for(const [bindings,name,flags,modifiers] of [
 [[['Alt+Left','hide.help.back']],'ArrowLeft',{altKey:true},['alt']],
 [[['F11','hide.help.back']],'F11',{},[]],
 [[], 'ArrowLeft',{altKey:true},['alt']],
]){
 context.frame.bindings=bindings;
 assert.equal(editorKey(name,flags).prevented,true); // Keep browser history from handling Alt+Left.
 assert.equal(packets.at(-1).type,'key');
 assert.equal(packets.at(-1).key,name);
 assert.deepEqual(Array.from(packets.at(-1).mods),modifiers);
}
context.frame.bindings=clipboardBindings;
assert.equal(editorKey('Tab').prevented,true);assert.equal(packets.at(-1).key,'Tab');
function beforeInput(inputType,flags={}){
 const event={inputType,preventDefault(){this.prevented=true;},...flags};
 inputHandlers.get('beforeinput')(event);
 return event;
}
for(const [keyName,inputType] of [['Backspace','deleteContentBackward'],['Delete','deleteContentForward']]){
 const hardware=editorKey(keyName);
 assert.equal(hardware.prevented,true); // Suppresses the browser's follow-up beforeinput.
 assert.deepEqual(packets.filter(packet=>packet.type==='key').map(packet=>packet.key),[keyName]);
 assert.equal(editorKey('Unidentified').prevented,undefined); // A software keyboard can then send beforeinput.
 assert.equal(beforeInput(inputType).prevented,true);
 assert.deepEqual(packets.filter(packet=>packet.type==='key').map(packet=>packet.key),[keyName]);
 assert.deepEqual(Array.from(packets.at(-1).mods),[]);
}
packets.length=0;
assert.equal(beforeInput('deleteContentBackward',{isComposing:true}).prevented,undefined);
inputHandlers.get('compositionstart')();
assert.equal(editorKey('Backspace',{isComposing:true}).prevented,undefined);
assert.equal(beforeInput('deleteContentBackward').prevented,undefined);
assert.ok(packets.every(packet=>packet.type==='modifiers'));
inputHandlers.get('compositionend')({data:'日'});
assert.deepEqual(packets.filter(packet=>packet.type!=='modifiers').map(packet=>[packet.type,packet.text]),[['text-input','日']]);
const emitInput=(data,inputType='insertText',isComposing=false)=>{
 context.input.value='\u200b'+data;
 inputHandlers.get('input')({data,inputType,isComposing});
};
const inputTexts=()=>packets.filter(packet=>packet.type==='text-input').map(packet=>packet.text);
const startComposition=()=>{packets.length=0;inputHandlers.get('compositionstart')();};
const finishComposition=data=>inputHandlers.get('compositionend')({data});

// Some engines emit the final input before compositionend, others after it.
startComposition();
emitInput('に','insertCompositionText',true);
emitInput('日本','insertFromComposition');
assert.deepEqual(inputTexts(),[]);
finishComposition('日本');
emitInput('日本','insertFromComposition');
assert.deepEqual(inputTexts(),['日本']);
startComposition();
finishComposition('語');
emitInput('語'); // A post-composition insertText can lack composition flags.
assert.deepEqual(inputTexts(),['語']);
emitInput('語');
assert.deepEqual(inputTexts(),['語','語']);

startComposition();
emitInput('旧','insertCompositionText',true);
context.attachmentEpoch++;context.peerAttachment++;
finishComposition('旧');
emitInput('旧');
assert.deepEqual(inputTexts(),[]);
emitInput('新');
assert.deepEqual(inputTexts(),['新']);

startComposition();
context.frame.editorWindows=[{id:1,selected:false},{id:2,selected:true}];
finishComposition('別');
emitInput('別','insertCompositionText');
assert.deepEqual(inputTexts(),[]);
startComposition();
canvasHandlers.get('pointerdown')({preventDefault(){},clientX:40,clientY:10,button:0,pointerId:1});
finishComposition('前'); // The host can apply the click before a new frame arrives.
emitInput('前');
assert.equal(packets.at(-1).type,'mouse');
assert.deepEqual(inputTexts(),[]);

startComposition();
inputHandlers.get('blur')();
finishComposition('遅');
emitInput('遅','insertFromComposition');
assert.deepEqual(inputTexts(),[]);
startComposition();
finishComposition('é');
for(const timer of timers.splice(0))timer();
editorKey('Dead');
emitInput('é');
assert.deepEqual(inputTexts(),['é']); // A new dead-key gesture still commits.
assert.equal(editorKey('Escape').prevented,true);assert.equal(packets.at(-1).key,'Escape');
assert.equal(editorKey('Tab').prevented,true);assert.equal(focused,context.fullscreen);
assert.ok(packets.every(packet=>packet.type==='modifiers'));
editorKey('Escape');editorKey('Shift',{shiftKey:true});editorKey('Tab',{shiftKey:true});
assert.equal(focused,context.downloadAction);
context.downloadAction.hidden=true;
editorKey('Escape');editorKey('Tab',{shiftKey:true});
assert.equal(focused,context.fullscreen);
context.fullscreen.disabled=true;
editorKey('Escape');
assert.equal(editorKey('Tab').prevented,undefined);
assert.ok(packets.every(packet=>packet.type==='modifiers'));
context.fullscreen.disabled=false;
context.downloadAction.hidden=false;
editorKey('Escape');editorKey('x');
assert.equal(editorKey('Tab').prevented,true);assert.equal(packets.at(-1).key,'Tab');
editorKey('Escape');inputHandlers.get('blur')();
assert.equal(editorKey('Tab').prevented,true);assert.equal(packets.at(-1).key,'Tab');
editorKey('Escape');inputHandlers.get('compositionstart')();
assert.equal(editorKey('Tab',{isComposing:true}).prevented,undefined);
inputHandlers.get('compositionend')({});
assert.equal(editorKey('Tab').prevented,true);assert.equal(packets.at(-1).key,'Tab');
assert.equal(key('ArrowDown',{target:context.sidebarAccess}).prevented,undefined);assert.equal(packets.length,0); // Read-only sidebar navigation stays local.
handlers.get('keyup')({target:context.sidebarAccess});assert.equal(packets.length,0);
for(const type of ['copy','cut','paste'])handlers.get(type)({target:context.sidebarAccess});
assert.equal(packets.length,0);assert.equal(commands.length,0); // Reading and browser clipboard gestures grant no host actions.
assert.equal(key('Enter',{target:context.dialogChild}).prevented,undefined);assert.equal(packets.length,0);
handlers.get('keyup')({target:context.dialogChild});assert.equal(packets.length,0);
for(const type of ['copy','cut','paste'])handlers.get(type)({target:context.dialogChild});
assert.equal(packets.length,0);assert.equal(commands.length,0);
context.sessionFrontend=true;
key(']',{target:context.dialogAccess,ctrlKey:true});assert.equal(packets.length,0); // Reading focus cannot detach the host either.
context.sessionFrontend=false;
assert.equal(key('ArrowDown').prevented,true);assert.equal(packets.at(-1).type,'key'); // Returning to the editor restores normal routing.
assert.equal(key('c',{metaKey:true}).prevented,undefined); // Native clipboard event owns activation.
context.frame.wordstar=true;context.frame.bindings=[['Ctrl+C','hide.edit.copy']];
assert.equal(key('c',{ctrlKey:true}).prevented,undefined); // Explicit WordStar or dialog Copy keeps its clipboard gesture.
context.frame.bindings=[['Y','hide.edit.copy'],['P','hide.edit.paste']];
assert.equal(key('y').prevented,true);assert.equal(packets.at(-1).type,'key');assert.equal(packets.at(-1).key,'y');
assert.equal(key('p').prevented,true);assert.equal(packets.at(-1).key,'p');
assert.equal(key('c',{ctrlKey:true}).prevented,true);assert.equal(packets.at(-1).type,'key'); // Removed prefix Copy does not delegate native activation.
context.frame.wordstar=false;
context.frame.bindings=[['Cmd+Shift+J','hide.edit.copy'],['Cmd+Shift+K','hide.edit.paste']];
assert.equal(key('c',{metaKey:true}).prevented,true); // Removed Cmd+C cannot trigger a browser Copy event.
assert.equal(packets.at(-1).type,'key');assert.deepEqual(Array.from(packets.at(-1).mods),['cmd']);
assert.equal(key('s',{metaKey:true}).prevented,true);assert.equal(packets.at(-1).key,'s');
assert.equal(key('p',{metaKey:true}).prevented,true);assert.equal(packets.at(-1).key,'p');
key('J',{metaKey:true,shiftKey:true});assert.equal(packets.at(-1).key,'J');assert.equal(commands.length,0);
key('K',{metaKey:true,shiftKey:true});assert.equal(packets.at(-1).type,'key');
context.frame.bindings=[['Cmd+Alt+F','hide.search.replace']];
key('ƒ',{metaKey:true,altKey:true,code:'KeyF'});assert.equal(packets.at(-1).key,'f');assert.deepEqual(Array.from(packets.at(-1).mods),['cmd','alt']);
assert.equal(key('≈',{altKey:true,code:'KeyX'}).prevented,undefined); // Option text stays composition-owned.
assert.equal(editorKey('𝄞',{altKey:true}).prevented,undefined);
context.input.value='\u200b𝄞';
inputHandlers.get('input')({});
assert.deepEqual(packets.filter(packet=>packet.type!=='modifiers').map(packet=>[packet.type,packet.text]),[['text-input','𝄞']]);
assert.equal(editorKey('+',{ctrlKey:true,altKey:true,getModifierState:name=>name==='AltGraph'}).prevented,undefined);
assert.equal(context.scale,2);
assert.ok(packets.every(packet=>packet.type==='modifiers'));
context.input.value='\u200b+';
inputHandlers.get('input')({});
assert.equal(packets.at(-1).type,'text-input');
assert.equal(packets.at(-1).text,'+');
assert.equal(editorKey('+',{ctrlKey:true}).prevented,true);
assert.ok(context.scale>2);
context.frame.terminal=true;key('c',{ctrlKey:true});assert.equal(packets.at(-1).type,'key');assert.deepEqual(Array.from(packets.at(-1).mods),['ctrl']);
assert.equal(key('r',{ctrlKey:true}).prevented,true);assert.equal(packets.at(-1).key,'r');assert.equal(key('R',{ctrlKey:true,shiftKey:true}).prevented,true);assert.equal(packets.at(-1).key,'R');
context.frame.terminal=false;assert.equal(key('r',{metaKey:true}).prevented,undefined);assert.equal(key('h',{metaKey:true}).prevented,undefined);
context.frame.bindings=[['Cmd+Shift+J','example.manual']];
context.frame.menuContributions=[{id:'example.manual',registry:'session-menu',generation:7,key:'⇧⌘J',enabled:true}];
key('J',{metaKey:true,shiftKey:true});
assert.equal(packets.at(-1).type,'menu');assert.equal(packets.at(-1).command,'example.manual');assert.equal(packets.at(-1).registry,'session-menu');assert.equal(packets.at(-1).generation,7);
context.frame.menuContributions[0].key='';key('J',{metaKey:true,shiftKey:true});assert.equal(packets.at(-1).type,'key'); // A contribution sharing a builtin ID cannot steal its chord.
context.frame.menuContributions[0].key='⇧⌘J';context.frame.menuContributions[0].enabled=false;
key('J',{metaKey:true,shiftKey:true});assert.equal(packets.at(-1).type,'menu');assert.equal(packets.at(-1).generation,7); // Disabled metadata still retains the exact lifetime; the host decides availability.
context.frame.bindings=[['Cmd+Shift+J','']];context.frame.menuContributions[0].generation=8;context.frame.menuContributions[0].key='';
key('J',{metaKey:true,shiftKey:true});assert.equal(packets.some(packet=>packet.type==='key'||packet.type==='menu'),false); // Actual pending/retired host frames retain an inert target, never raw fallback.
context.frame.bindings=[['Ctrl+Shift+U','hide.focus.source']];key('U',{ctrlKey:true,shiftKey:true});assert.equal(packets.at(-1).type,'key'); // Non-menu builtins retain keyboard transport.
context.frame.bindings=[];context.frame.menuContributions[0].enabled=true;key('J',{metaKey:true,shiftKey:true});assert.equal(packets.at(-1).type,'key'); // Unbinding removes stamped routing.
context.frame.bindingsActive=false;key('v',{metaKey:true});assert.deepEqual(commands,['hide.edit.paste']);
const exported={};handlers.get('copy')({preventDefault(){},clipboardData:{setData:(type,text)=>exported[type]=text}});
assert.equal(exported['text/plain'],'selected');assert.equal(commands.at(-1),'hide.edit.copy'); // Browser Edit > Copy remains semantic.
const cutReceipt='c'.repeat(48);
context.frame.cutReceipt=cutReceipt;
packets.length=0;commands.length=0;
const cutEvent={isTrusted:true,preventDefault(){},clipboardData:{setData(type,text){
 assert.equal(type,'text/plain');assert.equal(text,'selected');assert.equal(packets.length,0);
}}};
handlers.get('cut')(cutEvent);
assert.deepEqual(packets.map(packet=>[packet.type,packet.receipt]),[['native-cut',cutReceipt]]);
assert.equal(commands.length,0);assert.equal(context.nativeCopies.length,1); // Only Copy expects a system clipboard reply.
packets.length=0;
handlers.get('cut')({isTrusted:true,preventDefault(){}});
handlers.get('cut')({isTrusted:true,preventDefault(){},clipboardData:{setData(){throw Error('clipboard denied');}}});
assert.match(context.status.textContent,/could not copy/);
const noClipboardWrite={isTrusted:true,preventDefault(){},clipboardData:{setData(){assert.fail('Unarmed Cut must leave the clipboard alone');}}};
handlers.get('cut')({...noClipboardWrite,isTrusted:false});
context.ready=false;
handlers.get('cut')(noClipboardWrite);
context.ready=true;
context.socket.readyState=3;
handlers.get('cut')(noClipboardWrite);
context.socket.readyState=1;
context.frame.cutReceipt=null;
handlers.get('cut')(noClipboardWrite);
assert.equal(packets.length,0);
console.log('Browser configured-key, clipboard gesture, Option text and PTY ownership checks passed');

// Replies after user activation expires must expose the production click fallback.
let clipboardAllowed=false,click;
const clipboardPackets=[];
const action={hidden:true,addEventListener:(_,handler)=>click=handler};
const clipboardContext=vm.createContext({socket:{},ready:true,clipboardEpoch:0,
 navigator:{clipboard:{readText:async()=>{if(!clipboardAllowed)throw Error('activation expired');return 'authorized paste';},writeText:async()=>{if(!clipboardAllowed)throw Error('activation expired');}}},
 clipboardRequest:null,clipboardAction:action,status:{textContent:''},input:{focus:()=>{}},send:packet=>clipboardPackets.push(packet),
});
vm.runInContext(source.slice(source.indexOf('async function systemClipboard('),source.indexOf('// WebSocket replies')),clipboardContext);
await vm.runInContext("systemClipboard({type:'paste-request',request:'a'.repeat(48)})",clipboardContext);
assert.equal(action.hidden,false);assert.equal(action.textContent,'Paste from clipboard');assert.equal(clipboardPackets.length,0);
clipboardAllowed=true;await click();await new Promise(resolve=>setImmediate(resolve));
assert.equal(action.hidden,true);assert.equal(clipboardPackets.at(-1).text,'authorized paste');assert.equal(clipboardPackets.at(-1).type,'paste-reply');assert.equal(clipboardPackets.at(-1).request,'a'.repeat(48));
clipboardAllowed=false;await vm.runInContext("systemClipboard({type:'copy',text:'selected'})",clipboardContext);assert.equal(action.hidden,false);assert.equal(action.textContent,'Copy to clipboard');
console.log('Delayed clipboard permission-button fallback checks passed');

// A same relay socket may reconnect while a clipboard read is still pending.
clipboardPackets.length=0;
let finishRead;clipboardContext.navigator.clipboard.readText=()=>new Promise(resolve=>{finishRead=resolve;});
const pending=vm.runInContext("systemClipboard({type:'paste-request',request:'a'.repeat(48)})",clipboardContext);
vm.runInContext('clearClipboardRequest();ready=false;ready=true;',clipboardContext);
finishRead('stale');await pending;
assert.equal(clipboardPackets.length,0);assert.equal(clipboardContext.clipboardRequest,null);
console.log('requested clipboard reconnect checks passed');

// An old completion must not hide the permission button for a newer operation.
clipboardPackets.length=0;
let finishOld,reads=0;
clipboardContext.navigator.clipboard.readText=()=>++reads===1?new Promise(resolve=>{finishOld=resolve;}):Promise.reject(Error('click needed'));
const older=vm.runInContext("systemClipboard({type:'paste-request',request:'a'.repeat(48)})",clipboardContext);
await vm.runInContext("systemClipboard({type:'paste-request',request:'b'.repeat(48)})",clipboardContext);
finishOld('older');await older;
assert.equal(clipboardPackets.length,0);assert.equal(action.hidden,false);assert.equal(clipboardContext.clipboardRequest.request,'b'.repeat(48));
clipboardContext.navigator.clipboard.readText=async()=> 'newer';
click();await new Promise(setImmediate);
assert.equal(clipboardPackets.at(-1).request,'b'.repeat(48));assert.equal(action.hidden,true);
console.log('overlapping requested clipboard completion checks passed');
