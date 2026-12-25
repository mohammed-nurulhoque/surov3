import {abi, assemble, execute, hex} from './core.mjs';
import {diagram} from './diagram.mjs';

const examples = [
`# 1² + 2² + 3² + 4²
addi t0, zero, 1
addi t1, zero, 5
loop:
  mul t2, t0, t0
  add a0, a0, t2
  addi t0, t0, 1
  blt t0, t1, loop
sw a0, 32(zero)
lw a1, 32(zero)`,
`li t0, 0x12345678
sw t0, 16(zero)
li t1, -1
sb t1, 17(zero)
lb a0, 17(zero)
lbu a1, 17(zero)
lw a2, 16(zero)`,
`li a0, -48
srai a1, a0, 4
srli a2, a0, 4
slli a3, a1, 7`,
`li t0, 7
li t1, 0x12345678
# Same product, different timing
mul a0, t0, t1
mul a1, t1, t0
li t2, -1
mulhu a2, t2, t1`,
`li a0, 21
jal ra, twice
j done
twice:
  add a0, a0, a0
  ret
done:
  sw a0, 0(zero)`
];
const $ = id => document.getElementById(id);
const draw = diagram(document.querySelector('svg'));
const text = (id,v) => { $(id).textContent = v; };
function element(tag, value, parent) {
    const node = document.createElement(tag);
    node.textContent = value;
    parent.append(node);
    return node;
}
const limit = 10000;
let code, frames, cursor, timer, terminal, fault, program, ram, decimal = true;
let editing = false, tab = 'registers';

// A bounded trace makes reverse-stepping deterministic, even across stores.
// Only the current RAM image is retained; stores carry their own undo word.
function load(source, index) {
    pause();
    let parsed;
    try { parsed = assemble(source); }
    catch (e) { text('error',e.message); return; }
    program = source;
    $('example').selectedIndex = index;
    code = parsed;
    frames = [];
    fault = '';
    const words = new Map();
    try {
        for (const frame of execute(code)) {
            if (frame.memory?.store) {
                const addr = frame.memory.addr & ~3;
                frame.oldWord = words.get(addr);
                words.set(addr,frame.memory.value);
            }
            frames.push(frame);
            if (frames.length === limit) break;
        }
    } catch (e) { fault = e.message; }
    terminal = frames.length===limit ? 'Cycle limit' : fault ? 'Stopped' : 'Complete';
    ram = new Map();
    cursor = -1;
    $('listing').replaceChildren();
    for (const ins of code) {
        const line = element('div','',$('listing'));
        element('span',hex(ins.pc).slice(4),line);
        const body = element('code',ins.src,line);
        if (!ins.src.toLowerCase().startsWith(ins.op+' ') && ins.op !== ins.src)
            element('small',' → '+ins.op,body);
    }
    edit(false);
    go(0);
}

function edit(flag) {
    pause();
    editing = flag;
    $('source').hidden = $('assemble').hidden = $('cancel').hidden = !flag;
    $('listing').hidden = $('edit').hidden = $('origin').hidden = flag;
    $('example').disabled = flag;
    for (const button of document.querySelectorAll('.toolbar button, #stages button')) button.disabled = flag;
    if (flag) {
        $('source').value = program;
        $('source').focus();
        text('error','');
    } else if (cursor >= 0) render();
}

function go(index) {
    index = Math.max(0,Math.min(index,frames.length-1));
    while (cursor > index) {
        const frame = frames[cursor--];
        if (frame.memory?.store) {
            const addr = frame.memory.addr & ~3;
            if (frame.oldWord === undefined) ram.delete(addr);
            else ram.set(addr,frame.oldWord);
        }
    }
    while (cursor < index) {
        const {memory} = frames[++cursor];
        if (memory?.store) ram.set(memory.addr & ~3, memory.value);
    }
    if (cursor === frames.length-1) pause();
    render();
}

function showState(frame) {
    const panel = $('state');
    panel.replaceChildren();
    panel.classList.toggle('ram',tab==='memory');
    for (const id of ['registers','memory']) $(id).setAttribute('aria-pressed',tab===id);
    const row = (label,v,hot,detail) => {
        const div = element('div','',panel);
        div.className = hot;
        element('span',label,div);
        element('b',decimal ? v|0 : hex(v),div);
        div.title = `${detail} · ${v|0} · 0x${hex(v)}`;
    };
    if (tab === 'memory') {
        const current = frame.memory ? frame.memory.addr & ~3 : -1;
        const addresses = new Set(ram.keys());
        if (current >= 0) addresses.add(current);
        for (const addr of [...addresses].sort((a,b)=>a-b))
            row('0x'+hex(addr).slice(4),ram.get(addr)??0,addr===current ? (frame.memory.store?'changed':'read'):'','Word');
        if (!addresses.size) element('p','All 4 KiB are zero. Access a word to see it here.',panel);
    } else {
        frame.regs.forEach((v,i)=>{
            const reading = frame.wires.includes('ir-rf') && (frame.stage==='S1'?frame.ins.a:frame.ins.b)===i;
            row(abi[i],v,i===frame.write?'changed':reading?'read':'',`x${i} / ${abi[i]}`);
        });
    }
    $('memory').classList.toggle('changed',!!frame.memory?.store);
}

function render() {
    const frame = frames[cursor], {ins} = frame;
    const end = cursor===frames.length-1;
    text('cycle',frame.cycle); text('retired',frame.retired);
    text('pc','0x'+hex(ins.pc)); text('instruction',ins.src);
    text('encoding','0x'+hex(ins.word));
    text('stage',frame.stage); text('title',frame.title);
    text('note',frame.note);
    text('progress',end ? terminal : frame.finish ? 'Retired' : `Step ${frame.step}`);
    text('error',end ? fault : '');
    $('prev').disabled = $('reset').disabled = !cursor;
    $('step').disabled = $('next').disabled = end;
    text('play',timer ? 'Ⅱ Pause' : end ? '↻ Replay' : '▶ Run');
    const listing = $('listing');
    const active = listing.children[(ins.pc-code[0].pc)/4];
    listing.querySelector('.current-line')?.classList.remove('current-line');
    active.classList.add('current-line');
    const top = active.offsetTop;
    if (top < listing.scrollTop || top+active.offsetHeight > listing.scrollTop+listing.clientHeight)
        listing.scrollTop = top-listing.clientHeight/2;
    const start = cursor-frame.step+1;
    $('stages').replaceChildren();
    for (let i=start; i<frames.length && (i===start || frames[i].step!==1); i++) {
        const s = frames[i];
        const tile = element('button',s.stage,$('stages'));
        tile.title = `Cycle ${s.cycle} · ${s.title}`;
        tile.setAttribute('aria-label',tile.title);
        tile.className = i===cursor?'now':i<cursor?'past':'';
        tile.onclick = () => { pause(); go(i); };
    }
    draw(frame);
    showState(frame);
}

function pause() {
    clearInterval(timer);
    timer = null;
    text('play','▶ Run');
}
function play() {
    if (timer) return pause();
    if (cursor===frames.length-1) go(0);
    timer = setInterval(()=>go(cursor+1),1000/Number($('speed').value));
    text('play','Ⅱ Pause');
}
$('play').onclick = play;
$('speed').onchange = () => { if (timer) { pause(); play(); } };
$('reset').onclick = () => { pause(); go(0); };
$('prev').onclick = () => { pause(); go(cursor-1); };
$('step').onclick = () => { pause(); go(cursor+1); };
$('next').onclick = () => {
    pause();
    let i = cursor+1;
    while (i<frames.length && frames[i].step!==1) i++;
    go(i);
};
$('example').onchange = e => load(examples[e.target.selectedIndex],e.target.selectedIndex);
$('edit').onclick = () => edit(true);
$('cancel').onclick = () => edit(false);
$('assemble').onclick = () => load($('source').value,examples.length);
$('format').onclick = () => {
    decimal = !decimal;
    text('format',decimal?'DEC':'HEX');
    showState(frames[cursor]);
};
for (const id of ['memory','registers']) $(id).onclick = () => {
    tab = id; showState(frames[cursor]);
};
document.addEventListener('keydown',e=>{
    if (editing) {
        if (e.key==='Enter' && (e.ctrlKey || e.metaKey)) $('assemble').click();
        if (e.key==='Escape') edit(false);
        return;
    }
    if (e.ctrlKey || e.altKey || e.metaKey || e.target.matches('select,summary')) return;
    if (e.key===' ' && e.target.matches('button')) return;
    const id = {ArrowLeft:'prev',ArrowRight:'step',n:'next',' ':'play'}[e.key];
    if (id) { e.preventDefault(); $(id).click(); }
});
load(examples[0],0);
