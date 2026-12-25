// Orthogonal routes between functional groups, not individual RTL nets.
const units = {
    pc:[30,26,'PC'], plus:[240,26,'PC + 4'], imem:[450,26,'I-MEM'], ir:[660,26,'IR / DECODE'],
    pc2:[30,142,'PC2'], imm:[240,142,'IMMEDIATE'], ir2:[450,142,'IR2'], rf:[660,142,'REG FILE'],
    r1:[450,258,'R1 / H'], r2:[660,258,'R2 / Q'],
    mem:[30,374,'D-MEM'], alu:[240,374,'ALU / CMP'], shift:[450,374,'SHIFTER'], mul:[660,374,'BOOTH ×'],
    wb:[450,490,'WRITEBACK']
};
const routes = {
    'pc-plus':'M186 58H240', 'plus-imem':'M396 58H450', 'imem-ir':'M606 58H660',
    'ir-rf':'M738 90V142', 'ir-imm':'M694 90V114H318V142',
    'pc-alu':'M161 90V119H207V348H275V374', 'imm-alu':'M318 206V374',
    'imm-shift':'M364 206V340H475V374', 'imm-wb':'M396 178H416V524H450',
    'pc2-imem':'M122 142V103H485V90', 'imem-ir2':'M560 90V142',
    'ir2-ir':'M606 174H630V78H660', 'pc2-pc':'M80 142V90',
    'plus-pc':'M275 26V12H111V26', 'plus-pc2':'M258 90V126H150V142',
    'alu-pc2':'M260 374V358H108V206', 'alu-imem':'M382 374V330H430V127H518V90',
    'rf-r1':'M687 206V233H528V258', 'rf-r2':'M738 206V258',
    'rf-alu':'M670 206V221H349V374', 'rf-shift':'M704 206V243H615V350H570V374',
    'rf-mul':'M783 206V232H830V351H786V374',
    'rf-mem':'M660 190H640V247H76V374',
    'r1-alu':'M450 290H379V374','alu-r1':'M396 394H425V306H450',
    'alu-mem':'M240 406H186', 'r1-mem':'M450 274H146V374',
    'r1-shift':'M476 322V374', 'r2-shift':'M689 322V336H542V374',
    'shift-r1':'M503 374V322', 'shift-r2':'M595 374V354H714V322',
    'r1-mul':'M579 322V344H682V374', 'r2-mul':'M738 322V374',
    'mul-r1':'M660 394H631V291H606', 'mul-r2':'M763 374V322',
    'mem-wb':'M108 438V538H450', 'alu-wb':'M318 438V508H450',
    'shift-wb':'M528 438V490', 'mul-wb':'M738 438V522H606',
    'plus-wb':'M396 42H410V463H484V490', 'wb-rf':'M606 538H838V174H816'
};

const svg = (tag, attrs, parent, text) => {
    const el = document.createElementNS('http://www.w3.org/2000/svg',tag);
    for (const [k,v] of Object.entries(attrs)) el.setAttribute(k,v);
    if (text) el.textContent = text;
    parent.append(el);
    return el;
};

export function diagram(root) {
    const blocks = {}, labels = {};
    for (const [id,[x,y,name]] of Object.entries(units)) {
        const g = blocks[id] = svg('g',{transform:`translate(${x} ${y})`},root.querySelector('#units'));
        const compute = ['alu','mul','shift','plus'].includes(id);
        if (compute) svg('path',{d:'M0 0H156L144 64H12Z'},g);
        else svg('rect',{width:156,height:64,rx:7},g);
        svg('text',{x:78,y:23},g,name);
        labels[id] = svg('text',{x:78,y:46,class:'value'},g);
    }
    for (const d of Object.values(routes)) svg('path',{d},root.querySelector('#tracks'));
    const active = root.querySelector('#active');
    return frame => {
        active.replaceChildren();
        const on = new Set();
        for (const wire of frame.wires) {
            for (const id of wire.split('-')) on.add(id);
            const d = routes[wire];
            if (!d) throw Error(`Unknown route ${wire}`);
            svg('path',{d,'marker-end':'url(#arrow)'},active);
            svg('path',{d,class:'pulse'},active);
        }
        for (const [id,g] of Object.entries(blocks)) {
            const updated = (id==='rf' && frame.write) || (id==='mem' && frame.memory?.store) ||
                (id==='r1' && frame.ins.kind==='mul' && frame.stage==='S2') ||
                (['pc','ir','r1','r2','pc2','ir2'].includes(id) && frame.wires.some(w=>w.endsWith('-'+id)));
            g.setAttribute('class',updated?'updated':on.has(id)?'on':'');
            labels[id].textContent = on.has(id) || updated ? frame.values[id] ?? '—' : '·';
        }
    };
}
