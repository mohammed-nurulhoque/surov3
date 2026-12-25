// Instruction-level decoding and cycle events for the single-issue sync-RF core.
export const base = 0x1000;
export const abi = 'zero ra sp gp tp t0 t1 t2 s0 s1 a0 a1 a2 a3 a4 a5 a6 a7 s2 s3 s4 s5 s6 s7 s8 s9 s10 s11 t3 t4 t5 t6'.split(' ');
export const hex = x => (x >>> 0).toString(16).padStart(8, '0');
const rr = 'add sll slt sltu xor srl or and'.split(' ');
const mul = ['mul', 'mulh', 'mulhsu', 'mulhu'];
const load = ['lb', 'lh', 'lw', null, 'lbu', 'lhu'];
const store = ['sb', 'sh', 'sw'];
const branch = ['beq', 'bne', null, null, 'blt', 'bge', 'bltu', 'bgeu'];
const regName = i => `${abi[i]} (x${i})`;
const signed = (v, bits) => v >= -(2 ** (bits - 1)) && v < 2 ** (bits - 1);
const literal = s => /^[+-]?(?:0x[\da-f]+|0b[01]+|\d+)$/i.test(s)
    ? (s.startsWith('-') ? -1 : 1) * Number(s.replace(/^[+-]/, '')) : NaN;

export function assemble(text) {
    const labels = new Map(), code = [];
    const address = () => base + 4 * code.length;
    const fail = (n, reason) => { throw Error(`Line ${n}: ${reason}`); };
    text.split('\n').forEach((raw, index) => {
        const line = index + 1;
        let src = raw.split(/#|;|\/\//)[0].trim();
        const label = src.match(/^([a-z_.$][\w.$]*):/i);
        if (label) {
            if (labels.has(label[1])) fail(line, `Duplicate label ${label[1]}`);
            labels.set(label[1], address());
            src = src.slice(label[0].length).trim();
        }
        if (!src || /^\.text$|^\.(?:globl|global)\s+[\w.$]+$/.test(src)) return;
        let [op, ...args] = src.replace(/,/g, ' ').split(/\s+/);
        op = op.toLowerCase();
        const emit = (op, ...args) => code.push({pc: address(), line, op, args, src});
        if (op === 'li' && args.length === 2) {
            const [d, value] = args, v = literal(value);
            if (!(v >= -2147483648 && v <= 0xffffffff)) fail(line, 'Expected a 32-bit constant');
            const lo = v << 20 >> 20;
            if (lo === (v | 0)) emit('addi', d, 'zero', String(lo));
            else {
                emit('lui', d, String(((v - lo) >>> 12)));
                if (lo) emit('addi', d, d, String(lo));
            }
        } else if (op === 'mv') emit('addi', ...args, '0');
        else if (op === 'nop' && !args.length) emit('addi', 'zero', 'zero', '0');
        else if (op === 'ret' && !args.length) emit('jalr', 'zero', '0(ra)');
        else if (op === 'j') emit('jal', 'zero', ...args);
        else if (op === 'jal' && args.length === 1) emit('jal', 'ra', ...args);
        else if (['bnez', 'beqz'].includes(op) && args.length === 2)
            emit(op.slice(0, -1), args[0], 'zero', args[1]);
        else emit(op, ...args);
    });
    if (!code.length) throw Error('Enter at least one instruction.');
    for (const ins of code) {
        const {op, args, pc, line} = ins;
        const check = (ok, reason) => { if (!ok) fail(line, reason); };
        const count = n => check(args.length === n, `${op} expects ${n} operands`);
        function reg(s) {
            s = s.toLowerCase();
            const n = /^x\d+$/.test(s) ? +s.slice(1) : s === 'fp' ? 8 : abi.indexOf(s);
            check(n >= 0 && n < 32, `Unknown register ${s}`);
            return n;
        }
        function imm(s, bits = 12, unsigned = false) {
            const n = literal(s);
            check(unsigned ? n >= 0 && n < 2 ** bits : signed(n, bits),
                `Expected a ${bits}-bit ${unsigned ? 'unsigned' : 'signed'} immediate, got ${s}`);
            return n;
        }
        const dest = (s, bits) => {
            const n = labels.has(s) ? labels.get(s) - pc : literal(s);
            check(signed(n, bits) && !(n & 3), `Invalid or unknown target ${s}`);
            return n;
        };
        let d = 0, a = 0, b = 0, k = 0, f = 0, word, kind;
        const [x,y,z] = args;
        const basic = op.replace(/i$/, '').replace(/^sub$/, 'add').replace(/^sra$/, 'srl');
        if (rr.includes(op) || ['sub','sra'].includes(op) || mul.includes(op)) {
            count(3); d = reg(x); a = reg(y); b = reg(z);
            kind = mul.includes(op) ? 'mul' : 'reg';
            f = kind === 'mul' ? mul.indexOf(op) : rr.indexOf(basic);
            word = 0x33 | b << 20 | (kind === 'mul' ? 1 << 25 : op !== basic ? 1 << 30 : 0);
        } else if (['addi','slli','slti','sltiu','xori','srli','srai','ori','andi'].includes(op)) {
            count(3); d = reg(x); a = reg(y); kind = 'imm';
            f = rr.indexOf(op === 'sltiu' ? 'sltu' : basic);
            k = f === 1 || f === 5 ? imm(z, 5, true) : imm(z);
            word = 0x13 | k << 20 | (op === 'srai' ? 1 << 30 : 0);
        } else if (load.includes(op) || store.includes(op) || op === 'jalr') {
            kind = op === 'jalr' ? op : load.includes(op) ? 'load' : 'store';
            if (op === 'jalr' && args.length === 3) { a = reg(y); k = imm(z); }
            else {
                count(2);
                const m = y.match(/^([^()]*)\((\w+)\)$/);
                check(m, 'Use offset(register), for example 8(sp)');
                a = reg(m[2]); k = imm(m[1] || '0');
            }
            if (kind === 'store') {
                b = reg(x); f = store.indexOf(op);
                word = 0x23 | b << 20 | (k & 31) << 7 | (k >> 5) << 25;
            } else {
                d = reg(x); f = op === 'jalr' ? 0 : load.indexOf(op);
                word = (op === 'jalr' ? 0x67 : 3) | k << 20;
            }
        } else if (branch.includes(op)) {
            count(3); kind = 'branch'; a = reg(x); b = reg(y); k = dest(z, 13); f = branch.indexOf(op);
            word = 0x63 | b << 20 | (k & 0x1000) << 19 | (k & 0x7e0) << 20 |
                (k & 30) << 7 | (k & 0x800) >> 4;
        } else if (op === 'jal') {
            count(2); kind = op; d = reg(x); k = dest(y, 21);
            word = 0x6f | (k & 0x100000) << 11 | (k & 0x7fe) << 20 |
                (k & 0x800) << 9 | (k & 0xff000);
        } else if (op === 'lui' || op === 'auipc') {
            count(2); kind = op; d = reg(x); k = imm(y, 20, true) << 12;
            word = (op === 'lui' ? 0x37 : 0x17) | k;
        } else if (['ebreak', 'ecall', 'fence.i', 'fence'].includes(op)) {
            count(0); kind = op.startsWith('fence') ? 'fence' : 'stop';
            word = {ebreak: 0x100073, ecall: 0x73, fence: 0xff0000f, 'fence.i': 0x100f}[op];
        } else fail(line, `Unsupported instruction or operands: ${op}`);
        Object.assign(ins, {d,a,b,k,f,kind,word:(word | d << 7 | f << 12 | a << 15) >>> 0});
    }
    return code;
}

function reverse(n) {
    let result = 0;
    for (let i=0; i<32; i++) result = result<<1 | (n>>>i & 1);
    return result;
}

// Frames describe the transfers at one edge. Registers, memory and next PC
// reflect that edge, while ins identifies the instruction driving the signals.
export function* execute(code) {
    const r = new Int32Array(32), mem = new DataView(new ArrayBuffer(base));
    let pc = base, retired = 0, cycle = 0;
    while (pc !== base + code.length * 4) {
        const ins = code[(pc - base) / 4];
        if (!ins) throw Error(`No instruction at 0x${hex(pc)}`);
        const {kind,op,a,b,d,k,f} = ins, x = r[a], y = r[b], seq = pc + 4;
        let next = seq, step = 0, write, memory;
        const values = {pc:hex(pc), ir:hex(ins.word), imm:String(k), plus:hex(seq), imem:hex(seq)};
        const paths = [];
        function wb(v, from) {
            if (!d) return 'Discard result (x0 is fixed at zero).';
            r[d] = v; write = d;
            paths.push(from+'-wb', 'wb-rf');
            values.wb = hex(v);
            return `${regName(d)} ← ${v|0}.`;
        }
        function edge(stage, title, note, routes, updates = {}, finish = false) {
            Object.assign(values, updates);
            const wires = routes.split(' ').filter(Boolean).concat(paths.splice(0));
            const handoff = stage === 'S0' || (finish && stage !== 'S1');
            if (handoff) {
                if (!wires.includes('pc2-pc')) wires.push('plus-pc');
                if (!wires.includes('ir2-ir') && !wires.includes('imem-ir')) wires.push('imem-ir');
                values.pc = hex(next);
                const incoming = code[(next-base)/4];
                values.ir = incoming ? hex(incoming.word) : 'end';
            }
            if (write && !wires.some(w=>w.startsWith('rf-'))) values.rf = `write x${write}`;
            if (write) values.wb = `x${write} ← ${hex(r[write])}`;
            if (finish) retired++;
            const frame = {ins, stage, title, note, wires, values:{...values}, cycle:++cycle,
                step:++step, retired, finish, next:handoff ? next : pc, regs:r.slice(), write, memory};
            write = memory = undefined;
            return frame;
        }
        const fetch = 'pc-plus plus-imem';
        const read = 'ir-rf';
        const useK = 'ir-imm';
        const first = `${fetch} ${read}`;
        const target = pc + k;
        const ask = i => `read x${i}`;
        if (kind === 'stop') {
            yield edge('S1', 'Simulation stop', `${op} ends this example.`, fetch, {}, true);
            return;
        } else if (kind === 'lui' || kind === 'auipc') {
            const add = kind === 'auipc';
            const v = add ? target : k;
            yield edge('S1', 'Upper immediate', wb(v, add ? 'alu' : 'imm'),
                `${fetch} ${useK}` + (add ? ' pc-alu imm-alu' : ''), {alu:hex(v)}, true);
            yield edge('S0', 'Fetch handoff', 'Already retired in S1. Wait for the synchronous instruction response.',
                'imem-ir', {}, false);
        } else if (kind === 'jal' || kind === 'fence') {
            next = kind === 'jal' ? target : seq;
            yield edge('S1', 'Redirect fetch', kind === 'jal' ? wb(seq,'plus') : 'Refetch the next instruction.',
                kind === 'jal' ? 'pc-plus pc-alu ir-imm imm-alu alu-pc2 alu-imem' : fetch+' plus-pc2',
                {pc2:hex(next), alu:hex(next), imem:hex(next)});
            yield edge('S2', 'Accept target', `PC ← 0x${hex(next)}.`, 'imem-ir pc2-pc', {}, true);
        } else {
            const br = kind === 'branch';
            yield edge('S1', 'Request rs1', `Request ${regName(a)} on the synchronous port. ` +
                (br ? 'Save the branch target and fetch the fall-through.' : 'Prefetch PC + 4 in parallel.'),
                first + (br ? ' pc-alu ir-imm imm-alu alu-pc2' : ''),
                {rf:ask(a), imem:hex(seq), ...(br ? {pc2:hex(target),alu:hex(target)} : {})});
            if (kind === 'load' || kind === 'store' || kind === 'jalr') {
                const addr = (x+k) >>> 0;
                const addrPath = 'rf-alu ir-imm imm-alu';
                if (kind === 'jalr') {
                    next = addr & ~1;
                    yield edge('S2','Indirect fetch', `Fetch from 0x${hex(next)}.`,
                        addrPath+' alu-imem alu-pc2', {rf:hex(x),alu:hex(next),pc2:hex(next),imem:hex(next)});
                    yield edge('S3','Link and jump',wb(seq,'plus'), 'pc-plus pc2-pc imem-ir', {}, true);
                } else {
                    const size = 1 << (f & 3), storeOp = kind === 'store';
                    if (addr % size || addr + size > base)
                        throw Error(`Line ${ins.line}: use aligned ${size}-byte data in 0x000–0xfff (got 0x${hex(addr)}).`);
                    yield edge('S2','Address generation', `${x} + ${k} = 0x${hex(addr)}. ` +
                        (storeOp ? `Latch address and request ${regName(b)}.` : 'Request data and latch the address for alignment.'),
                        addrPath+' alu-r1 '+(storeOp ? read : 'alu-mem'),
                        {rf:storeOp ? ask(b) : hex(x),r1:hex(addr),alu:hex(addr),mem:`@${hex(addr)}`});
                    if (storeOp) mem[`setUint${size*8}`](addr,y,true);
                    const v = mem[`get${storeOp || f >= 4 ? 'Uint' : 'Int'}${size*8}`](addr,true);
                    memory = {addr, size, store:storeOp, value:mem.getUint32(addr & ~3,true)};
                    yield edge('S3',storeOp ? 'Write data' : 'Align and extend',
                        `${size} byte${size===1?'':'s'} at 0x${hex(addr)}. ` + (storeOp ? `Store ${v}.` : wb(v,'mem')),
                        storeOp ? 'r1-mem rf-mem' : 'r1-mem', {mem:hex(v),rf:storeOp ? hex(y) : values.rf}, true);
                }
            } else {
                const immediate = kind === 'imm', stage = immediate ? 'S2' : 'S3';
                const rhs = immediate ? k : y;
                if (!immediate) {
                    const booth = kind === 'mul';
                    yield edge('S2', 'Request rs2', `${regName(a)} returned ${x}. ` +
                        (booth ? 'Seed Q and clear H.' : 'Save it in R1.') + ` Request ${regName(b)}.` +
                        (br ? ' Save fall-through in IR2 and fetch the target.' : ''),
                        read + (booth ? ' rf-r2' : ' rf-r1') + (br ? ' imem-ir2 pc2-imem' : ''),
                        {rf:ask(b),r1:hex(booth?0:x), ...(booth ? {r2:hex(x)} : {}),
                            ...(br ? {ir2:code[(seq-base)/4] ? hex(code[(seq-base)/4].word) : 'end', imem:hex(target)} : {})});
                }
                const operands = unit => immediate ? `rf-${unit} ir-imm imm-${unit}` : `r1-${unit} rf-${unit}`;
                if (br) {
                    const taken = [x===y,x!==y,false,false,x<y,x>=y,(x>>>0)<(y>>>0),(x>>>0)>=(y>>>0)][f];
                    if (taken) next = target;
                    yield edge('S3',taken ? 'Branch taken' : 'Fall through',
                        `${op} compares ${x} and ${y}. Select ${taken?'the target':'IR2'} at 0x${hex(next)}.`,
                        operands('alu')+(taken?' pc2-pc imem-ir':' ir2-ir plus-pc'), {rf:hex(y),alu:taken?'true':'false'},true);
                } else if (kind === 'mul') {
                    const narrow = op === 'mul' && signed(x,16), rounds = narrow ? 8 : 16;
                    const m = op === 'mulh' ? y : y>>>0;
                    let h = 0, q = x, prev = 0;
                    for (let i=1; i<=rounds; i++) {
                        const digit = (q&1)+prev-(q&2);
                        const t = h + digit*m;
                        prev = q>>>1 & 1;
                        h = Math.floor(t/4)|0;
                        q = (q>>>2) | (t<<30);
                        yield edge(stage,`Booth round ${i} / ${rounds}`,
                            `H + (${digit} × ${m}), then shift H:Q right two bits. `+
                            (narrow ? 'Signed 16-bit rs1 allows early exit.' : 'Full-width product.'),
                            'r1-mul r2-mul rf-mul mul-r1 mul-r2',
                            {rf:hex(y),r1:hex(h),r2:hex(q),mul:`digit ${digit}`});
                    }
                    if (op==='mulhu' && x<0) {
                        h = (h+m)|0;
                        yield edge(stage,'Unsigned correction','Add the multiplicand back to H.','r1-mul rf-mul mul-r1',
                            {r1:hex(h),mul:'+ M'});
                    }
                    const v = narrow ? h<<16 | q>>>16 : op==='mul' ? q : h;
                    yield edge(stage,'Product writeback',(narrow?'Join H[15:0] with Q[31:16]. ':'')+wb(v,'mul'),
                        op==='mul' ? (narrow?'r1-mul r2-mul':'r2-mul') : 'r1-mul',{mul:hex(v)},true);
                } else if (f===1 || f===5) {
                    let left = rhs & 31, data = x, start = true;
                    const right = f===5;
                    const feedback = 'r1-shift r2-shift';
                    if (right && left) {
                        data = reverse(x); start = false;
                        yield edge(stage,'Reverse bits','Reuse the left shifter by reversing the input.',
                            operands('shift')+' shift-r1 shift-r2',{rf:hex(immediate?x:y),r1:hex(data),r2:String(left),shift:hex(data)});
                    }
                    do {
                        const n = Math.min(left,3);
                        left -= n;
                        data = data<<n | (op.startsWith('sra') && x<0 ? (1<<n)-1 : 0);
                        if (right && !left && !start) data = reverse(data);
                        if (start) values.rf = hex(immediate?x:y);
                        yield edge(stage,`Shift by ${n}`, `${left} bits remaining. ` +
                            (left ? 'Feed the partial result back.' : (right && !start ? 'Reverse back. ' : '')+wb(data,'shift')),
                            (start ? operands('shift') : feedback) + (left?' shift-r1 shift-r2':''),
                            {r1:hex(data),r2:String(left),shift:hex(data)}, !left);
                        start = false;
                    } while (left);
                } else {
                    const v = [op==='sub'?x-rhs:x+rhs,0,+(x<rhs),+((x>>>0)<(rhs>>>0)),x^rhs,0,x|rhs,x&rhs][f]|0;
                    values.rf = hex(immediate?x:y);
                    yield edge(stage,'ALU writeback',`${op} with ${x} and ${rhs}. ${wb(v,'alu')}`,
                        operands('alu'),{alu:hex(v)},true);
                }
            }
        }
        pc = next;
    }
}
