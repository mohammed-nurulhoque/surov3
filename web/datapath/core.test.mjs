import test from 'node:test';
import assert from 'node:assert/strict';
import {assemble,execute} from './core.mjs';
import {readFileSync} from 'node:fs';

const run = source => [...execute(assemble(source))];
const sample = `addi t0,zero,1
addi t1,zero,5
loop: mul t2,t0,t0
add a0,a0,t2
addi t0,t0,1
blt t0,t1,loop
sw a0,32(zero)
lw a1,32(zero)
srai a2,a1,4
slli a3,a2,7
lui a4,3
li a0,0
li a5,93`;

test('single-port sync timing, branch directions and load/store edges',()=>{
    const trace = run(sample);
    assert.deepEqual(trace.filter(t=>t.finish).map(t=>t.cycle),
        [2,4,15,18,20,23,34,37,39,42,53,56,58,61,72,75,77,80,83,86,90,94,95,98,100]);
    assert.equal(trace[22].ins.word,0xfe62cae3);
    assert.equal(trace[22].next,0x1008);
    assert.equal(trace[79].next,0x1018);
    assert.equal(trace[82].memory.value,30);
    assert.equal(trace[84].regs[11],0);
    assert.equal(trace[85].regs[11],30);
    assert.equal(trace[95].stage,'S0');
    assert.equal(trace.at(-1).regs[13],128);
});

// Optional reference: the same program above followed by ECALL, linked at 0x1000.
if (process.env.SURO_TRACE) test('match Verilator after reset, edge by edge',()=>{
    const rtl = readFileSync(process.env.SURO_TRACE,'utf8').trim().split('\n').map(s=>JSON.parse(s)).slice(3);
    const trace = run(sample);
    assert.equal(trace.length,rtl.length);
    trace.forEach(({ins,stage,regs},i)=>{
        const {pc,ir,stage:state} = rtl[i].pipes[0];
        assert.deepEqual([ins.pc,ins.word,stage,...regs],[pc,ir,state,...rtl[i].regs],`cycle ${i+1}`);
    });
});

test('radix-4 partial products, signed checkpoint and unsigned correction',()=>{
    for (const a of [0,1,32767,32768,-32768,-32769,-2147483648,2147483647,-1,3771776019])
    for (const b of [-1,2147483647,-2147483648,65535,7,0,4025439288])
    for (const op of ['mul','mulh','mulhsu','mulhu']) {
        const last = run(`li a0,${a}\nli a1,${b}\n${op} a2,a0,a1`).at(-1);
        const p = BigInt(op==='mulhu'?a>>>0:a|0)*BigInt(op==='mulh'?b|0:b>>>0);
        assert.equal(last.regs[12],Number(BigInt.asIntN(32,op==='mul'?p:p>>32n)));
        const short = op==='mul' && (a<<16>>16)===(a|0);
        assert.equal(last.step,short?11:op==='mulhu' && (a|0)<0?20:19);
    }
});

test('all shift amounts including zero and negative operands',()=>{
    for (let i=0;i<32;i++) {
        const x = -952341;
        const {regs} = run(`li t0,${x}\nslli t1,t0,${i}\nsrai t2,t0,${i}\nsrli t3,t0,${i}`).at(-1);
        assert.deepEqual([regs[6],regs[7],regs[28]],[x<<i,x>>i,(x>>>i)|0]);
    }
});

test('byte lanes, sign extension, return link and x0',()=>{
    const {regs} = run(`li a0,0x12345678
        sw a0,0(zero)
        li t0,-1
        sb t0,1(zero)
        lb a1,1(zero)
        lbu a2,1(zero)
        lw a3,0(zero)
        jal fn
        j done
        fn: addi zero,zero,5
        ret
        done:`).at(-1);
    assert.deepEqual([regs[0],regs[11],regs[12],regs[13]],[0,-1,255,0x1234ff78]);
});

test('reject invalid input rather than silently executing it',()=>{
    for (const src of ['addi x32,x1,0','li x1,4294967296','jal missing','slli a1,a1,32',
        'addi a1,x0,2048','lw a0,2(zero)','sb a1,-1(zero)','div a0,a1,a2'])
        assert.throws(()=>run(src),/Line 1/);
});
