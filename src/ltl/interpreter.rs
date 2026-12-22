use std::collections::HashMap;

use crate::ssa::*;
use crate::arch::*;
use super::bundle::*;
use crate::arch::rv32::*;
use super::*;

pub struct Statistics {
    /// Number of instructions
    pub instret: usize,

    /// Numer of executed bundles
    pub bundles: usize,

    /// Number of loads
    pub loads: usize,

    /// Number of stores
    pub stores: usize,

    /// Number of call operations
    pub calls: usize,

    /// Number of branch operations
    pub branches: usize,

    /// Number of non-move/phi/return/jump instructions
    pub non_trivial: usize,
}

impl Statistics {
    pub fn new() -> Self {
        Statistics{
            bundles: 0,
            instret: 0,
            loads: 0,
            stores: 0,
            branches: 0,
            calls: 0,
            non_trivial: 0,
        }
    }
}

impl std::fmt::Display for Statistics {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        write!(
            f,
"Statistics:
    instret: {}
    bundles: {}
    non trivial ops: {}
    memop: {} (including {} loads and {} stores)
    conditional jump: {}
    function calls: {}",
            self.instret,
            self.bundles,
            self.non_trivial,
            self.loads + self.stores,
            self.loads,
            self.stores,
            self.branches,
            self.calls,
        )

    }
}

pub struct Interpreter<'a, A: Arch>{
    table: &'a LtlSymbolTable<A>,

    /// Associate a pointer to each symbol
    symbols: HashMap<String, i32>,

    /// Associate a value to each global memory location
    memory: HashMap<i32, i32>,

    /// Physical registers environment
    env: HashMap<Phys, i32>,

    /// Current symbol
    symbol: String,

    /// Stack pointer
    sp: i32,

    /// Base of the current stack frame
    frame: HashMap<Slot, i32>,

    pub stats: HashMap<String, Statistics>,
}

impl<'a, A: Arch> Interpreter<'a, A> {
    pub fn new(table: &'a LtlSymbolTable<A>, interp_main: String) -> Self {
        let mut symbols: HashMap<String, i32> = HashMap::new();
        let mut memory: HashMap<i32, i32> = HashMap::new();

        let mut offset: i32 = 0x1000;

        for (symbol, section) in table.symbols.iter() {
            if let LtlSection::Data(vec) = section {
                symbols.insert(symbol.clone(), offset);
                offset += 0x1000 + 4 * vec.len() as i32;
            } else if let LtlSection::Bss(size) = section {
                symbols.insert(symbol.clone(), offset);
                offset += 0x1000 + 4 * *size as i32;
            }
        }

        for (symbol, section) in table.symbols.iter() {
            if let LtlSection::Data(vec) = section {
                let offsets: Vec<i32> =
                    vec.iter()
                    .map(|word| {
                        if matches!(word, Word::Byte(_)) { 1 } else { 4 }
                    }).collect();

                let vec: Vec<i32> =
                    vec.iter()
                    .map(|word| {
                        match word {
                            Word::Int(i) => *i,
                            Word::Byte(i) => *i as i32,
                            Word::Addr(s, i) => symbols[s] + i,
                        }
                    })
                    .collect();
                let mut offset = symbols[symbol];

                for (x, off) in vec.into_iter().zip(offsets) {
                    assert!(off == 4); // Byte is not supported now
                    memory.insert(offset / 4, x);
                    offset += off;
                }
            }

            if let LtlSection::Bss(size) = section {
                let offset = symbols[symbol];
                for i in 0..(size+3)/4 {
                    memory.insert(offset/4 + i as i32, 0);
                }
            }
        }

        let mut env: HashMap<Phys, i32> = HashMap::new();

        for phy in A::callee_saved() {
            env.insert(phy, 0);
        }

        for phy in A::caller_saved() {
            env.insert(phy, 0);
        }

        let mut stats: HashMap<String, Statistics> = HashMap::new();

        for (name, section) in table.symbols.iter() {
            if matches!(section, LtlSection::Text(..)) {
                stats.insert(name.clone(), Statistics::new());
            }
        }

        Self {
            env,
            table,
            memory,
            symbols,
            sp: 0x100_FFFC,
            frame: HashMap::new(),
            symbol: interp_main,
            stats,
        }
    }

    pub fn cfg(&self) -> &'a Ltl<A> {
        self.table.symbols[&self.symbol].as_text().unwrap()
    }

    pub fn read_var(&self, x: Phys) -> i32 {
        self.env[&x]
    }

    pub fn write_var(&mut self, var: Phys, val: i32) {
        self.env.insert(var, val);
    }

    pub fn builtin(&mut self, name: String) -> bool {
        if name == "print_i32" {
            print!("{}\n", self.env[&A::arg_regs()[0]]);

            self.write_var(A::ret_reg(), 0);
            return true;
        }

        if name == "print_endline" {
            println!("");

            self.write_var(A::ret_reg(), 0);
            return true;
        }

        if name == "put_char" {
            print!("{}", self.env[&A::arg_regs()[0]] as u8 as char);
            return true;
        }

        return false;
    }

    pub fn call(&mut self, name: String) {
        if self.builtin(name.clone()) { return; }

        let symbol = std::mem::replace(&mut self.symbol, name);

        let frame = std::mem::take(&mut self.frame);
        self.interpret_function();
        self.symbol = symbol;
        self.frame = frame;
    }

    pub fn operation(&mut self, dest: Phys, op: A::Op, args: Vec<i32>) {
        self.write_var(dest, op.eval(args).unwrap());
    }

    pub fn condition(&mut self, cond: A::Cond, args: Vec<i32>) -> bool {
        cond.eval(args).unwrap()
    }

    fn signed_extension_8(x: i32) -> i32 {
        let mask = !0x255i32;

        if x & (1 << 7) != 0 {
            return x | mask;
        } else {
            return x & !mask;
        }
    }

    fn signed_extension_16(x: i32) -> i32 {
        let mask = !0x65535i32;

        if x & (1 << 15) != 0 {
            return x | mask;
        } else {
            return x & !mask;
        }
    }

    pub fn load(&self, addr: i32, kind: MemopKind) -> i32 {
        if !self.memory.contains_key(&(addr / 4)) {
            println!("addr: {addr}");
        }

        let value = self.memory[&(addr / 4)];
        let offset = addr % 4;

        match kind {
            MemopKind::Word => {
                assert!(offset == 0);
                value
            }

            MemopKind::Signed8 =>
                Self::signed_extension_8(value >> (8 * offset)),

            MemopKind::Signed16 =>
                Self::signed_extension_16(value >> (8 * offset)),

            MemopKind::Unsigned8 => {
                assert!(addr % 2 == 0);
                (value >> (8 * offset)) & 0x255
            }

            MemopKind::Unsigned16 => {
                assert!(addr % 2 == 0);
                (value >> (8 * offset)) & 0x65535
            }
        }
    }

    pub fn store(&mut self, addr: i32, val: i32, kind: MemopKind) {
        let value: i32 = if let Some(x) = self.memory.get(&(addr / 4)) { *x } else { 0 };
        let offset = addr % 4;

        let data = val << (8 * offset);

        let mask = match kind {
            MemopKind::Word => -1,
            MemopKind::Signed8 | MemopKind::Unsigned8 => 255,
            MemopKind::Signed16 | MemopKind::Unsigned16 => 65535,
        } << 8 * offset;

        self.memory.insert(addr / 4, (data & mask) | (value & !mask));
    }
    pub fn push(&mut self, slot: Slot, size: usize) {
        assert!(size % 4 == 0);
        self.frame.insert(slot, self.sp);
        self.memory.insert(self.sp / 4, 0);
        self.sp += size as i32;
    }

    pub fn stats_mut(&mut self) -> &mut Statistics {
        self.stats.get_mut(&self.symbol).unwrap()
    }

    pub fn stats(&self) -> &Statistics {
        self.stats.get(&self.symbol).unwrap()
    }

    pub fn interpret_function(&mut self) {
        self.stats_mut().calls += 1;

        let (frame_size, layout) = self.cfg().layout();

        let sp = self.sp;
        self.sp -= frame_size;

        for (slot, offset) in layout {
            self.frame.insert(slot, self.sp + offset);
        }

        let mut label = 0;

        'main_loop: loop {
            for instr in self.cfg().blocks[label].iter() {
                self.stats_mut().instret += 1;
                self.stats_mut().bundles += 1;
                match instr {
                    LInstr::Operation(dest, op, args) => {
                        let args = args.iter().map(|p|self.env[p]).collect();
                        self.operation(*dest, op.clone(), args);
                        self.stats_mut().non_trivial += 1;
                    }
                    LInstr::Move(dest, src) => {
                        self.write_var(*dest, self.env[src]);
                    }
                    LInstr::Li(dest, src) => {
                        self.write_var(*dest, *src);
                    }
                    LInstr::Ls(dest, src) => {
                        self.write_var(*dest, self.frame[src]);
                    }
                    LInstr::La(dest, src) => {
                        self.write_var(*dest, self.symbols[src]);
                    }
                    LInstr::Call(name) => {
                        self.stats_mut().non_trivial += 1;
                        self.call(name.clone());
                    }
                    LInstr::Return => {
                        self.sp = sp;
                        return;
                    },
                    LInstr::Jump(l) => {
                        label = *l;
                        continue 'main_loop;
                    }
                    LInstr::Jcc(cond, args, l) => {
                        let args = args.iter().map(|p|self.env[p]).collect();
                        let jump =
                            self.condition(cond.clone(), args);
                        if jump {
                            label = *l;
                            continue 'main_loop;
                        }
                        self.stats_mut().non_trivial += 1;
                        self.stats_mut().branches += 1;
                    }
                    LInstr::Load{dest, addr, kind} => {
                        let val = self.load(self.env[addr], *kind);
                        self.write_var(*dest, val);
                        self.stats_mut().non_trivial += 1;
                        self.stats_mut().loads += 1;
                    }
                    LInstr::Store{val, addr, kind} => {
                        self.store(self.env[addr], self.env[val], *kind);
                        self.stats_mut().non_trivial += 1;
                        self.stats_mut().stores += 1;
                    }
                    LInstr::LoadLocal{dest, addr, kind} => {
                        let val = self.load(self.frame[addr], *kind);
                        self.write_var(*dest, val);
                        self.stats_mut().non_trivial += 1;
                        self.stats_mut().loads += 1;
                    }
                    LInstr::StoreLocal{val, addr, kind} => {
                        self.store(self.frame[addr], self.env[val], *kind);
                        self.stats_mut().non_trivial += 1;
                        self.stats_mut().stores += 1;
                    }
                }
            }

            label += 1;
        }
    }
}

pub struct BtlInterpreter<'a>{
    table: &'a BtlSymbolTable,

    /// Associate a pointer to each symbol
    symbols: HashMap<String, i32>,

    /// Associate a value to each global memory location
    memory: HashMap<i32, i32>,

    /// Physical registers environment
    env: HashMap<Phys, i32>,

    /// Current symbol
    symbol: String,

    /// Stack pointer
    sp: i32,

    /// Base of the current stack frame
    frame: HashMap<Slot, i32>,

    pub stats: HashMap<String, Statistics>,
}

impl<'a> BtlInterpreter<'a> {
    pub fn new(table: &'a BtlSymbolTable, main: String) -> Self {
        let mut symbols: HashMap<String, i32> = HashMap::new();
        let mut memory: HashMap<i32, i32> = HashMap::new();

        let mut offset: i32 = 0x1000;

        for (symbol, section) in table.symbols.iter() {
            if let BtlSection::Data(vec) = section {
                symbols.insert(symbol.clone(), offset);
                offset += 0x1000 + 4 * vec.len() as i32;
            } else if let BtlSection::Bss(size) = section {
                symbols.insert(symbol.clone(), offset);
                offset += 0x1000 + 4 * *size as i32;
            }
        }

        for (symbol, section) in table.symbols.iter() {
            if let BtlSection::Data(vec) = section {
                let offsets: Vec<i32> =
                    vec.iter()
                    .map(|word| {
                        if matches!(word, Word::Byte(_)) { 1 } else { 4 }
                    }).collect();

                let vec: Vec<i32> =
                    vec.iter()
                    .map(|word| {
                        match word {
                            Word::Int(i) => *i,
                            Word::Byte(i) => *i as i32,
                            Word::Addr(s, i) => symbols[s] + i,
                        }
                    })
                    .collect();
                let mut offset = symbols[symbol];

                for (x, off) in vec.into_iter().zip(offsets) {
                    assert!(off == 4); // Byte is not supported now
                    memory.insert(offset / 4, x);
                    offset += off;
                }
            }

            if let BtlSection::Bss(size) = section {
                let offset = symbols[symbol];
                for i in 0..(size+3)/4 {
                    memory.insert(offset/4 + i as i32, 0);
                }
            }
        }

        let mut env: HashMap<Phys, i32> = HashMap::new();

        for phy in RvArch::callee_saved() {
            env.insert(phy, 0);
        }

        for phy in RvArch::caller_saved() {
            env.insert(phy, 0);
        }

        let mut stats: HashMap<String, Statistics> = HashMap::new();

        for (name, section) in table.symbols.iter() {
            if matches!(section, BtlSection::Text(..)) {
                stats.insert(name.clone(), Statistics::new());
            }
        }

        Self {
            env,
            table,
            memory,
            symbols,
            sp: 0x100_FFFC,
            frame: HashMap::new(),
            symbol: main,
            stats,
        }
    }

    pub fn cfg(&self) -> &'a Btl {
        self.table.symbols[&self.symbol].as_text().unwrap()
    }

    pub fn read_var(&self, x: Phys) -> i32 {
        self.env[&x]
    }

    pub fn write_var(&mut self, var: Phys, val: i32) {
        self.env.insert(var, val);
    }

    pub fn builtin(&mut self, name: String) -> bool {
        if name == "print_i32" {
            print!("{}\n", self.env[&RvArch::arg_regs()[0]]);

            self.write_var(RvArch::ret_reg(), 0);
            return true;
        }

        if name == "print_endline" {
            println!("");

            self.write_var(RvArch::ret_reg(), 0);
            return true;
        }

        if name == "put_char" {
            print!("{}", self.env[&RvArch::arg_regs()[0]] as u8 as char);
            return true;
        }

        return false;
    }

    pub fn call(&mut self, name: String) {
        if self.builtin(name.clone()) { return; }

        let symbol = std::mem::replace(&mut self.symbol, name);

        let frame = std::mem::take(&mut self.frame);
        self.interpret_function();
        self.symbol = symbol;
        self.frame = frame;
    }

    pub fn operation(&mut self, dest: Phys, op: RvOp, args: Vec<i32>) {
        self.write_var(dest, op.eval(args).unwrap());
    }

    pub fn condition(&mut self, cond: RvCond, args: Vec<i32>) -> bool {
        cond.eval(args).unwrap()
    }

    fn signed_extension_8(x: i32) -> i32 {
        let mask = !0x255i32;

        if x & (1 << 7) != 0 {
            return x | mask;
        } else {
            return x & !mask;
        }
    }

    fn signed_extension_16(x: i32) -> i32 {
        let mask = !0x65535i32;

        if x & (1 << 15) != 0 {
            return x | mask;
        } else {
            return x & !mask;
        }
    }

    pub fn load(&self, addr: i32, kind: MemopKind) -> i32 {
        if !self.memory.contains_key(&(addr / 4)) {
            println!("addr: {addr}");
        }

        let value = self.memory[&(addr / 4)];
        let offset = addr % 4;

        match kind {
            MemopKind::Word => {
                assert!(offset == 0);
                value
            }

            MemopKind::Signed8 =>
                Self::signed_extension_8(value >> (8 * offset)),

            MemopKind::Signed16 =>
                Self::signed_extension_16(value >> (8 * offset)),

            MemopKind::Unsigned8 => {
                assert!(addr % 2 == 0);
                (value >> (8 * offset)) & 0x255
            }

            MemopKind::Unsigned16 => {
                assert!(addr % 2 == 0);
                (value >> (8 * offset)) & 0x65535
            }
        }
    }

    pub fn store(&mut self, addr: i32, val: i32, kind: MemopKind) {
        let value: i32 = if let Some(x) = self.memory.get(&(addr / 4)) { *x } else { 0 };
        let offset = addr % 4;

        let data = val << (8 * offset);

        let mask = match kind {
            MemopKind::Word => -1,
            MemopKind::Signed8 | MemopKind::Unsigned8 => 255,
            MemopKind::Signed16 | MemopKind::Unsigned16 => 65535,
        } << 8 * offset;

        self.memory.insert(addr / 4, (data & mask) | (value & !mask));
    }

    pub fn push(&mut self, slot: Slot, size: usize) {
        assert!(size % 4 == 0);
        self.frame.insert(slot, self.sp);
        self.memory.insert(self.sp / 4, 0);
        self.sp += size as i32;
    }

    pub fn stats_mut(&mut self) -> &mut Statistics {
        self.stats.get_mut(&self.symbol).unwrap()
    }

    pub fn stats(&self) -> &Statistics {
        self.stats.get(&self.symbol).unwrap()
    }

    pub fn interpret_function(&mut self) {
        self.stats_mut().calls += 1;

        let (frame_size, layout) = self.cfg().layout();

        let sp = self.sp;
        self.sp -= frame_size;

        for (slot, offset) in layout {
            self.frame.insert(slot, self.sp + offset);
        }

        //println!("label: {}", self.symbol);

        let mut label = 0;

        'main_loop: loop {
            for bundle in self.cfg().blocks[label].iter() {
                self.stats_mut().bundles += 1;

                for instr in bundle.0.iter() {
                    self.stats_mut().instret += 1;
                    //println!("{instr}");
                    match instr {
                        LInstr::Operation(dest, op, args) => {
                            let args = args.iter().map(|p|self.env[p]).collect();
                            self.operation(*dest, op.clone(), args);
                            self.stats_mut().non_trivial += 1;
                        }
                        LInstr::Move(dest, src) => {
                            self.write_var(*dest, self.env[src]);
                        }
                        LInstr::Li(dest, src) => {
                            self.write_var(*dest, *src);
                        }
                        LInstr::Ls(dest, src) => {
                            self.write_var(*dest, self.frame[src]);
                        }
                        LInstr::La(dest, src) => {
                            self.write_var(*dest, self.symbols[src]);
                        }
                        LInstr::Call(name) => {
                            self.stats_mut().non_trivial += 1;
                            self.call(name.clone());
                        }
                        LInstr::Return => {
                            self.sp = sp;
                            return;
                        },
                        LInstr::Jump(l) => {
                            label = *l;
                            continue 'main_loop;
                        }
                        LInstr::Jcc(cond, args, l) => {
                            let args = args.iter().map(|p|self.env[p]).collect();
                            let jump =
                                self.condition(cond.clone(), args);
                            if jump {
                                label = *l;
                                continue 'main_loop;
                            }
                            self.stats_mut().non_trivial += 1;
                            self.stats_mut().branches += 1;
                        }
                        LInstr::Load{dest, addr, kind} => {
                            let val = self.load(self.env[addr], *kind);
                            self.write_var(*dest, val);
                            self.stats_mut().non_trivial += 1;
                            self.stats_mut().loads += 1;
                        }
                        LInstr::Store{val, addr, kind} => {
                            self.store(self.env[addr], self.env[val], *kind);
                            self.stats_mut().non_trivial += 1;
                            self.stats_mut().stores += 1;
                        }
                        LInstr::LoadLocal{dest, addr, kind} => {
                            let val = self.load(self.frame[addr], *kind);
                            self.write_var(*dest, val);
                            self.stats_mut().non_trivial += 1;
                            self.stats_mut().loads += 1;
                        }
                        LInstr::StoreLocal{val, addr, kind} => {
                            self.store(self.frame[addr], self.env[val], *kind);
                            self.stats_mut().non_trivial += 1;
                            self.stats_mut().stores += 1;
                        }
                    }
                }
            }

            label += 1;
        }
    }
}
