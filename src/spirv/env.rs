use rspirv::dr::*;
use rspirv::spirv::{Op, Word};

use super::types::*;

#[derive(Clone)]
pub struct Env {
    /// Map the type identifiers to their type construction
    pub types: TypeCtx,

    /// Return the type and value of each global variables. Represent compile time known values.
    /// Those values are not present in the final executable, instead they are directly inlined in
    /// the instruction flow when used.
    pub globals: Vec<Option<(Word, Vec<SWord>)>>,

    /// Runtime known values, each variables are present in the `data` or `bss` segment.
    pub variables: Vec<(String, Vec<SWord>)>,

    /// Name of the variables and function in the program
    pub names: Vec<Option<String>>,
}

pub fn up2(x: usize) -> usize {
    if x < 3 {return x;}
    usize::pow(2, usize::ilog2(x-1)+1)
}

impl Env {
    pub fn new() -> Self {
        Self {
            types: TypeCtx::new(),
            globals: Vec::new(),
            variables: Vec::new(),
            names: Vec::new(),
        }
    }

    pub fn get_global(&self, x: Word) -> Word {
        self.globals[x as usize].as_ref().unwrap().0
    }

    pub fn get_global_data(&self, x: Word) -> &[SWord] {
        &self.globals[x as usize].as_ref().unwrap().1
    }

    pub fn add_name(&mut self, x: Word, name: String) {
        while self.names.len() as u32 <= x {self.names.push(None);}
        if self.names[x as usize].is_some() { return; }
        self.names[x as usize] = Some(name);
    }

    pub fn get_name(&mut self, x: Word) -> Option<&String> {
        while self.names.len() as u32 <= x {self.names.push(None);}
        self.names[x as usize].as_ref()
    }

    pub fn add_global(&mut self, x: Word, ty: Word, vec: Vec<SWord>) {
        while self.globals.len() as u32 <= x {self.globals.push(None);}
        self.globals[x as usize] = Some((ty, vec.clone()));

        print!("c{x} := ");
        for i in 0..vec.len() {
            if i != 0 { print!(", "); }
            print!("{}", vec[i]);
        }

        println!();
    }


    pub fn add_type_array(&mut self, instr: &Instruction) {
        let items = instr.operands[0].unwrap_id_ref();
        let count = self.get_global_data(instr.operands[1].unwrap_id_ref())[0].clone();
        self.types.add_type_array(instr.result_id.unwrap(), items, count);
    }

    pub fn add_variable(&mut self, instr: &Instruction) {
        let ty = instr.result_type.unwrap();

        let raw_type: u32 = if let Type::Pointer(raw) = self.types.get(ty) { *raw }
        else { unreachable!() };

        let size = self.types.get_words(raw_type);

        let mut vec = vec![];
        for i in 0..size {
            if instr.operands.len() > i + 1 {
                let op = instr.operands[i+1].unwrap_id_ref();
                vec.push(self.get_global_data(op)[0].clone());
            } else {
                vec.push(SWord::Int(0));
            }
        }

        let id = instr.result_id.unwrap();
        let name = if let Some(name) = self.get_name(id) { name.clone() }
        else {format!("__anonymous{}", self.variables.len())};

        self.add_global(id, ty, vec![SWord::Addr(name.clone(), 0)]);
        self.variables.push((name, vec));
    }

    pub fn add_constant(&mut self, instr: &Instruction) {
        let ty = instr.result_type.unwrap();
        let mut words = vec![];

        for op in instr.operands.iter() {
            words.push(SWord::Int(op.unwrap_literal_bit32().cast_signed()));
        }

        self.add_global(instr.result_id.unwrap(), ty, words);
    }

    pub fn add_constant_null(&mut self, instr: &Instruction) {
        let ty = instr.result_type.unwrap();

        let size = self.types.get_words(ty);

        let mut ret = vec![];
        for _ in 0..size { ret.push(SWord::Int(0)); }

        self.add_global(instr.result_id.unwrap(), ty, ret);
    }

    pub fn add_constant_true(&mut self, instr: &Instruction) {
        let ty = instr.result_type.unwrap();

        self.add_global(instr.result_id.unwrap(), ty, vec![SWord::Int(1)]);
    }

    pub fn compose_element(&mut self, buf: &mut Vec<SWord>, item: SWord, offset: usize) {
        while buf.len() < offset / 4 { buf.push(SWord::Int(0)); }

        if offset % 4 == 0 {
            buf.push(item);
            return;
        }

        let SWord::Int(x) = item else {panic!("unaligned reference")};

        if buf.len() != offset / 4 { buf.push(SWord::Int(0)); }
        let SWord::Int(y) = item else {panic!("unaligned reference")};

        let bits = (offset % 4) * 8;
        let mask = (1i32 << bits) - 1;
        let nmask = !mask;

        buf[offset / 4] = SWord::Int((y & mask) | ((x << bits) & nmask));
        buf.push(SWord::Int((x >> (32 - bits)) & mask));
    }

    pub fn add_constant_composite(&mut self, instr: &Instruction) {
        let ty = instr.result_type.unwrap();
        let id = instr.result_id.unwrap();

        let mut array = vec![];
        match self.types.get(ty).clone() {
            Type::Array{items, count} => {
                let size = self.types.get_size(items);

                for i in 0..count {
                    let idx = instr.operands[i].unwrap_id_ref() as usize;

                    for j in 0..self.types.get_words(items) {
                        let item: SWord =
                            self.globals[idx]
                            .as_ref().unwrap().1[j].clone();
                        self.compose_element(&mut array, item, size*i + j*4);
                    }
                }

            }
            Type::Struct{fields, offsets, ..} => {
                assert!(fields.len() == instr.operands.len());

                for i in 0..fields.len() {
                    let idx = instr.operands[i].unwrap_id_ref() as usize;

                    for j in 0..self.types.get_words(fields[i]) {
                        let item: SWord =
                            self.globals[idx]
                            .as_ref().unwrap().1[j].clone();
                        self.compose_element(&mut array, item, offsets[i] + j*4);
                    }
                }
            }
            _ => unreachable!("not a composite type")
        }

        let size = self.types.get_words(ty);
        while array.len() < size { array.push(SWord::Int(0)); }
        while array.len() > size { array.pop(); }

        self.add_global(id, ty, array);
    }

    pub fn add_constant_false(&mut self, instr: &Instruction) {
        let ty = instr.result_type.unwrap();

        self.add_global(instr.result_id.unwrap(), ty, vec![SWord::Int(0)]);
    }

    pub fn add_spec_constant_op(&mut self, _instr: &Instruction) {
        // TODO: fixme
        unreachable!();
    }

    pub fn build(&mut self, block: &Vec<Instruction>) {
        for instr in block.iter() {
            //println!("\n{:?}", instr);

            match instr.class.opcode {
                Op::TypeVoid => _ = self.types.add_type(instr.result_id.unwrap(), Type::Void),
                Op::TypeBool => _ = self.types.add_type(instr.result_id.unwrap(), Type::Bool),
                Op::TypeInt => _ = self.types.add_type_int(instr),
                Op::TypeArray => _ = self.add_type_array(instr),
                Op::TypePointer => _ = self.types.add_type_pointer(instr),
                Op::TypeFloat => _ = self.types.add_type_float(instr),
                Op::TypeFunction => _ = self.types.add_type_function(instr),
                Op::TypeStruct => _ = self.types.add_type_struct(instr),
                Op::ConstantNull => _ = self.add_constant_null(instr),
                Op::ConstantTrue | Op::SpecConstantTrue => _ = self.add_constant_true(instr),
                Op::ConstantFalse | Op::SpecConstantFalse => _ = self.add_constant_false(instr),
                Op::SpecConstant | Op::Constant => _ = self.add_constant(instr),
                Op::Variable => _ = self.add_variable(instr),
                Op::SpecConstantOp => _ = self.add_spec_constant_op(instr),
                Op::ConstantComposite | Op::SpecConstantComposite =>
                    _ = self.add_constant_composite(instr),
                _ => unreachable!("\n{:?}\n", instr),
            }
        }
    }
}
