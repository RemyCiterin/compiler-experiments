use compiler_experiments::*;

use std::collections::HashMap;

use std::io::prelude::*;

use builder;

use ssa::*;

pub fn into_ssa(table: &mut ssa::SymbolTable<COp, CCond>) {
    for (_, section) in table.symbols.iter_mut() {
        match section {
            ssa::Section::Text(cfg) => {
                let mut to_ssa =
                    into_ssa::IntoSsaTransform::new(&cfg);
                to_ssa.run(cfg);
            }
            _ => {}
        }
    }
}

pub fn optimize(table: &mut ssa::SymbolTable<COp, CCond>) {
    for (name, section) in table.symbols.iter_mut() {
        match section {
            ssa::Section::Text(cfg) => {
                let mut mem2reg = mem_to_reg::MemToReg::new(&cfg);
                mem2reg.run(cfg);

                let mut simplifier = simplify_ssa::Simplifier::new(&cfg);
                simplifier.run(cfg);

                instcombine::combine_instructions(cfg);

                tail_call_elim::tail_call_elim(name, cfg);

                let mut gvn = gvn::ValueTable::new();
                gvn.run(cfg);

                let mut dce = dce::Dce::new();
                dce.run(cfg);

                cfg.gc();

                //licm::licm(cfg);

                let mut gvn = gvn::ValueTable::new();
                gvn.run(cfg);

                instcombine::combine_instructions(cfg);

                cfg.gc();
            }
            _ => {}
        }
    }
}

pub fn translate(table: ssa::SymbolTable<COp, CCond>) ->
    ssa::SymbolTable<arch::rv32::RvOp, arch::rv32::RvCond> {
    let mut symbols = HashMap::new();

    for (name, section) in table.symbols.into_iter() {
        match section {
            ssa::Section::Text(cfg) => {
                let mut cfg = arch::rv32::translate(cfg);

                out_of_ssa::out_of_ssa(&mut cfg);

                symbols.insert(name, ssa::Section::Text(cfg));
            }
            ssa::Section::Data(v) =>
                _ = symbols.insert(name, ssa::Section::Data(v.clone())),
            ssa::Section::Bss(size) =>
                _ = symbols.insert(name, ssa::Section::Bss(size)),
        }
    }

    ssa::SymbolTable{symbols}
}

pub fn write(content: String, file_name: String) {
    let mut file = std::fs::File::create(file_name).unwrap();

    file.write_all(content.as_bytes()).unwrap();
}

const HELP_STRING: &'static str = "
    usage: compiler file_name input_dir output_dir
";

fn main() {
    let file_name = std::env::args().nth(1).expect(HELP_STRING);
    let input_dir = std::env::args().nth(2).expect(HELP_STRING);
    let output_dir = std::env::args().nth(3).expect(HELP_STRING);
    println!("{input_dir}/{file_name}.lang");
    let mut file = std::fs::File::open(
        format!("{input_dir}/{file_name}.lang")
    ).unwrap();

    let mut program: String = String::new();

    file.read_to_string(&mut program).unwrap();

    let parsed = parser::customlang::decl(&program);

    match &parsed {
        Err(peg::error::ParseError{location, ..}) => {
            let msg = format!("unexpected token");
            ast::show_error(&msg, &program, *location, *location);
            return;
        }
        _ => {}
    }

    let mut table =
        match builder::build(parsed.unwrap()) {
            Ok(table) => table,
            Err(err) => {
                builder::show_builder_error(&program, err);
                return;
            }
        };

    //println!("{program}");
    //println!("{table}");
    into_ssa(&mut table);
    optimize(&mut table);

    //table.pp_text();
    // write(format!("{table}"), format!("{file_name}.ir"));

    write(
        format!("{table}"),
        format!("{output_dir}/{file_name}.ir")
    );

    // let mut interp = interpreter::Interpreter::new(&table);
    // interp.interpret_function();
    // println!("{}", interp.stats);

    let rtl_table = translate(table);

    //rtl_table.pp_text();
    // write(format!("{rtl_table}"), format!("{file_name}.rtl"));

    write(
        format!("{rtl_table}"),
        format!("{output_dir}/{file_name}.rtl")
    );

    let ltl_table: ltl::LtlSymbolTable<arch::rv32::RvArch>
        = ltl::LtlSymbolTable::new(rtl_table);

    //println!("{ltl_table}");

    let mut interp =
        ltl::interpreter::Interpreter::new(&ltl_table);
    interp.interpret_function();
    for (name,stats) in interp.stats.iter() {
        println!("{name}: {stats}");
    }


    // for (name, stats) in interp.stats.iter() {
    //     println!("function {name}: {stats}\n");
    // }

    write(
        format!("{ltl_table}"),
        format!("{output_dir}/{file_name}.s")
    );

    let btl_table = crate::ltl::bundle::BtlSymbolTable::new(ltl_table);
    write(
        format!("{btl_table}"),
        format!("{output_dir}/{file_name}.vliw.s")
    );

    let mut interp =
        ltl::interpreter::BtlInterpreter::new(&btl_table, "main".to_string());
    interp.interpret_function();

    for (name,stats) in interp.stats.iter() {
        println!("{name}: {stats}");
    }

    file = std::fs::File::open(
        format!("test.spv")
    ).unwrap();

    let vec: Vec<u8> =
        file
        .bytes()
        .map(|r| r.unwrap())
        .collect();

    crate::spirv::parse_spirv_spec(&vec);
}
