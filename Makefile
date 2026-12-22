generate:
	RUST_BACKTRACE=1 cargo build
	cp ./target/release/compiler-experiments ./compiler


example/%.s: example/%.lang
	RUST_BACKTRACE=1 RUST_BACKTRACE=full cargo run -- $(@:example/%.s=%) example build

OCL_FLAGS = \
					 -target spir -emit-llvm -O2 -cl-std=CL3.0  -fno-vectorize -fno-slp-vectorize

LL_FLAGS = -emit-llvm -O2 -target riscv32

.PHONY: zig
zig:
	cp example/zig/test.bc build/main.bc
	cp example/zig/test.ll build/main.ll
	make example/brainfuck.s

.PHONY: opencl
opencl: clean
	# Generate the llvm bytecode for each the input files
	clang $(OCL_FLAGS) -Istdlib -c stdlib/malloc.c -o build/malloc.bc
	cp test.c build/test.c
	clang $(OCL_FLAGS) -c build/test.c -o build/test.bc -Istdlib
	# Link the llvm bytecode of all the inputs
	llvm-link build/*.bc -o build/main.bc
	# Generate a spirv file from the llvm bytecode
	llvm-spirv build/main.bc -o build/test.spv
	# Diassemble spirv and llvm bytecodes
	spirv-dis build/test.spv > build/test.asm
	# Run compiler
	make example/brainfuck.s

.PHONY: clean
clean:
	@rm -f ./test.bc
	@rm -f ./test.ll
	@rm -f ./test.asm
	@rm -f ./test.spv
	@rm -f ./build/*.bc
	@rm -f ./example/*.s
	@rm -f ./example/*.ir
	@rm -f ./example/*.rtl

.PHONY: test
test: example/*.s

.PHONY: all
all: example/brainfuck.s example/fibo.s example/mandelbrot.s example/eratosthene.s
