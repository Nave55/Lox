module c3lox;

import std::io;
import std::os;

fn void run_file(String path) => @pool() {
	char[]? con = file::load_temp(path);
	if (catch con) {
		io::eprintfn("Could not open file '%s'", path);
		os::exit(74);
	}

	// The VM's object list and globals live across the whole run (and across
	// REPL lines), so they use the heap allocator, not tmem.
	Vm vm;
	vm.init(mem);
	defer vm.free();
	if (catch err = vm.interpret(con)) {
		os::exit(err == COMPILE_ERROR ? 65 : 70);
	}
}

fn void repl() => @pool() {
	Vm vm;
	vm.init(mem);
	defer vm.free();

	io::printn("-----------------------------------------");
	io::printn("                 LOX REPL                ");
	io::printn("-----------------------------------------");
	for (;;) {
		@pool() {
			io::printf(">>> ");
			String line = io::treadline()!!;
			if (line == "cls") {
				io::print("\x1b[H\x1b[2J");
				continue;
			}
			if (line == ":q" || line == "exit") {
				return;
			}
			@catch(vm.interpret(line));
		};
	}
}

fn int main(String[] args) {
	if (args.len == 1) {
		repl();
	} else if (args.len == 2) {
		run_file(args[1]);
	} else {
		io::eprintn("TOO MANY ARGS: Can only take 1 arg");
		os::exit(64);
	}

	return 0;
}
