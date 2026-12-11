module c3lox;

import std::io;

constset ObjType : inline Uint8 {
	STRING = 0,
	IDENT,
	FUNC,
	NATIVE,
	CLOSURE,
	CLASS,
	INSTANCE,
	BOUND
}

struct ObjFunction {
	String name;   // empty for the top-level <script>
	Chunk chunk;
	sz arity;
}

union ObjData {
	String as_string; // heap-owned chars, like the book's ObjString
	String as_ident;
	ObjFunction as_func;
	NativeFn as_native;
}

struct Obj {
	ObjData data;
	ObjType tag;
}

macro obj_type(v) => as_obj(v).tag;

macro is_string(v) => is_obj(v) && obj_type(v) == STRING;
macro as_string(v) => as_obj(v).data.as_string;

macro is_ident(v) => is_obj(v) && obj_type(v) == IDENT;
macro as_ident(v) => as_obj(v).data.as_ident;

macro is_func(v) => is_obj(v) && obj_type(v) == FUNC;
macro as_func(v) => as_obj(v).data.as_func;

macro is_native(v) => is_obj(v) && obj_type(v) == NATIVE;
macro as_native(v) => as_obj(v).data.as_native;

// allocates object
fn Obj* Vm.allocate_obj(Vm* vm, ObjType type) {
	Obj* obj = (Obj*)mem_alloc(Obj::size);
	obj.tag = type;

	vm.objects.push(obj);
	return obj;
}

// Takes ownership of chars that are already heap-allocated with `mem`.
// (The book's takeString().)
fn Obj* Vm.take_string(Vm* vm, String chars) {
	Obj* obj = vm.allocate_obj(STRING);
	obj.data.as_string = chars;

	return obj;
}

// Copies chars (e.g. a lexeme pointing into the source) onto the heap.
// (The book's copyString().)
fn Obj* Vm.allocate_string(Vm* vm, String chars) {
	return vm.take_string(chars.copy(mem));
}

// allocates obj and a heap copy of the name.
// The lexeme points into the source, which (in the REPL) is freed after each
// line, but function chunks now keep these constants alive across lines.
fn Obj* Vm.allocate_ident(Vm* vm, String str) {
	Obj* obj = vm.allocate_obj(IDENT);
	obj.data.as_ident = str.copy(mem);

	return obj;
}

// allocates obj and chunk values in a blank state: no name, zero arity.
// Uses the heap allocator because functions outlive a single compile.
fn Obj* Vm.allocate_function(Vm* vm) {
	Obj* obj = vm.allocate_obj(FUNC);
	ObjFunction* func = &obj.data.as_func;
	func.name = "";
	func.arity = 0;
	func.chunk.init(mem);

	return obj;
}

fn Obj* Vm.allocate_native(Vm* vm, NativeFn function) {
	Obj* obj = vm.allocate_obj(NATIVE);
	obj.data.as_native = function;

	return obj;
}

fn void Obj.dealloc(Obj* object) {
	switch (object.tag) {
		case STRING: object.data.as_string.free(mem);
		case IDENT: object.data.as_ident.free(mem);
		case FUNC:
			ObjFunction* func = &object.data.as_func;
			func.chunk.dealloc();
			if (func.name.len > 0) func.name.free(mem);
		default: // NATIVE owns nothing extra
	}

	mem_dealloc(object, 0);
}

fn void print_function(ObjFunction* function) {
	if (function.name.len == 0) {
		io::printf("<script>");
		return;
	}
	io::printf("<fn %s>", function.name);
}

fn void print_object(Value val) {
	switch (obj_type(val)) {
		case STRING: io::printf("%s", as_string(val));
		case IDENT: io::printf("%s", as_ident(val));
		case FUNC: print_function(&as_obj(val).data.as_func);
		case NATIVE: io::printf("<native fn>");
	}
}
