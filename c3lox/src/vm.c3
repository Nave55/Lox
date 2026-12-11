module c3lox;

import std::io;
import std::time;
import std::collections::list;
import std::collections::map;

// One ongoing function call. Instead of raw pointers into the chunk and the
// value stack, the frame keeps indexes: `ip` into its function's code and
// `slots` into vm.stack where this call's window begins.
struct CallFrame {
	ObjFunction* function;
	sz ip;
	sz slots;
}

struct Vm {
	CallFrame[FRAMES_MAX] frames;
	sz frame_count;
	Value[] stack; // heap-allocated, STACK_MAX long (too big for the C stack)
	sz stack_top;
	List{Obj*} objects;
	HashMap{String, Value} globals;
	Compiler compiler;
}

// ** natives **
fn Value clock_native(Value[] args) {
	// time::now() is microseconds since the epoch. Only differences matter
	// for benchmarking, so wall-clock time works fine here.
	return number_val((double)(long)time::now() / 1_000_000.0);
}

// allocations
fn void Vm.init(Vm* vm, Allocator alloc) {
	vm.stack = mem::new_array(Value, STACK_MAX);
	vm.objects.init(alloc, 16);
	vm.globals.init(alloc, 16);
	vm.reset_stack();

	vm.define_native("clock", &clock_native);
}

fn void Vm.reset_stack(Vm* vm) {
	vm.stack_top = 0;
	vm.frame_count = 0;
}

fn void Vm.runtime_error(Vm* vm, String format, args...) {
	io::eprintfn(format, ...args);

	// Stack trace, innermost call first.
	for (sz i = vm.frame_count - 1; i >= 0; i--) {
		CallFrame* frame      = &vm.frames[i];
		ObjFunction* function = frame.function;
		// ip already points past the failed instruction.
		sz instruction = frame.ip - 1;
		io::eprintf("[line %d] in ", function.chunk.lines[instruction]);
		if (function.name.len == 0) {
			io::eprintn("script");
		} else {
			io::eprintfn("%s()", function.name);
		}
	}

	vm.reset_stack();
}

// No GC yet, so there's no need for the book's push/pop dance here: every
// object is already tracked in vm.objects.
fn void Vm.define_native(Vm* vm, String name, NativeFn function) {
	vm.globals.set(name, obj_val(vm.allocate_native(function)));
}

// ** bytecode reading, relative to a frame **
macro Uint8 CallFrame.read_byte(CallFrame* frame) => frame.function.chunk.code[frame.ip++];
macro Value CallFrame.read_constant(CallFrame* frame) => frame.function.chunk.constants[frame.read_byte()];
macro String CallFrame.read_ident(CallFrame* frame) => as_ident(frame.read_constant());

macro sz CallFrame.read_short(CallFrame* frame) {
	frame.ip += 2;
	Chunk* chunk = &frame.function.chunk;
	return (sz)(chunk.code[frame.ip - 2] << 8 | chunk.code[frame.ip - 1]);
}

// c3fmt off
macro binary_fn(a, b, $op) {
	$switch ($op):
		$case '+': return a + b;
		$case '-': return a - b;
		$case '*': return a * b;
		$case '/': return a / b;
		$case '%': return a % b;
		$case '>': return a > b;
		$case '<': return a < b;
	$endswitch
}
// c3fmt on

macro void? @binary_op(#vm, #value_type, $op) {
	if (!is_num(#vm.peek(0)) || !is_num(#vm.peek(1))) {
		#vm.runtime_error("Operands must be numbers.");
		return RUNTIME_ERROR~;
	}

	double b = #vm.pop().val.as_num;
	double a = #vm.pop().val.as_num;
	#vm.push(#value_type(binary_fn(a, b, $op)));
}

// ** calls **
fn void? Vm.call(Vm* vm, ObjFunction* function, sz arg_count) {
	if (arg_count != function.arity) {
		vm.runtime_error("Expected %d arguments but got %d.", function.arity, arg_count);
		return RUNTIME_ERROR~;
	}

	if (vm.frame_count == FRAMES_MAX) {
		vm.runtime_error("Stack overflow.");
		return RUNTIME_ERROR~;
	}

	CallFrame* frame = &vm.frames[vm.frame_count++];
	frame.function = function;
	frame.ip       = 0;
	// The window starts at the callee itself (slot 0), so the arguments
	// already on the stack line up with the parameters (slots 1..n).
	frame.slots    = vm.stack_top - arg_count - 1;
}

fn void? Vm.call_value(Vm* vm, Value callee, sz arg_count) {
	if (is_obj(callee)) {
		switch (obj_type(callee)) {
			case FUNC:
				return vm.call(&as_obj(callee).data.as_func, arg_count);
			case NATIVE:
				NativeFn native = as_native(callee);
				sz args_start   = vm.stack_top - arg_count;
				Value result    = native(vm.stack[args_start:arg_count]);
				vm.stack_top    = args_start - 1; // drop args and the callee
				vm.push(result);
				return;
			default: // Non-callable object type.
		}
	}

	vm.runtime_error("Can only call functions and classes.");
	return RUNTIME_ERROR~;
}

fn void? Vm.run(Vm* vm) {
	// Cache the current frame; it has to be refreshed after every call/return.
	CallFrame* frame = &vm.frames[vm.frame_count - 1];

	for (;;) {
		$if $feat(DEBUG_TRACE_EXECUTION):
			io::printf("          ");
			for (sz i = 0; i < vm.stack_top; i++) {
				io::printf("[ ");
				print_value(vm.stack[i]);
				io::printf(" ]");
			}
			io::printn();
			frame.function.chunk.disassemble_instruction(frame.ip);
		$endif

		Uint8 instruction = frame.read_byte();
		switch (instruction) {
			case Op.CONSTANT:
				Value constant = frame.read_constant();
				vm.push(constant);
			case Op.NIL: vm.push(nil_val());
			case Op.TRUE: vm.push(bool_val(true));
			case Op.FALSE: vm.push(bool_val(false));
			case Op.POP: vm.pop();
			case Op.GET_LOCAL:
				Uint8 slot = frame.read_byte();
				vm.push(vm.stack[frame.slots + slot]);
			case Op.SET_LOCAL:
				Uint8 slot = frame.read_byte();
				vm.stack[frame.slots + slot] = vm.peek(0);
			case Op.GET_GLOBAL:
				String name = frame.read_ident();
				Value? value = vm.globals.get(name);
				if (catch value) {
					vm.runtime_error("Undefined variable '%s'.", name);
					return RUNTIME_ERROR~;
				}
				vm.push(value);
			case Op.DEFINE_GLOBAL:
				String name = frame.read_ident();
				vm.globals.set(name, vm.peek(0));
				vm.pop();
			case Op.SET_GLOBAL:
				String name = frame.read_ident();
				if (!vm.globals.set(name, vm.peek(0))) {
					vm.globals.remove(name);
					vm.runtime_error("Undefined variable '%s'.", name);
					return RUNTIME_ERROR~;
				}
			case Op.EQUAL:
				Value b = vm.pop();
				Value a = vm.pop();
				vm.push(bool_val(values_equal(a, b)));
			case Op.GREATER: @binary_op(vm, bool_val, '>')!;
			case Op.LESS: @binary_op(vm, bool_val, '<')!;
			case Op.ADD:
				if (is_string(vm.peek(0)) && is_string(vm.peek(1))) {
					vm.concatenate();
				} else if (is_num(vm.peek(0)) && is_num(vm.peek(1))) {
					@binary_op(vm, number_val, '+')!;
				} else {
					vm.runtime_error("Operands must be two numbers or two strings.");
					return RUNTIME_ERROR~;
				}
			case Op.SUBTRACT: @binary_op(vm, number_val, '-')!;
			case Op.MULTIPLY: @binary_op(vm, number_val, '*')!;
			case Op.DIVIDE: @binary_op(vm, number_val, '/')!;
			case Op.MODULO: @binary_op(vm, number_val, '%')!;
			case Op.NOT: vm.push(bool_val(is_falsey(vm.pop())));
			case Op.NEGATE:
				if (!is_num(vm.peek(0))) {
					vm.runtime_error("Operand must be a number");
					return RUNTIME_ERROR~;
				}
				vm.push(number_val(-as_num(vm.pop())));
			case Op.PRINT:
				print_value(vm.pop());
				io::printn();
			case Op.JUMP:
				sz offset = frame.read_short();
				frame.ip += offset;
			case Op.JUMP_IF_FALSE:
				sz offset = frame.read_short();
				if (is_falsey(vm.peek(0))) frame.ip += offset;
			case Op.JUMP_IF_TRUE:
				sz offset = frame.read_short();
				if (!is_falsey(vm.peek(0))) frame.ip += offset;
			case Op.LOOP:
				sz offset = frame.read_short();
				frame.ip -= offset;
			case Op.CALL:
				Uint8 arg_count = frame.read_byte();
				vm.call_value(vm.peek(arg_count), arg_count)!;
				frame = &vm.frames[vm.frame_count - 1];
			case Op.RETURN:
				Value result = vm.pop();
				vm.frame_count--;
				if (vm.frame_count == 0) {
					vm.pop(); // the top-level script function
					return;
				}

				// Discard the callee's whole window (args included),
				// then leave the result where the callee used to be.
				vm.stack_top = frame.slots;
				vm.push(result);
				frame = &vm.frames[vm.frame_count - 1];
		}
	}
}

fn void? Vm.interpret(Vm* vm, char[] source) {
	vm.reset_stack();
	Obj* function = compile(vm, source)!;

	vm.push(obj_val(function));
	vm.call(&function.data.as_func, 0)!;
	return vm.run();
}

fn void Vm.push(Vm* vm, Value value) => vm.stack[vm.stack_top++] = value;
fn Value Vm.pop(Vm* vm) => vm.stack[--vm.stack_top];

fn Value Vm.peek(Vm* vm, sz distance) => vm.stack[vm.stack_top - distance - 1];
fn bool is_falsey(Value value) => is_nil(value) || (is_bool(value) && !as_bool(value));

// Builds a brand-new string; neither operand is modified.
fn void Vm.concatenate(Vm* vm) {
	String b = as_string(vm.pop());
	String a = as_string(vm.pop());

	char[] chars = mem::new_array(char, a.len + b.len);
	chars[0:a.len] = a[..];
	chars[a.len:b.len] = b[..];

	vm.push(obj_val(vm.take_string((String)chars)));
}
