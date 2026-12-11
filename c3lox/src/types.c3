module c3lox;

alias Uint8 = char; // uint8_t / char
alias Int8 = ichar; // int8_t
alias Uint16 = ushort; // uint16_t
alias Int16 = short; // short / int16_t
alias Uint32 = uint; // uint32_t
alias Int32 = int; // int / long / int32_t
alias Uint64 = ulong; // uint64_t
alias Int64 = long; // long long
alias ParseFn = fn void(Vm*, bool);

// Native functions get their arguments as a slice of the VM stack
// instead of (argCount, Value* args).
alias NativeFn = fn Value(Value[] args);
