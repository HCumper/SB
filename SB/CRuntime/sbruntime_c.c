#include "sbruntime_c.h"

#if defined(_WIN32)
#define WIN32_LEAN_AND_MEAN
#include <windows.h>
#include <conio.h>
#endif

static int sb_runtime_initialized = 0;
static const long sb_ql_epoch_offset = 283996800L;
typedef struct DynamicFrame DynamicFrame;
typedef struct GlobalBinding GlobalBinding;
typedef struct ErrorFrame ErrorFrame;

struct DynamicFrame
{
    DynamicBinding* bindings;
    int binding_count;
    DynamicFrame* next;
};

struct GlobalBinding
{
    const char* name;
    Cell* cell;
    GlobalBinding* next;
};

struct ErrorFrame
{
    jmp_buf* target;
    ErrorFrame* next;
};

static DynamicFrame* sb_dynamic_frames = NULL;
static GlobalBinding* sb_global_bindings = NULL;
static ErrorFrame* sb_error_frames = NULL;
static int sb_error_number = 0;
static int sb_error_line = 0;
static int sb_error_retry_line = 0;
static int sb_error_continue_line = 0;
static const char* sb_error_name = "";
static const char* sb_error_description = "";
static int sb_beeping = 0;
static const char* sb_array_dimensions_key = "__sb_dims__";

static int try_parse_int_strict(const char* raw, int* value);
static int try_parse_float_strict(const char* raw, double* value);

static char* duplicate_string(const char* source)
{
    size_t length = source ? strlen(source) + 1 : 1;
    char* copy = (char*)malloc(length);
    if (!copy) exit(1);
    if (source) memcpy(copy, source, length);
    else copy[0] = '\0';
    return copy;
}

static char* duplicate_substring(const char* source, size_t length)
{
    char* copy = (char*)malloc(length + 1);
    if (!copy) exit(1);
    memcpy(copy, source, length);
    copy[length] = '\0';
    return copy;
}

static int ci_compare(const char* left, const char* right)
{
    while (*left && *right)
    {
        int diff = toupper((unsigned char)*left) - toupper((unsigned char)*right);
        if (diff != 0) return diff;
        left++;
        right++;
    }
    return toupper((unsigned char)*left) - toupper((unsigned char)*right);
}

static int ci_starts_with(const char* value, const char* prefix)
{
    while (*prefix)
    {
        if (toupper((unsigned char)*value) != toupper((unsigned char)*prefix)) return 0;
        value++;
        prefix++;
    }
    return 1;
}

static int is_graphics_builtin_name(const char* name)
{
    return ci_compare(name, "CLEAR") == 0
        || ci_compare(name, "WIDTH") == 0
        || ci_compare(name, "PAN") == 0
        || ci_compare(name, "PALETTE") == 0
        || ci_compare(name, "PLOT") == 0
        || ci_compare(name, "POINT") == 0
        || ci_compare(name, "POINT_R") == 0
        || ci_compare(name, "DRAW") == 0
        || ci_compare(name, "DLINE") == 0
        || ci_compare(name, "LINE_R") == 0
        || ci_compare(name, "CIRCLE_R") == 0
        || ci_compare(name, "ELLIPSE_R") == 0
        || ci_compare(name, "ARC_R") == 0
        || ci_compare(name, "FILL") == 0
        || ci_compare(name, "PENDOWN") == 0
        || ci_compare(name, "PENUP") == 0
        || ci_compare(name, "TURN") == 0
        || ci_compare(name, "TURNTO") == 0;
}

static void raise_unsupported_builtin_function(const char* name)
{
    char message[256];
    if (is_graphics_builtin_name(name))
    {
        snprintf(message, sizeof(message), "Graphics built-in function '%s' is not supported by the generated C backend yet.", name);
    }
    else if (ci_compare(name, "GETENV$") == 0 || ci_compare(name, "INKEY") == 0 || ci_compare(name, "INKEY$") == 0 || ci_compare(name, "KEYROW") == 0)
    {
        snprintf(message, sizeof(message), "Interactive or environment built-in function '%s' is not supported by the generated C backend yet.", name);
    }
    else
    {
        snprintf(message, sizeof(message), "Built-in function '%s' is not supported by the generated C backend yet.", name);
    }

    runtime_not_supported(message);
}

static void raise_unsupported_builtin_statement(const char* name)
{
    char message[256];
    if (is_graphics_builtin_name(name))
    {
        snprintf(message, sizeof(message), "Graphics built-in statement '%s' is not supported by the generated C backend yet.", name);
    }
    else if (ci_starts_with(name, "TURBO"))
    {
        snprintf(message, sizeof(message), "Turbo toolkit built-in statement '%s' is not supported by the generated C backend yet.", name);
    }
    else
    {
        snprintf(message, sizeof(message), "Built-in statement '%s' is not supported by the generated C backend yet.", name);
    }

    runtime_not_supported(message);
}

void sb_runtime_init(void)
{
    if (sb_runtime_initialized) return;
    CP_Initialise();
    srand((unsigned int)time(NULL));
    sb_runtime_initialized = 1;
}

void sb_push_error_frame(jmp_buf* target)
{
    ErrorFrame* frame = (ErrorFrame*)malloc(sizeof(ErrorFrame));
    if (!frame) exit(1);
    frame->target = target;
    frame->next = sb_error_frames;
    sb_error_frames = frame;
}

void sb_pop_error_frame(void)
{
    ErrorFrame* frame = sb_error_frames;
    if (!frame) return;
    sb_error_frames = frame->next;
    free(frame);
}

/* RETRY and CONTINUE leave a handler from inside a statement's frame; its scope restores the
   frames it had when the error was dispatched. */
void* sb_error_frame_mark(void)
{
    return sb_error_frames;
}

void sb_error_frames_restore(void* mark)
{
    while (sb_error_frames && (void*)sb_error_frames != mark) sb_pop_error_frame();
}

void sb_record_error_context(int line, int retry_line, int continue_line)
{
    sb_error_line = line;
    sb_error_retry_line = retry_line;
    sb_error_continue_line = continue_line;
}

void sb_raise_error(int number, const char* name, const char* description)
{
    sb_error_number = number;
    sb_error_name = name ? name : "";
    sb_error_description = description ? description : "";

    if (sb_error_frames && sb_error_frames->target)
    {
        longjmp(*sb_error_frames->target, 1);
    }

    fprintf(stderr, "%s\n", sb_error_description[0] ? sb_error_description : "Runtime error");
    exit(1);
}

void sb_fail_last_error(void)
{
    sb_raise_error(sb_error_number != 0 ? sb_error_number : -19, sb_error_name[0] ? sb_error_name : "ERR_NI", sb_error_description[0] ? sb_error_description : "Runtime error");
}

int sb_last_error_number(void) { return sb_error_number; }
int sb_last_error_line(void) { return sb_error_line; }
const char* sb_last_error_name(void) { return sb_error_name; }
const char* sb_last_error_description(void) { return sb_error_description; }

Cell make_cell(Value value)
{
    Cell cell = { value, 0, 0 };
    return cell;
}

Value make_null(void) { Value v = { TYPE_NULL, 0, 0.0, NULL, NULL }; return v; }
Value make_int(int value) { Value v = { TYPE_INT, value, (double)value, NULL, NULL }; return v; }
Value make_float(double value) { Value v = { TYPE_FLOAT, 0, value, NULL, NULL }; return v; }
Value make_string(const char* value) { Value v = { TYPE_STRING, 0, 0.0, duplicate_string(value ? value : ""), NULL }; return v; }
Value make_array(void) { Value v = { TYPE_ARRAY, 0, 0.0, NULL, NULL }; return v; }

void runtime_not_supported(const char* message)
{
    sb_raise_error(-19, "ERR_NI", message);
}

Value unsupported_dynamic_read(const char* name)
{
    char message[256];
    snprintf(message, sizeof(message), "Dynamic scoped read '%s' is not supported by the generated C backend yet.", name);
    runtime_not_supported(message);
    return make_null();
}

Value unsupported_dynamic_write(const char* name)
{
    char message[256];
    snprintf(message, sizeof(message), "Dynamic scoped write '%s' is not supported by the generated C backend yet.", name);
    runtime_not_supported(message);
    return make_null();
}

Value invalid_reference_actual_value(const char* message)
{
    sb_raise_error(-15, "ERR_BP", message);
    return make_null();
}

ParamBinding make_value_arg(Value value)
{
    ParamBinding binding;
    binding.is_ref = 0;
    binding.invalid_ref = 0;
    binding.invalid_ref_message = NULL;
    binding.ref_cell = NULL;
    binding.value = value;
    return binding;
}

ParamBinding make_ref_arg(Cell* cell)
{
    ParamBinding binding;
    binding.is_ref = 1;
    binding.invalid_ref = 0;
    binding.invalid_ref_message = NULL;
    binding.ref_cell = cell;
    binding.value = make_null();
    return binding;
}

ParamBinding make_invalid_ref_arg(const char* message)
{
    ParamBinding binding;
    binding.is_ref = 0;
    binding.invalid_ref = 1;
    binding.invalid_ref_message = message;
    binding.ref_cell = NULL;
    binding.value = make_null();
    return binding;
}

Cell* bind_parameter(const ParamBinding* binding, Cell* local_cell)
{
    if (binding->invalid_ref)
    {
        sb_raise_error(-15, "ERR_BP", binding->invalid_ref_message ? binding->invalid_ref_message : "Parameter requires a writable argument.");
        return local_cell;
    }

    if (binding->is_ref && binding->ref_cell != NULL)
    {
        return binding->ref_cell;
    }

    local_cell->value = binding->value;
    return local_cell;
}

void push_dynamic_frame(DynamicBinding* bindings, int binding_count)
{
    DynamicFrame* frame = (DynamicFrame*)malloc(sizeof(DynamicFrame));
    if (!frame) exit(1);
    frame->bindings = bindings;
    frame->binding_count = binding_count;
    frame->next = sb_dynamic_frames;
    sb_dynamic_frames = frame;
}

void pop_dynamic_frame(void)
{
    DynamicFrame* frame = sb_dynamic_frames;
    if (!frame) return;
    sb_dynamic_frames = frame->next;
    free(frame);
}

void register_global(const char* name, Cell* cell)
{
    GlobalBinding* binding = sb_global_bindings;
    while (binding)
    {
        if (ci_compare(binding->name, name) == 0)
        {
            binding->cell = cell;
            return;
        }
        binding = binding->next;
    }

    binding = (GlobalBinding*)malloc(sizeof(GlobalBinding));
    if (!binding) exit(1);
    binding->name = name;
    binding->cell = cell;
    binding->next = sb_global_bindings;
    sb_global_bindings = binding;
}

Cell* lookup_dynamic_cell(const char* name)
{
    DynamicFrame* frame = sb_dynamic_frames;
    while (frame)
    {
        int index;
        for (index = 0; index < frame->binding_count; index++)
        {
            if (ci_compare(frame->bindings[index].name, name) == 0)
            {
                return frame->bindings[index].cell;
            }
        }
        frame = frame->next;
    }

    {
        GlobalBinding* binding = sb_global_bindings;
        while (binding)
        {
            if (ci_compare(binding->name, name) == 0)
            {
                return binding->cell;
            }
            binding = binding->next;
        }
    }

    {
        char message[256];
        snprintf(message, sizeof(message), "Dynamic storage '%s' does not exist.", name);
        runtime_not_supported(message);
    }

    return NULL;
}

/* A float as an integer: SuperBASIC rounds to the nearest, and halves upwards (2.5 is 3, -2.5 is -2). */
static double round_to_integer(double value) { return floor(value + 0.5); }

int as_int(Value value)
{
    int parsed;
    switch (value.type)
    {
        case TYPE_INT: return value.int_value;
        case TYPE_FLOAT: return (int)round_to_integer(value.float_value);
        case TYPE_STRING: return (value.string_value && try_parse_int_strict(value.string_value, &parsed)) ? parsed : 0;
        default: return 0;
    }
}

/* A value as a 16-bit integer. One that does not fit is SuperBASIC's overflow error. */
int as_integer(Value value)
{
    double number = value.type == TYPE_FLOAT ? round_to_integer(value.float_value) : (double)as_int(value);
    if (number < -32768.0 || number > 32767.0) sb_raise_error(-18, "ERR_OV", "Overflow");
    return (int)number;
}

double as_double(Value value)
{
    double parsed;
    switch (value.type)
    {
        case TYPE_INT: return (double)value.int_value;
        case TYPE_FLOAT: return value.float_value;
        case TYPE_STRING: return (value.string_value && try_parse_float_strict(value.string_value, &parsed)) ? parsed : 0.0;
        default: return 0.0;
    }
}

/* A number as SuperBASIC writes it, which is how the QL ROM's CN.FTOD writes a float: rounded to
   7 significant digits; from .1 to 999999.9 in fixed form with no leading or trailing zeros (.5,
   -2.25, 123456.7), otherwise in E form (1E6, 1.234568E7, 5E-2). Integers fit 16 bits on the QL,
   where they come out the same either way. */
static void format_ql_number(double value, char* buffer, size_t size)
{
    char scientific[32];
    char digits[8];
    const char* sign = value < 0 ? "-" : "";
    int exponent;
    int kept;
    if (value == 0.0) { snprintf(buffer, size, "0"); return; }
    if (value != value || value - value != 0.0) { snprintf(buffer, size, "%g", value); return; }
    /* d.dddddde+xx: the 7 digits, rounded, and the exponent of the first. */
    snprintf(scientific, sizeof scientific, "%.6e", fabs(value));
    digits[0] = scientific[0];
    memcpy(digits + 1, scientific + 2, 6);
    digits[7] = '\0';
    exponent = atoi(strchr(scientific, 'e') + 1);
    for (kept = 7; kept > 1 && digits[kept - 1] == '0'; kept--) {}
    if (exponent >= -1 && exponent <= 5)
    {
        int whole = exponent + 1;
        if (kept > whole)
            snprintf(buffer, size, "%s%.*s.%.*s", sign, whole, digits, kept - whole, digits + whole);
        else
            snprintf(buffer, size, "%s%.*s", sign, whole, digits);
    }
    else if (kept > 1)
        snprintf(buffer, size, "%s%c.%.*sE%d", sign, digits[0], kept - 1, digits + 1, exponent);
    else
        snprintf(buffer, size, "%s%cE%d", sign, digits[0], exponent);
}

const char* as_string(Value value)
{
    static char buffers[16][256];
    static int next_buffer = 0;
    char* buffer = buffers[next_buffer++ % 16];
    switch (value.type)
    {
        case TYPE_STRING: return value.string_value ? value.string_value : "";
        case TYPE_INT: format_ql_number((double)value.int_value, buffer, 256); return buffer;
        case TYPE_FLOAT: format_ql_number(value.float_value, buffer, 256); return buffer;
        case TYPE_NULL: return "";
        default: return "<array>";
    }
}

Value coerce_assignment_value(ValueType target_type, Value value)
{
    switch (target_type)
    {
        case TYPE_INT: return make_int(as_integer(value));
        case TYPE_FLOAT: return make_float(as_double(value));
        case TYPE_STRING: return make_string(as_string(value));
        default: return value;
    }
}

int is_true(Value value)
{
    if (value.type == TYPE_STRING) return value.string_value && value.string_value[0] != '\0';
    if (value.type == TYPE_ARRAY) return 1;
    return fabs(as_double(value)) > 0.0000001;
}

Value negate_value(Value value) { return make_float(-as_double(value)); }
/* NOT, AND, OR and XOR are logical: any number but 0 is true, and the result is 1 or 0. */
Value logical_not_value(Value value) { return make_int(as_double(value) == 0.0); }
Value logical_and_value(Value left, Value right) { return make_int(as_double(left) != 0.0 && as_double(right) != 0.0); }
Value logical_or_value(Value left, Value right) { return make_int(as_double(left) != 0.0 || as_double(right) != 0.0); }
Value logical_xor_value(Value left, Value right) { return make_int((as_double(left) != 0.0) != (as_double(right) != 0.0)); }
Value bitwise_not_value(Value value) { return make_int(~as_integer(value)); }

/* Division by zero, SQRT(-1) and the like are overflow errors. */
static Value finite_value(double value)
{
    if (value - value != 0.0) sb_raise_error(-18, "ERR_OV", "Overflow");
    return make_float(value);
}

Value concat_value(Value left, Value right)
{
    const char* left_text = as_string(left);
    const char* right_text = as_string(right);
    size_t left_length = strlen(left_text);
    size_t right_length = strlen(right_text);
    char* buffer = (char*)malloc(left_length + right_length + 1);
    if (!buffer) exit(1);
    memcpy(buffer, left_text, left_length);
    memcpy(buffer + left_length, right_text, right_length + 1);
    return make_string(buffer);
}

/* + adds numbers, converting a string operand as SuperBASIC does: "2026"+1 is 2027. & concatenates. */
Value add_value(Value left, Value right) { return finite_value(as_double(left) + as_double(right)); }
Value subtract_value(Value left, Value right) { return finite_value(as_double(left) - as_double(right)); }
Value multiply_value(Value left, Value right) { return finite_value(as_double(left) * as_double(right)); }
Value divide_value(Value left, Value right) { return finite_value(as_double(left) / as_double(right)); }
Value power_value(Value left, Value right) { return finite_value(pow(as_double(left), as_double(right))); }
/* DIV rounds down, and MOD has the divisor's sign. Dividing by zero is SuperBASIC's overflow error,
   which WHEN ERROR can trap. */
static int floor_divide(int left, int right)
{
    int quotient;
    if (right == 0) sb_raise_error(-18, "ERR_OV", "Overflow");
    quotient = left / right;
    return left % right != 0 && (left < 0) != (right < 0) ? quotient - 1 : quotient;
}
Value integer_divide_value(Value left, Value right) { return make_int(floor_divide(as_integer(left), as_integer(right))); }
Value modulo_value(Value left, Value right) { int dividend = as_integer(left); int divisor = as_integer(right); return make_int(dividend - divisor * floor_divide(dividend, divisor)); }
Value bitwise_and_value(Value left, Value right) { return make_int(as_integer(left) & as_integer(right)); }
Value bitwise_or_value(Value left, Value right) { return make_int(as_integer(left) | as_integer(right)); }
Value bitwise_xor_value(Value left, Value right) { return make_int(as_integer(left) ^ as_integer(right)); }

/* Where a character sorts in the QL ROM: codes from 128, then the full stop, digits, letters
   (AaBb...), the underscore, and the other characters in code order. */
static int character_rank(int character)
{
    if (character >= 128) return character - 65536;
    if (character == '.') return 0;
    if (character >= '0' && character <= '9') return 1 + character - '0';
    if (character >= 'A' && character <= 'Z') return 11 + 2 * (character - 'A');
    if (character >= 'a' && character <= 'z') return 12 + 2 * (character - 'a');
    return character == '_' ? 63 : 64 + character;
}

static int is_digit(char character) { return character >= '0' && character <= '9'; }

/* A number inside a string: its whole digits without leading zeros, and its fraction without
   trailing ones. */
typedef struct NumberText { const char* whole; int whole_length; const char* fraction; int fraction_length; } NumberText;

static int starts_number(const char* text) { return is_digit(text[0]) || (text[0] == '.' && is_digit(text[1])); }

static const char* read_number(const char* text, NumberText* number)
{
    while (*text == '0') text++;
    number->whole = text;
    while (is_digit(*text)) text++;
    number->whole_length = (int)(text - number->whole);
    number->fraction = text;
    number->fraction_length = 0;
    if (*text == '.')
    {
        number->fraction = ++text;
        while (is_digit(*text)) text++;
        number->fraction_length = (int)(text - number->fraction);
        while (number->fraction_length > 0 && number->fraction[number->fraction_length - 1] == '0') number->fraction_length--;
    }
    return text;
}

static int compare_numbers(const NumberText* left, const NumberText* right)
{
    int shorter = left->fraction_length < right->fraction_length ? left->fraction_length : right->fraction_length;
    int order = left->whole_length - right->whole_length;
    if (order == 0) order = memcmp(left->whole, right->whole, (size_t)left->whole_length);
    if (order == 0) order = memcmp(left->fraction, right->fraction, (size_t)shorter);
    return order != 0 ? order : left->fraction_length - right->fraction_length;
}

/* Compares strings as the QL ROM does (UT.CSTR): negative, zero or positive. Numbers inside the
   strings compare by value, so "a9" comes before "a10" and "1" equals "01". '==' ignores case;
   '=', '<' and the others do not. */
static int compare_strings(int ignore_case, const char* left, const char* right)
{
    while (*left && *right)
    {
        int order;
        if (starts_number(left) && starts_number(right))
        {
            NumberText left_number;
            NumberText right_number;
            left = read_number(left, &left_number);
            right = read_number(right, &right_number);
            order = compare_numbers(&left_number, &right_number);
        }
        else
        {
            int a = (unsigned char)*left++;
            int b = (unsigned char)*right++;
            if (ignore_case && a < 128) a = toupper(a);
            if (ignore_case && b < 128) b = toupper(b);
            order = character_rank(a) - character_rank(b);
        }
        if (order != 0) return order;
    }
    return (*left != 0) - (*right != 0);
}

static int compare_values(Value left, Value right)
{
    if (left.type == TYPE_STRING || right.type == TYPE_STRING) return compare_strings(0, as_string(left), as_string(right));
    {
        double l = as_double(left);
        double r = as_double(right);
        return (l > r) - (l < r);
    }
}
Value compare_equal(Value left, Value right) { return make_int(compare_values(left, right) == 0); }
/* SuperBASIC '==': strings equal ignoring case (QDOS comparison type 3); floats equal to within
   127 units of a QL float's 31-bit mantissa at the larger operand's exponent, about 1 part in
   10^7 (Turbo's mosteq_float); integers exactly. */
Value compare_almost_equal(Value left, Value right)
{
    if (left.type == TYPE_STRING || right.type == TYPE_STRING)
    {
        return make_int(compare_strings(1, as_string(left), as_string(right)) == 0);
    }
    if (left.type == TYPE_INT && right.type == TYPE_INT) return make_int(left.int_value == right.int_value);
    {
        double l = as_double(left);
        double r = as_double(right);
        double larger = fabs(l) > fabs(r) ? fabs(l) : fabs(r);
        int exponent;
        if (l == r) return make_int(1);
        frexp(larger, &exponent); /* larger = m * 2^exponent, 0.5 <= m < 1, as a QL float */
        return make_int(fabs(l - r) <= ldexp(127.0, exponent - 31));
    }
}
Value compare_not_equal(Value left, Value right) { return make_int(compare_values(left, right) != 0); }
Value compare_less_than(Value left, Value right) { return make_int(compare_values(left, right) < 0); }
Value compare_less_than_or_equal(Value left, Value right) { return make_int(compare_values(left, right) <= 0); }
Value compare_greater_than(Value left, Value right) { return make_int(compare_values(left, right) > 0); }
Value compare_greater_than_or_equal(Value left, Value right) { return make_int(compare_values(left, right) >= 0); }

/* a$ INSTR b$ is where a$ is found in b$, counting from 1, or 0. It ignores case. */
Value instr_value(Value left, Value right)
{
    const char* sought = as_string(left);
    const char* text = as_string(right);
    size_t length = strlen(sought);
    size_t start;
    size_t i;
    for (start = 0; start + length <= strlen(text); start++)
    {
        for (i = 0; i < length && toupper((unsigned char)sought[i]) == toupper((unsigned char)text[start + i]); i++) {}
        if (i == length) return make_int((int)start + 1);
    }
    return make_int(0);
}
Value slice_range_value(Value left, Value right) { (void)left; return right; }
Value unsupported_unary(const char* name, Value value) { runtime_not_supported(name); return value; }
Value unsupported_binary(const char* name, Value left, Value right) { runtime_not_supported(name); return left; }

/* Character 0 of a DIMmed string is its length, and those past its text read as spaces. */
Value get_string_char_value(Cell* source, int one_based_index)
{
    const char* text = as_string(source->value);
    int length = (int)strlen(text);
    char character[2] = { ' ', '\0' };

    if (one_based_index >= 1 && one_based_index <= length) character[0] = text[one_based_index - 1];
    else if (!source->has_max_length) return make_string("");
    else if (one_based_index == 0) return make_int(length);
    else if (one_based_index < 0 || one_based_index > source->max_length) sb_raise_error(-4, "ERR_OR", "Out of range");
    return make_string(duplicate_string(character));
}

/* Changes a character of the text. Room that DIM made past the text can be written to, but the
   string's length stays as it is. */
void set_string_char_value(Cell* target, int one_based_index, Value replacement)
{
    const char* existing = as_string(target->value);
    const char* replacement_text = as_string(replacement);

    if (one_based_index >= 1 && one_based_index <= (int)strlen(existing))
    {
        char* buffer = duplicate_string(existing);
        buffer[one_based_index - 1] = replacement_text[0] ? replacement_text[0] : ' ';
        target->value = make_string(buffer);
    }
    else if (one_based_index < 1 || !target->has_max_length || one_based_index > target->max_length)
    {
        sb_raise_error(-4, "ERR_OR", "Out of range");
    }
}

/* a$(start TO finish) = value. A null start is the first character, and a null finish the end. Only
   characters of the text change, a short value being filled out with spaces. */
void set_string_slice(Cell* target, Value start, Value finish, Value replacement)
{
    char* text = duplicate_string(as_string(target->value));
    const char* source = as_string(replacement);
    int length = (int)strlen(text);
    int first = start.type == TYPE_NULL ? 1 : as_int(start);
    int last = finish.type != TYPE_NULL ? as_int(finish) : target->has_max_length ? target->max_length : length;
    int in_range = target->has_max_length ? first <= last && last <= target->max_length : first <= length && first <= last + 1;
    int i;
    if (first < 1 || !in_range) sb_raise_error(-4, "ERR_OR", "Out of range");
    for (i = first; i <= last && i <= length; i++) text[i - 1] = *source ? *source++ : ' ';
    target->value = make_string(text);
}

/* Stores a string, cut to the length DIM gave the variable. */
void store_string(Cell* cell, Value value)
{
    char* text = duplicate_string(as_string(value));
    if (cell->has_max_length && strlen(text) > (size_t)cell->max_length) text[cell->max_length] = '\0';
    cell->value = make_string(text);
}

#define SB_MAX_SUBSCRIPTS 16

static int read_subscripts(int count, va_list args, int* indexes)
{
    int i;
    if (count > SB_MAX_SUBSCRIPTS) sb_raise_error(-15, "ERR_BP", "Bad parameter");
    for (i = 0; i < count; i++) indexes[i] = as_int(va_arg(args, Value));
    return count;
}

static ArrayEntry* find_entry(ArrayEntry* entry, const char* key)
{
    while (entry && strcmp(entry->key, key) != 0) entry = entry->next;
    return entry;
}

static ArrayEntry* add_entry(Cell* array_cell, const char* key)
{
    ArrayEntry* entry = (ArrayEntry*)calloc(1, sizeof(ArrayEntry));
    if (!entry) exit(1);
    entry->key = duplicate_string(key);
    entry->cell = make_cell(make_null());
    entry->next = array_cell->value.array_value;
    array_cell->value.array_value = entry;
    return entry;
}

/* Finds the element with these subscripts. The last bound of a string array is the length of its
   elements, so with DIM a$(2,3), a$(1) is a string and a$(1,2) its second character: then character
   is set to its position, and otherwise to -1. */
static Cell* find_element(Cell* array_cell, const int* indexes, int count, int* character)
{
    char key[SB_MAX_SUBSCRIPTS * 13];
    size_t length = 0;
    ArrayEntry* bounds;
    ArrayEntry* entry;
    int bound_count;
    int i;

    if (array_cell->value.type != TYPE_ARRAY) array_cell->value = make_array();
    bounds = find_entry(array_cell->value.array_value, sb_array_dimensions_key);
    *character = -1;
    if (bounds)
    {
        bound_count = bounds->holds_strings ? bounds->dimension_count - 1 : bounds->dimension_count;
        if (bounds->holds_strings && count == bounds->dimension_count) *character = indexes[--count];
        for (i = 0; count == bound_count && i < count; i++)
            if (indexes[i] < 0 || indexes[i] > bounds->dimensions[i]) sb_raise_error(-4, "ERR_OR", "Out of range");
    }
    key[0] = '\0';
    for (i = 0; i < count; i++)
        length += (size_t)snprintf(key + length, sizeof key - length, i == 0 ? "%d" : ",%d", indexes[i]);
    entry = find_entry(array_cell->value.array_value, key);
    if (!entry)
    {
        entry = add_entry(array_cell, key);
        if (bounds && bounds->holds_strings)
        {
            int size = bounds->dimensions[bounds->dimension_count - 1];
            entry->cell.value = make_string("");
            entry->cell.has_max_length = 1;
            entry->cell.max_length = size + size % 2;
        }
        else if (bounds) entry->cell.value = make_int(0);
    }
    return &entry->cell;
}

Cell* get_array_cell(Cell* array_cell, int count, ...)
{
    va_list args;
    int indexes[SB_MAX_SUBSCRIPTS];
    int character;
    va_start(args, count);
    read_subscripts(count, args, indexes);
    va_end(args);
    return find_element(array_cell, indexes, count, &character);
}

Value get_array_value(Cell* array_cell, int count, ...)
{
    va_list args;
    int indexes[SB_MAX_SUBSCRIPTS];
    int character;
    Cell* element;
    va_start(args, count);
    read_subscripts(count, args, indexes);
    va_end(args);
    element = find_element(array_cell, indexes, count, &character);
    return character < 0 ? element->value : get_string_char_value(element, character);
}

void set_array_value(Cell* array_cell, Value value, int count, ...)
{
    va_list args;
    int indexes[SB_MAX_SUBSCRIPTS];
    int character;
    Cell* element;
    va_start(args, count);
    read_subscripts(count, args, indexes);
    va_end(args);
    if (array_cell->value.type == TYPE_STRING && count == 1)
    {
        set_string_char_value(array_cell, indexes[0], value);
        return;
    }
    element = find_element(array_cell, indexes, count, &character);
    if (character >= 0) set_string_char_value(element, character, value);
    else if (value.type == TYPE_STRING) store_string(element, value);
    else element->value = value;
}

static void set_array_dimensions(Cell* array_cell, int holds_strings, int count, const int* dimensions)
{
    ArrayEntry* entry;
    if (array_cell->value.type != TYPE_ARRAY) array_cell->value = make_array();
    entry = find_entry(array_cell->value.array_value, sb_array_dimensions_key);
    if (!entry) entry = add_entry(array_cell, sb_array_dimensions_key);
    entry->dimensions = (int*)malloc((size_t)count * sizeof(int));
    if (!entry->dimensions) exit(1);
    memcpy(entry->dimensions, dimensions, (size_t)count * sizeof(int));
    entry->dimension_count = count;
    entry->holds_strings = holds_strings;
}

void register_array_dimensions(Cell* array_cell, int holds_strings, int count, ...)
{
    va_list args;
    int dimensions[SB_MAX_SUBSCRIPTS];
    int i;
    if (count <= 0 || count > SB_MAX_SUBSCRIPTS) return;
    va_start(args, count);
    for (i = 0; i < count; i++) dimensions[i] = va_arg(args, int);
    va_end(args);
    set_array_dimensions(array_cell, holds_strings, count, dimensions);
}

static int dimension_size(Value value)
{
    int size = as_integer(value);
    if (size < 0) sb_raise_error(-4, "ERR_OR", "Out of range");
    return size;
}

/* DIM empties the array and gives it its size, every time it runs. */
void dimension_array(Cell* array_cell, int holds_strings, int count, ...)
{
    va_list args;
    int dimensions[SB_MAX_SUBSCRIPTS];
    int i;
    if (count > SB_MAX_SUBSCRIPTS) sb_raise_error(-15, "ERR_BP", "Bad parameter");
    va_start(args, count);
    for (i = 0; i < count; i++) dimensions[i] = dimension_size(va_arg(args, Value));
    va_end(args);
    array_cell->value = make_array();
    set_array_dimensions(array_cell, holds_strings, count, dimensions);
}

void dimension_string(Cell* cell, Value length)
{
    int size = dimension_size(length);
    cell->value = make_string("");
    cell->has_max_length = 1;
    cell->max_length = size + size % 2;
}

ForLoop make_for_loop(Cell* variable, int is_integer, const Value* values, const int* widths, int item_count)
{
    ForLoop loop;
    memset(&loop, 0, sizeof loop);
    loop.variable = variable;
    loop.is_integer = is_integer;
    loop.values = values;
    loop.widths = widths;
    loop.item_count = item_count;
    return loop;
}

/* How far a FOR variable may be from the end and still count as there: 1/4096 of the power of two
   within the step. */
static double for_loop_tolerance(double step)
{
    int exponent;
    frexp(step, &exponent); /* step = m * 2^exponent, 0.5 <= m < 1 */
    return ldexp(1.0, exponent - 13);
}

/* Whether a FOR range has a pass for this value. A step of 0 gives one pass, and only when the start
   is below the end. */
static int for_loop_covers(double value, double end, double step)
{
    if (step == 0.0) return value < end;
    return (step > 0.0 ? value - end : end - value) <= for_loop_tolerance(step);
}

static void set_for_variable(ForLoop* loop, double value)
{
    loop->variable->value = loop->is_integer ? make_int((int)round_to_integer(value)) : make_float(value);
}

/* Sets the variable for the next pass, or returns 0 when there is none. A range steps on from the
   variable, which the body may have changed. As in the ROM, a value within the tolerance of the end
   becomes the end, so 0 TO 1 STEP .1 ends at 1 exactly. After the last pass the variable keeps the
   value it had there, and a range with no pass still sets it to its start. */
int next_for_pass(ForLoop* loop)
{
    if (loop->in_range && loop->step != 0.0)
    {
        double value = as_double(loop->variable->value) + loop->step;
        if (for_loop_covers(value, loop->end, loop->step))
        {
            set_for_variable(loop, fabs(value - loop->end) <= for_loop_tolerance(loop->step) ? loop->end : value);
            return 1;
        }
    }
    while (loop->item < loop->item_count)
    {
        const Value* item = loop->values;
        double start = as_double(item[0]);
        int width = loop->widths[loop->item++];
        loop->values += width;
        loop->in_range = width > 1;
        set_for_variable(loop, start);
        if (!loop->in_range) return 1;
        loop->end = as_double(item[1]);
        loop->step = as_double(item[2]);
        if (for_loop_covers(start, loop->end, loop->step)) return 1;
    }
    loop->in_range = 0;
    return 0;
}

int get_array_dimension(Value array_value, int one_based_dimension)
{
    ArrayEntry* entry;
    if (array_value.type != TYPE_ARRAY || one_based_dimension < 1) return 0;
    entry = find_entry(array_value.array_value, sb_array_dimensions_key);
    return entry && one_based_dimension <= entry->dimension_count ? entry->dimensions[one_based_dimension - 1] : 0;
}

static long current_ql_seconds(void)
{
    return (long)time(NULL) + sb_ql_epoch_offset;
}

static struct tm ql_seconds_to_tm(long seconds)
{
    time_t unix_time = (time_t)(seconds - sb_ql_epoch_offset);
    struct tm result;
#if defined(_WIN32)
    gmtime_s(&result, &unix_time);
#else
    gmtime_r(&unix_time, &result);
#endif
    return result;
}

static Value make_formatted_time(long seconds, const char* format)
{
    static char buffer[64];
    struct tm time_parts = ql_seconds_to_tm(seconds);
    strftime(buffer, sizeof(buffer), format, &time_parts);
    return make_string(buffer);
}

static Value peek_memory(int address, int width)
{
    sb_runtime_init();
    switch (width)
    {
        case 1:
            return make_int((int)((unsigned char)SB_Peek(address)));
        case 2:
            return make_int((int)((unsigned short)SB_Peek_W(address)));
        case 4:
            return make_int((int)SB_Peek_L(address));
        default:
            runtime_not_supported("Unsupported memory width.");
            return make_null();
    }
}

static void poke_memory(int address, int value, int width)
{
    sb_runtime_init();
    switch (width)
    {
        case 1:
            SB_Poke(address, value);
            break;
        case 2:
            SB_Poke_W(address, value);
            break;
        case 4:
            SB_Poke_L(address, value);
            break;
        default:
            runtime_not_supported("Unsupported memory width.");
            break;
    }
}

static int normalize_channel_id(Value channel, int default_channel)
{
    int id = channel.type == TYPE_NULL ? default_channel : as_int(channel);
#ifdef SB_CPORT_CHANNEL_COUNT
    if (id < 0 || id >= SB_CPORT_CHANNEL_COUNT)
        runtime_not_supported("Channel number is outside the supported range.");
#endif
    return id;
}

/* libcport exposes the channel table without its length. Grow the companion
   column table on demand, without imposing another limit on channel IDs. */
static int* print_columns;
static size_t print_channel_count;

static int* print_column(int channel_id)
{
    if (channel_id < 0) runtime_not_supported("Invalid output channel.");
    if ((size_t)channel_id >= print_channel_count)
    {
        size_t count = (size_t)channel_id + 1;
        int* columns = realloc(print_columns, count * sizeof(*columns));
        if (!columns) runtime_not_supported("Out of memory tracking PRINT columns.");
        memset(columns + print_channel_count, 0, (count - print_channel_count) * sizeof(*columns));
        print_columns = columns;
        print_channel_count = count;
    }
    return &print_columns[channel_id];
}

static int column_after_text(int column, const char* text)
{
    for (const unsigned char* p = (const unsigned char*)text; *p; ++p)
    {
        if (*p == '\n' || *p == '\r') column = 0;
        else if ((*p & 0xc0) != 0x80) ++column; /* one column per UTF-8 character */
    }
    return column;
}

static FILE* resolve_writer(Value channel)
{
    sb_runtime_init();
    int channel_id = normalize_channel_id(channel, 1);
    return FNO(channel_id) ? FNO(channel_id) : stdout;
}

static FILE* resolve_reader(Value channel)
{
    sb_runtime_init();
    int channel_id = normalize_channel_id(channel, 0);
    return FNO(channel_id) ? FNO(channel_id) : stdin;
}

static void close_channel_id(int channel_id)
{
    sb_runtime_init();
    _SB_Close(&sb_channo[channel_id]);
    *print_column(channel_id) = 0;
}

static void open_channel_id(int channel_id, const char* path, const char* mode)
{
    sb_runtime_init();
    if (_SB_Open(&sb_channo[channel_id], (char*)path, (char*)mode) != 0)
        runtime_not_supported("Unable to open channel path.");
    *print_column(channel_id) = 0;
}

static void require_cport_success(int status, const char* message)
{
    if (status != 0)
        runtime_not_supported(message);
}

static void copy_file_path(const char* source_path, const char* target_path)
{
    FILE* source;
    FILE* target;
    char buffer[4096];
    size_t bytes_read;

    if (source_path == NULL || *source_path == '\0' || target_path == NULL || *target_path == '\0')
        runtime_not_supported("COPY requires source and target paths.");

    source = fopen(source_path, "rb");
    if (source == NULL)
        runtime_not_supported("COPY could not open the source path.");

    target = fopen(target_path, "wb");
    if (target == NULL)
    {
        fclose(source);
        runtime_not_supported("COPY could not open the target path.");
    }

    while ((bytes_read = fread(buffer, 1, sizeof(buffer), source)) > 0)
    {
        if (fwrite(buffer, 1, bytes_read, target) != bytes_read)
        {
            fclose(source);
            fclose(target);
            runtime_not_supported("COPY failed while writing the target path.");
        }
    }

    if (ferror(source))
    {
        fclose(source);
        fclose(target);
        runtime_not_supported("COPY failed while reading the source path.");
    }

    fclose(source);
    fclose(target);
}

static void write_to_channel(Value channel, const char* text)
{
    FILE* writer = resolve_writer(channel);
    fputs(text, writer);
    int* column = print_column(normalize_channel_id(channel, 1));
    *column = column_after_text(*column, text);
    fflush(writer);
}

static void write_line_to_channel(Value channel, const char* text)
{
    FILE* writer = resolve_writer(channel);
    fputs(text, writer);
    fputc('\n', writer);
    *print_column(normalize_channel_id(channel, 1)) = 0;
    fflush(writer);
}

static char* trim_left_in_place(char* text)
{
    while (*text == ' ' || *text == '\t') text++;
    return text;
}

static void trim_right_in_place(char* text)
{
    size_t length = strlen(text);
    while (length > 0)
    {
        char ch = text[length - 1];
        if (ch != ' ' && ch != '\t' && ch != '\r' && ch != '\n')
            break;
        text[--length] = '\0';
    }
}

static char* trim_in_place(char* text)
{
    char* trimmed = trim_left_in_place(text);
    trim_right_in_place(trimmed);
    return trimmed;
}

static void split_input_buffer(void)
{
    char* cursor = sb_input_buffer;
    sb_input_part_count = 0;

    while (sb_input_part_count < 256)
    {
        char* segment_start = cursor;
        while (*cursor != '\0' && *cursor != ',')
            cursor++;

        if (*cursor == ',')
        {
            *cursor = '\0';
            sb_input_parts[sb_input_part_count++] = trim_in_place(segment_start);
            cursor++;
            continue;
        }

        sb_input_parts[sb_input_part_count++] = trim_in_place(segment_start);
        break;
    }

    if (sb_input_part_count == 0)
        sb_input_parts[sb_input_part_count++] = sb_input_buffer;
}

static int try_parse_int_strict(const char* raw, int* value)
{
    char* end = NULL;
    long parsed;

    if (raw == NULL || *raw == '\0')
        return 0;

    parsed = strtol(raw, &end, 10);
    if (end == raw || *end != '\0')
        return 0;

    *value = (int)parsed;
    return 1;
}

static int try_parse_float_strict(const char* raw, double* value)
{
    char* end = NULL;
    double parsed;

    if (raw == NULL || *raw == '\0')
        return 0;

    parsed = strtod(raw, &end);
    if (end == raw || *end != '\0')
        return 0;

    *value = parsed;
    return 1;
}

static int read_line_from_channel(Value channel, char* buffer, size_t size)
{
    FILE* reader = resolve_reader(channel);
    if (!fgets(buffer, (int)size, reader))
    {
        buffer[0] = '\0';
        return 0;
    }
    return 1;
}

static int channel_eof(int channel_id)
{
    int next_char;
    sb_runtime_init();
    if (!FNO(channel_id)) return 1;
    if (feof(FNO(channel_id))) return 1;
    next_char = fgetc(FNO(channel_id));
    if (next_char == EOF) return 1;
    ungetc(next_char, FNO(channel_id));
    return 0;
}

/* Uses up a key pressed at the console, if there is one. */
static int runtime_key_pressed(void)
{
#if defined(_WIN32)
    if (_kbhit())
    {
        int key = _getch();
        if (key == 0 || key == 0xE0) _getch();
        return 1;
    }
#endif
    return 0;
}

/* Waits for a key or for so many of the QL's 50 frames a second. A negative number waits for a key as
   long as it takes. Where the console's keys cannot be read, that takes a line of input. */
static void runtime_pause(int frames)
{
    clock_t ticks_per_frame = CLOCKS_PER_SEC / 50;
    clock_t end_time = (clock() / ticks_per_frame + frames) * ticks_per_frame;
#if defined(_WIN32)
    DWORD console_mode;
    int reads_keys = GetConsoleMode(GetStdHandle(STD_INPUT_HANDLE), &console_mode) != 0;
#else
    int reads_keys = 0;
#endif
    if (frames < 0 && !reads_keys)
    {
        int character;
        do character = getchar(); while (character != EOF && character != '\n');
        return;
    }
    while (!(reads_keys && runtime_key_pressed()) && (frames < 0 || clock() < end_time))
    {
#if defined(_WIN32)
        Sleep(10);
#endif
    }
}

static Value string_left(Value source_value, int length)
{
    const char* source = as_string(source_value);
    size_t source_length = strlen(source);
    size_t clamped = (size_t)((length < 0) ? 0 : length);
    if (clamped > source_length) clamped = source_length;
    return make_string(duplicate_substring(source, clamped));
}

static Value string_right(Value source_value, int length)
{
    const char* source = as_string(source_value);
    size_t source_length = strlen(source);
    size_t clamped = (size_t)((length < 0) ? 0 : length);
    if (clamped > source_length) clamped = source_length;
    return make_string(duplicate_substring(source + (source_length - clamped), clamped));
}

static Value string_mid(Value source_value, int start, int count, int has_count)
{
    const char* source = as_string(source_value);
    size_t source_length = strlen(source);
    size_t zero_based = (size_t)((start <= 1) ? 0 : start - 1);
    if (zero_based > source_length) zero_based = source_length;
    size_t available = source_length - zero_based;
    size_t length = has_count ? (size_t)((count < 0) ? 0 : count) : available;
    if (length > available) length = available;
    return make_string(duplicate_substring(source + zero_based, length));
}

/* FILL$: the first two characters of the string, repeated to the given length. */
static Value fill_string(Value text_value, int length)
{
    const char* text = as_string(text_value);
    char* buffer;
    int i;
    if (length < 0 || !text[0]) sb_raise_error(-15, "ERR_BP", "Bad parameter");
    buffer = (char*)malloc((size_t)length + 1);
    if (!buffer) exit(1);
    for (i = 0; i < length; i++) buffer[i] = text[1] ? text[i % 2] : text[0];
    buffer[length] = '\0';
    return make_string(buffer);
}

static Value repl_string(Value source_value, Value replacement_value, int start, int count, int has_count)
{
    const char* source = as_string(source_value);
    const char* replacement = as_string(replacement_value);
    size_t source_length = strlen(source);
    size_t replacement_length = strlen(replacement);
    size_t zero_based = (size_t)((start <= 1) ? 0 : start - 1);
    if (zero_based > source_length) zero_based = source_length;
    size_t remove_length = has_count ? (size_t)((count < 0) ? 0 : count) : replacement_length;
    if (remove_length > source_length - zero_based) remove_length = source_length - zero_based;
    size_t total_length = zero_based + replacement_length + (source_length - zero_based - remove_length);
    char* buffer = (char*)malloc(total_length + 1);
    if (!buffer) exit(1);
    memcpy(buffer, source, zero_based);
    memcpy(buffer + zero_based, replacement, replacement_length);
    memcpy(buffer + zero_based + replacement_length, source + zero_based + remove_length, source_length - zero_based - remove_length);
    buffer[total_length] = '\0';
    return make_string(buffer);
}

Value invoke_builtin_function(const char* name, int arg_count, ...)
{
    va_list args;
    sb_runtime_init();
    va_start(args, arg_count);

    if (ci_compare(name, "ABS") == 0) { Value v = va_arg(args, Value); va_end(args); return make_float(fabs(as_double(v))); }
    if (ci_compare(name, "ACOS") == 0) { Value v = va_arg(args, Value); va_end(args); return finite_value(acos(as_double(v))); }
    if (ci_compare(name, "ACOT") == 0) { Value v = va_arg(args, Value); double n = as_double(v); va_end(args); return make_float(n == 0.0 ? (M_PI / 2.0) : atan(1.0 / n)); }
    if (ci_compare(name, "ADATE") == 0) { Value v = va_arg(args, Value); va_end(args); return make_int((int)(current_ql_seconds() + as_int(v))); }
    if (ci_compare(name, "ASC") == 0 || ci_compare(name, "CODE") == 0) { Value v = va_arg(args, Value); const char* text = as_string(v); va_end(args); return make_int(text[0] ? (unsigned char)text[0] : 0); }
    if (ci_compare(name, "ASIN") == 0) { Value v = va_arg(args, Value); va_end(args); return finite_value(asin(as_double(v))); }
    if (ci_compare(name, "ATAN") == 0) { Value v = va_arg(args, Value); va_end(args); return make_float(atan(as_double(v))); }
    if (ci_compare(name, "CHR$") == 0) { Value v = va_arg(args, Value); char text[2]; text[0] = (char)(as_int(v) & 255); text[1] = '\0'; va_end(args); return make_string(duplicate_string(text)); }
    if (ci_compare(name, "COS") == 0) { Value v = va_arg(args, Value); va_end(args); return make_float(cos(as_double(v))); }
    if (ci_compare(name, "COT") == 0) { Value v = va_arg(args, Value); va_end(args); return finite_value(1.0 / tan(as_double(v))); }
    if (ci_compare(name, "DATE") == 0) { va_end(args); return make_int((int)SB_Date()); }
    if (ci_compare(name, "DATE$") == 0) { long seconds = (arg_count > 0) ? as_int(va_arg(args, Value)) : current_ql_seconds(); va_end(args); return make_formatted_time(seconds, "%Y %b %d %H:%M:%S"); }
    if (ci_compare(name, "DAY$") == 0) { long seconds = (arg_count > 0) ? as_int(va_arg(args, Value)) : current_ql_seconds(); va_end(args); return make_formatted_time(seconds, "%A"); }
    if (ci_compare(name, "DEG") == 0) { Value v = va_arg(args, Value); va_end(args); return make_float(as_double(v) * 180.0 / M_PI); }
    if (ci_compare(name, "EOF") == 0) { Value v = va_arg(args, Value); va_end(args); return make_int(channel_eof(as_int(v)) ? 1 : 0); }
    if (ci_compare(name, "ERLIN") == 0) { va_end(args); return make_int(sb_last_error_line()); }
    if (ci_compare(name, "ERNUM") == 0) { va_end(args); return make_int(sb_last_error_number()); }
    if (ci_compare(name, "ERR_NC") == 0) { va_end(args); return make_int(ci_compare(sb_last_error_name(), "ERR_NC") == 0); }
    if (ci_compare(name, "ERR_NJ") == 0) { va_end(args); return make_int(ci_compare(sb_last_error_name(), "ERR_NJ") == 0); }
    if (ci_compare(name, "ERR_OM") == 0) { va_end(args); return make_int(ci_compare(sb_last_error_name(), "ERR_OM") == 0); }
    if (ci_compare(name, "ERR_OR") == 0) { va_end(args); return make_int(ci_compare(sb_last_error_name(), "ERR_OR") == 0); }
    if (ci_compare(name, "ERR_BO") == 0) { va_end(args); return make_int(ci_compare(sb_last_error_name(), "ERR_BO") == 0); }
    if (ci_compare(name, "ERR_NO") == 0) { va_end(args); return make_int(ci_compare(sb_last_error_name(), "ERR_NO") == 0); }
    if (ci_compare(name, "ERR_NF") == 0) { va_end(args); return make_int(ci_compare(sb_last_error_name(), "ERR_NF") == 0); }
    if (ci_compare(name, "ERR_EX") == 0) { va_end(args); return make_int(ci_compare(sb_last_error_name(), "ERR_EX") == 0); }
    if (ci_compare(name, "ERR_IU") == 0) { va_end(args); return make_int(ci_compare(sb_last_error_name(), "ERR_IU") == 0); }
    if (ci_compare(name, "ERR_EF") == 0) { va_end(args); return make_int(ci_compare(sb_last_error_name(), "ERR_EF") == 0); }
    if (ci_compare(name, "ERR_DF") == 0) { va_end(args); return make_int(ci_compare(sb_last_error_name(), "ERR_DF") == 0); }
    if (ci_compare(name, "ERR_BN") == 0) { va_end(args); return make_int(ci_compare(sb_last_error_name(), "ERR_BN") == 0); }
    if (ci_compare(name, "ERR_TE") == 0) { va_end(args); return make_int(ci_compare(sb_last_error_name(), "ERR_TE") == 0); }
    if (ci_compare(name, "ERR_FF") == 0) { va_end(args); return make_int(ci_compare(sb_last_error_name(), "ERR_FF") == 0); }
    if (ci_compare(name, "EXP") == 0) { Value v = va_arg(args, Value); va_end(args); return finite_value(exp(as_double(v))); }
    if (ci_compare(name, "ERR_NI") == 0) { va_end(args); return make_int(ci_compare(sb_last_error_name(), "ERR_NI") == 0); }
    if (ci_compare(name, "ERR_BP") == 0) { va_end(args); return make_int(ci_compare(sb_last_error_name(), "ERR_BP") == 0); }
    if (ci_compare(name, "ERR_FE") == 0) { va_end(args); return make_int(ci_compare(sb_last_error_name(), "ERR_FE") == 0); }
    if (ci_compare(name, "ERR_XP") == 0) { va_end(args); return make_int(ci_compare(sb_last_error_name(), "ERR_XP") == 0); }
    if (ci_compare(name, "ERR_OV") == 0) { va_end(args); return make_int(ci_compare(sb_last_error_name(), "ERR_OV") == 0); }
    if (ci_compare(name, "ERR_RO") == 0) { va_end(args); return make_int(ci_compare(sb_last_error_name(), "ERR_RO") == 0); }
    if (ci_compare(name, "ERR_BL") == 0) { va_end(args); return make_int(ci_compare(sb_last_error_name(), "ERR_BL") == 0); }
    if (ci_compare(name, "BEEPING") == 0) { va_end(args); return make_int(sb_beeping); }
    if (ci_compare(name, "DIMN") == 0)
    {
        /* DIMN(array) is DIMN(array, 1). */
        Value array_value = va_arg(args, Value);
        int dimension = arg_count > 1 ? as_int(va_arg(args, Value)) : 1;
        va_end(args);
        return make_int(get_array_dimension(array_value, dimension));
    }
    if (ci_compare(name, "FILL$") == 0) { Value text = va_arg(args, Value); Value count = va_arg(args, Value); va_end(args); return fill_string(text, as_int(count)); }
    if (ci_compare(name, "GETENV$") == 0) { Value v = va_arg(args, Value); const char* raw = getenv(as_string(v)); va_end(args); return make_string(raw ? raw : ""); }
    if (ci_compare(name, "INKEY") == 0) { va_end(args); return make_int(0); }
    if (ci_compare(name, "INKEY$") == 0) { va_end(args); return make_string(""); }
    if (ci_compare(name, "INT") == 0) { Value v = va_arg(args, Value); va_end(args); return make_int((int)floor(as_double(v))); }
    if (ci_compare(name, "KEYROW") == 0) { va_end(args); return make_int(0); }
    if (ci_compare(name, "LEN") == 0) { Value v = va_arg(args, Value); va_end(args); return make_int((int)strlen(as_string(v))); }
    if (ci_compare(name, "LEFT$") == 0) { Value text = va_arg(args, Value); Value count = va_arg(args, Value); va_end(args); return string_left(text, as_int(count)); }
    if (ci_compare(name, "LN") == 0) { Value v = va_arg(args, Value); va_end(args); return finite_value(log(as_double(v))); }
    if (ci_compare(name, "LOG") == 0 || ci_compare(name, "LOG10") == 0) { Value v = va_arg(args, Value); va_end(args); return finite_value(log10(as_double(v))); }
    if (ci_compare(name, "MID$") == 0)
    {
        Value text = va_arg(args, Value);
        Value start = va_arg(args, Value);
        Value count = arg_count > 2 ? va_arg(args, Value) : make_int(0);
        va_end(args);
        return string_mid(text, as_int(start), as_int(count), arg_count > 2);
    }
    if (ci_compare(name, "PEEK") == 0) { Value v = va_arg(args, Value); va_end(args); return peek_memory(as_int(v), 1); }
    if (ci_compare(name, "PEEK_W") == 0) { Value v = va_arg(args, Value); va_end(args); return peek_memory(as_int(v), 2); }
    if (ci_compare(name, "PEEK_L") == 0) { Value v = va_arg(args, Value); va_end(args); return peek_memory(as_int(v), 4); }
    if (ci_compare(name, "PI") == 0) { va_end(args); return make_float(M_PI); }
    if (ci_compare(name, "RAD") == 0) { Value v = va_arg(args, Value); va_end(args); return make_float(as_double(v) * M_PI / 180.0); }
    if (ci_compare(name, "RIGHT$") == 0) { Value text = va_arg(args, Value); Value count = va_arg(args, Value); va_end(args); return string_right(text, as_int(count)); }
    if (ci_compare(name, "RND") == 0)
    {
        if (arg_count == 0) { va_end(args); return make_float(SB_Rnd_f()); }
        if (arg_count == 2)
        {
            Value lower_value = va_arg(args, Value);
            Value upper_value = va_arg(args, Value);
            int lower = as_int(lower_value);
            int upper = as_int(upper_value);
            int minimum = lower < upper ? lower : upper;
            int maximum = lower < upper ? upper : lower;
            va_end(args);
            return make_int(SB_Rnd_i(minimum, maximum));
        }
        else
        {
            Value v = va_arg(args, Value);
            int upper = as_int(v);
            va_end(args);
            if (upper < 1) upper = 1;
            return make_int(SB_Rnd_i(1, upper));
        }
    }
    if (ci_compare(name, "REPL$") == 0)
    {
        Value source = va_arg(args, Value);
        Value replacement = va_arg(args, Value);
        Value start = va_arg(args, Value);
        Value count = arg_count > 3 ? va_arg(args, Value) : make_int(0);
        va_end(args);
        return repl_string(source, replacement, as_int(start), as_int(count), arg_count > 3);
    }
    if (ci_compare(name, "ROUND") == 0) { Value v = va_arg(args, Value); va_end(args); return make_int((int)round_to_integer(as_double(v))); }
    if (ci_compare(name, "SGN") == 0) { Value v = va_arg(args, Value); double n = as_double(v); va_end(args); return make_int(n > 0.0 ? 1 : (n < 0.0 ? -1 : 0)); }
    if (ci_compare(name, "SIN") == 0) { Value v = va_arg(args, Value); va_end(args); return make_float(sin(as_double(v))); }
    if (ci_compare(name, "SQRT") == 0) { Value v = va_arg(args, Value); va_end(args); return finite_value(sqrt(as_double(v))); }
    if (ci_compare(name, "STR$") == 0) { Value v = va_arg(args, Value); va_end(args); return make_string(as_string(v)); }
    if (ci_compare(name, "TAN") == 0) { Value v = va_arg(args, Value); va_end(args); return finite_value(tan(as_double(v))); }
    if (ci_compare(name, "TIME") == 0)
    {
        time_t now = time(NULL);
        struct tm current_time;
#if defined(_WIN32)
        localtime_s(&current_time, &now);
#else
        localtime_r(&now, &current_time);
#endif
        int seconds = current_time.tm_hour * 3600 + current_time.tm_min * 60 + current_time.tm_sec;
        if (arg_count > 0) seconds += as_int(va_arg(args, Value));
        va_end(args);
        seconds %= 86400;
        if (seconds < 0) seconds += 86400;
        return make_int(seconds);
    }
    if (ci_compare(name, "VAL") == 0) { Value v = va_arg(args, Value); va_end(args); return make_float(atof(as_string(v))); }

    va_end(args);
    raise_unsupported_builtin_function(name);
    return make_null();
}

void execute_builtin_statement(const char* name, Value channel, int arg_count, ...)
{
    va_list args;
    sb_runtime_init();
    va_start(args, arg_count);

    if (ci_compare(name, "PRINT") == 0)
    {
        /* PRINT separators arrive as marker strings (U+E000 PRINT_... U+E000, as UTF-8): a comma
           moves to the next 8-column zone, '!' gives a space unless at the start of the line,
           'TO n' moves to column n (the next argument), and a trailing ';' or ',' keeps the
           cursor on the line. Items that meet, after ';', are written one after the other. */
        static const char* print_comma = "\xEE\x80\x80" "PRINT_COMMA" "\xEE\x80\x80";
        static const char* print_continue = "\xEE\x80\x80" "PRINT_CONTINUE" "\xEE\x80\x80";
        static const char* print_pling = "\xEE\x80\x80" "PRINT_PLING" "\xEE\x80\x80";
        static const char* print_to = "\xEE\x80\x80" "PRINT_TO" "\xEE\x80\x80";
        FILE* writer = resolve_writer(channel);
        int i;
        int* channel_column = print_column(normalize_channel_id(channel, 1));
        int column = *channel_column;
        int newline = 1;
        for (i = 0; i < arg_count; i++)
        {
            Value value = va_arg(args, Value);
            const char* text = as_string(value);
            if (strcmp(text, print_comma) == 0)
            {
                int next = (column / 8 + 1) * 8;
                while (column < next) { fputc(' ', writer); column++; }
                continue;
            }
            if (strcmp(text, print_continue) == 0) { newline = 0; continue; }
            if (strcmp(text, print_pling) == 0)
            {
                if (column > 0) { fputc(' ', writer); column++; }
                continue;
            }
            if (strcmp(text, print_to) == 0)
            {
                if (i + 1 < arg_count)
                {
                    int target = as_int(va_arg(args, Value));
                    i++;
                    while (column < target) { fputc(' ', writer); column++; }
                }
                continue;
            }
            fputs(text, writer);
            column = column_after_text(column, text);
        }
        if (newline) fputc('\n', writer);
        *channel_column = newline ? 0 : column;
        fflush(writer);
        va_end(args);
        return;
    }

    if (ci_compare(name, "REFERENCE") == 0) { va_end(args); return; }
    if (ci_compare(name, "RANDOMISE") == 0)
    {
        double seed = arg_count == 0 ? (double)time(NULL) : (double)as_int(va_arg(args, Value));
        _SB_Randomise(seed);
        va_end(args);
        return;
    }
    if (ci_compare(name, "MODE") == 0) { SB_Mode(arg_count == 0 ? 4 : as_int(va_arg(args, Value))); va_end(args); return; }
    if (ci_compare(name, "PAUSE") == 0)
    {
        double frames = arg_count == 0 ? -1.0 : round_to_integer(as_double(va_arg(args, Value)));
        va_end(args);
        runtime_pause(frames < 0.0 ? -1 : frames > 32767.0 ? 32767 : (int)frames);
        return;
    }
    if (ci_compare(name, "FLUSH") == 0) { va_end(args); return; }
    if (ci_compare(name, "BEEP") == 0) { sb_beeping = 1; fputc('\a', stdout); fflush(stdout); va_end(args); return; }
    if (ci_compare(name, "POKE") == 0) { Value address = va_arg(args, Value); Value value = va_arg(args, Value); va_end(args); poke_memory(as_int(address), as_int(value), 1); return; }
    if (ci_compare(name, "POKE_W") == 0) { Value address = va_arg(args, Value); Value value = va_arg(args, Value); va_end(args); poke_memory(as_int(address), as_int(value), 2); return; }
    if (ci_compare(name, "POKE_L") == 0) { Value address = va_arg(args, Value); Value value = va_arg(args, Value); va_end(args); poke_memory(as_int(address), as_int(value), 4); return; }
    if (ci_compare(name, "OPEN") == 0 || ci_compare(name, "OPEN_NEW") == 0)
    {
        Value path = va_arg(args, Value);
        int channel_id = normalize_channel_id(channel, 3);
        open_channel_id(channel_id, as_string(path), ci_compare(name, "OPEN_NEW") == 0 ? "n+" : "r+");
        va_end(args);
        return;
    }
    if (ci_compare(name, "OPEN_IN") == 0)
    {
        Value path = va_arg(args, Value);
        int channel_id = normalize_channel_id(channel, 3);
        open_channel_id(channel_id, as_string(path), "r");
        va_end(args);
        return;
    }
    if (ci_compare(name, "APPEND") == 0)
    {
        Value path = va_arg(args, Value);
        int channel_id = normalize_channel_id(channel, 3);
        open_channel_id(channel_id, as_string(path), "a");
        va_end(args);
        return;
    }
    if (ci_compare(name, "CLOSE") == 0) { close_channel_id(normalize_channel_id(channel, 3)); va_end(args); return; }
    if (ci_compare(name, "DIR") == 0)
    {
        FILE* writer = resolve_writer(channel);
        char* target = arg_count > 0 ? (char*)as_string(va_arg(args, Value)) : "*";
        SB_Dir(writer, target);
        va_end(args);
        return;
    }
    if (ci_compare(name, "CLS") == 0)
    {
        SB_Cls(resolve_writer(channel), 0);
        *print_column(normalize_channel_id(channel, 1)) = 0;
        va_end(args);
        return;
    }
    if (ci_compare(name, "REPORT") == 0)
    {
        FILE* writer = resolve_writer(channel);
        if (arg_count == 0) fputs(sb_last_error_description(), writer);
        else fputs(as_string(va_arg(args, Value)), writer);
        fputc('\n', writer);
        *print_column(normalize_channel_id(channel, 1)) = 0;
        fflush(writer);
        va_end(args);
        return;
    }
    if (ci_compare(name, "WINDOW") == 0)
    {
        FILE* writer = resolve_writer(channel);
        int w = arg_count > 0 ? as_int(va_arg(args, Value)) : 0;
        int h = arg_count > 1 ? as_int(va_arg(args, Value)) : 0;
        int x = arg_count > 2 ? as_int(va_arg(args, Value)) : 0;
        int y = arg_count > 3 ? as_int(va_arg(args, Value)) : 0;
        require_cport_success(_SB_Window(writer, (short)w, (short)h, (short)x, (short)y), "WINDOW failed in generated C backend.");
        *print_column(normalize_channel_id(channel, 1)) = 0;
        va_end(args);
        return;
    }
    if (ci_compare(name, "AT") == 0)
    {
        FILE* writer = resolve_writer(channel);
        int line = arg_count > 0 ? as_int(va_arg(args, Value)) : 0;
        int column = arg_count > 1 ? as_int(va_arg(args, Value)) : 0;
        require_cport_success(_SB_At(writer, (short)line, (short)column), "AT failed in generated C backend.");
        *print_column(normalize_channel_id(channel, 1)) = column < 0 ? 0 : column;
        va_end(args);
        return;
    }
    if (ci_compare(name, "CURSOR") == 0)
    {
        FILE* writer = resolve_writer(channel);
        if (arg_count >= 4)
        {
            double x_origin = as_double(va_arg(args, Value));
            double y_origin = as_double(va_arg(args, Value));
            double x = as_double(va_arg(args, Value));
            double y = as_double(va_arg(args, Value));
            require_cport_success(SB_Cursor_gf(writer, x_origin, y_origin, x, y), "CURSOR failed in generated C backend.");
        }
        else
        {
            int x = arg_count > 0 ? as_int(va_arg(args, Value)) : 0;
            int y = arg_count > 1 ? as_int(va_arg(args, Value)) : 0;
            require_cport_success(SB_Cursor(writer, x, y), "CURSOR failed in generated C backend.");
        }
        va_end(args);
        return;
    }
    if (ci_compare(name, "CSIZE") == 0)
    {
        FILE* writer = resolve_writer(channel);
        int height = arg_count > 0 ? as_int(va_arg(args, Value)) : 0;
        int width = arg_count > 1 ? as_int(va_arg(args, Value)) : 0;
        require_cport_success(SB_Csize(writer, height, width), "CSIZE failed in generated C backend.");
        va_end(args);
        return;
    }
    if (ci_compare(name, "CHAR_USE") == 0 || ci_compare(name, "S_FONT") == 0)
    {
        FILE* writer = resolve_writer(channel);
        const char* font1 = arg_count > 0 ? as_string(va_arg(args, Value)) : "";
        const char* font2 = arg_count > 1 ? as_string(va_arg(args, Value)) : "";
        require_cport_success(SB_Set_Font(writer, (char*)font1, (char*)font2), "Font selection failed in generated C backend.");
        va_end(args);
        return;
    }
    if (ci_compare(name, "INK") == 0) { require_cport_success(_SB_Ink(resolve_writer(channel), (colour_t)as_int(va_arg(args, Value))), "INK failed in generated C backend."); va_end(args); return; }
    if (ci_compare(name, "PAPER") == 0) { require_cport_success(_SB_Paper(resolve_writer(channel), (colour_t)as_int(va_arg(args, Value))), "PAPER failed in generated C backend."); va_end(args); return; }
    if (ci_compare(name, "STRIP") == 0) { SB_Strip(resolve_writer(channel), as_int(va_arg(args, Value))); va_end(args); return; }
    if (ci_compare(name, "BORDER") == 0)
    {
        FILE* writer = resolve_writer(channel);
        int width = arg_count > 0 ? as_int(va_arg(args, Value)) : 1;
        int color = arg_count > 1 ? as_int(va_arg(args, Value)) : 0;
        require_cport_success(_SB_Border(writer, (short)width, (colour_t)color), "BORDER failed in generated C backend.");
        va_end(args);
        return;
    }
    if (ci_compare(name, "LINE") == 0)
    {
        FILE* writer = resolve_writer(channel);
        int x1 = as_int(va_arg(args, Value));
        int y1 = as_int(va_arg(args, Value));
        int x2 = as_int(va_arg(args, Value));
        int y2 = as_int(va_arg(args, Value));
        SB_Line(writer, x1, y1, x2, y2);
        va_end(args);
        return;
    }
    if (ci_compare(name, "CIRCLE") == 0)
    {
        FILE* writer = resolve_writer(channel);
        int x = as_int(va_arg(args, Value));
        int y = as_int(va_arg(args, Value));
        int radius = as_int(va_arg(args, Value));
        SB_Circle(writer, x, y, radius);
        va_end(args);
        return;
    }
    if (ci_compare(name, "BLOCK") == 0)
    {
        FILE* writer = resolve_writer(channel);
        int w = as_int(va_arg(args, Value));
        int h = as_int(va_arg(args, Value));
        int x = as_int(va_arg(args, Value));
        int y = as_int(va_arg(args, Value));
        int color = arg_count > 4 ? as_int(va_arg(args, Value)) : 0;
        require_cport_success(_SB_Block(writer, (short)w, (short)h, (short)x, (short)y, (colour_t)color), "BLOCK failed in generated C backend.");
        va_end(args);
        return;
    }
    if (ci_compare(name, "OVER") == 0) { SB_Over(resolve_writer(channel), as_int(va_arg(args, Value))); va_end(args); return; }
    if (ci_compare(name, "UNDER") == 0) { SB_Under(resolve_writer(channel), as_int(va_arg(args, Value))); va_end(args); return; }
    if (ci_compare(name, "FLASH") == 0) { SB_Flash(resolve_writer(channel), as_int(va_arg(args, Value))); va_end(args); return; }
    if (ci_compare(name, "SCROLL") == 0)
    {
        FILE* writer = resolve_writer(channel);
        int size = arg_count > 0 ? as_int(va_arg(args, Value)) : 0;
        int part = arg_count > 1 ? as_int(va_arg(args, Value)) : 0;
        require_cport_success(SB_Scroll(writer, size, part), "SCROLL failed in generated C backend.");
        va_end(args);
        return;
    }
    if (ci_compare(name, "RECOL") == 0)
    {
        FILE* writer = resolve_writer(channel);
        int colors[8] = { 0, 0, 0, 0, 0, 0, 0, 0 };
        int i;
        for (i = 0; i < arg_count && i < 8; i++)
            colors[i] = as_int(va_arg(args, Value));
        require_cport_success(SB_Recol(writer, colors[0], colors[1], colors[2], colors[3], colors[4], colors[5], colors[6], colors[7]), "RECOL failed in generated C backend.");
        va_end(args);
        return;
    }
    if (ci_compare(name, "SCALE") == 0)
    {
        FILE* writer = resolve_writer(channel);
        double scale = arg_count > 0 ? as_double(va_arg(args, Value)) : 0.0;
        double x_origin = arg_count > 1 ? as_double(va_arg(args, Value)) : 0.0;
        double y_origin = arg_count > 2 ? as_double(va_arg(args, Value)) : 0.0;
        require_cport_success(SB_Scale_f(writer, scale, x_origin, y_origin), "SCALE failed in generated C backend.");
        va_end(args);
        return;
    }
    if (ci_compare(name, "ARC") == 0)
    {
        FILE* writer = resolve_writer(channel);
        double x1 = arg_count > 0 ? as_double(va_arg(args, Value)) : 0.0;
        double y1 = arg_count > 1 ? as_double(va_arg(args, Value)) : 0.0;
        double x2 = arg_count > 2 ? as_double(va_arg(args, Value)) : 0.0;
        double y2 = arg_count > 3 ? as_double(va_arg(args, Value)) : 0.0;
        double angle = arg_count > 4 ? as_double(va_arg(args, Value)) : 0.0;
        require_cport_success(SB_Arc_f(writer, x1, y1, x2, y2, angle), "ARC failed in generated C backend.");
        va_end(args);
        return;
    }
    if (ci_compare(name, "ELLIPSE") == 0)
    {
        FILE* writer = resolve_writer(channel);
        double x = arg_count > 0 ? as_double(va_arg(args, Value)) : 0.0;
        double y = arg_count > 1 ? as_double(va_arg(args, Value)) : 0.0;
        double radius = arg_count > 2 ? as_double(va_arg(args, Value)) : 0.0;
        double eccentricity = arg_count > 3 ? as_double(va_arg(args, Value)) : 1.0;
        double angle = arg_count > 4 ? as_double(va_arg(args, Value)) : 0.0;
        require_cport_success(SB_Elipse_f(writer, x, y, radius, eccentricity, angle), "ELLIPSE failed in generated C backend.");
        va_end(args);
        return;
    }
    if (ci_compare(name, "DELETE") == 0)
    {
        const char* path = arg_count > 0 ? as_string(va_arg(args, Value)) : "";
        require_cport_success(SB_Delete((char*)path), "DELETE failed in generated C backend.");
        va_end(args);
        return;
    }
    if (ci_compare(name, "COPY") == 0 || ci_compare(name, "COPY_N") == 0)
    {
        const char* source_path = arg_count > 0 ? as_string(va_arg(args, Value)) : "";
        const char* target_path = arg_count > 1 ? as_string(va_arg(args, Value)) : "";
        copy_file_path(source_path, target_path);
        va_end(args);
        return;
    }
    if (ci_compare(name, "RENAME") == 0)
    {
        const char* old_name = arg_count > 0 ? as_string(va_arg(args, Value)) : "";
        const char* new_name = arg_count > 1 ? as_string(va_arg(args, Value)) : "";
        require_cport_success(SB_Rename((char*)old_name, (char*)new_name), "RENAME failed in generated C backend.");
        va_end(args);
        return;
    }
    if (ci_compare(name, "TRUNCATE") == 0)
    {
        require_cport_success(SB_Truncate(resolve_writer(channel)), "TRUNCATE failed in generated C backend.");
        va_end(args);
        return;
    }
    if (ci_compare(name, "SET_POSITION") == 0)
    {
        long offset = arg_count > 0 ? (long)as_int(va_arg(args, Value)) : 0L;
        if (fseek(resolve_writer(channel), offset, SEEK_SET) != 0)
        {
            va_end(args);
            runtime_not_supported("SET_POSITION failed in generated C backend.");
        }
        va_end(args);
        return;
    }
    if (ci_compare(name, "SET_CHANNEL") == 0)
    {
        int logical_channel = normalize_channel_id(channel, 1);
        chanid_t source_channel = (chanid_t)(arg_count > 0 ? as_int(va_arg(args, Value)) : logical_channel);
        FILE* source = fusechid(source_channel);
        if (source == NULL)
        {
            va_end(args);
            runtime_not_supported("SET_CHANNEL failed in generated C backend.");
        }
        sb_channo[logical_channel].fp = source;
        sb_channo[logical_channel].chanid = source_channel;
        va_end(args);
        return;
    }
    if (ci_compare(name, "RUN") == 0 || ci_compare(name, "LOAD") == 0 || ci_compare(name, "LRUN") == 0
        || ci_compare(name, "MERGE") == 0 || ci_compare(name, "MRUN") == 0 || ci_compare(name, "SAVE") == 0
        || ci_compare(name, "NEW") == 0)
    {
        va_end(args);
        runtime_not_supported("Program-management built-ins are not meaningful in generated C programs.");
    }
    if (ci_compare(name, "SEXEC") == 0 || ci_compare(name, "SBYTES") == 0 || ci_compare(name, "CALL") == 0
        || ci_compare(name, "MOVE") == 0 || ci_compare(name, "RESPR") == 0 || ci_compare(name, "LOADMEM") == 0
        || ci_compare(name, "SAVEMEM") == 0 || ci_compare(name, "SYSVAR") == 0)
    {
        va_end(args);
        runtime_not_supported("Built-in statement depends on host-specific behavior that is not supported by the generated C backend.");
    }
    va_end(args);
    raise_unsupported_builtin_statement(name);
}

void execute_input(Value channel, int prompt_count, ...)
{
    va_list args;
    int i;
    sb_runtime_init();
    int column = 0;
    va_start(args, prompt_count);
    /* The prompts are laid out by the PRINT markers among them, as PRINT's items are; prompts that
       meet, after ';', are written one after the other. */
    for (i = 0; i < prompt_count; i++)
    {
        Value prompt = va_arg(args, Value);
        const char* text = as_string(prompt);
        if (strcmp(text, "\xEE\x80\x80" "PRINT_CONTINUE" "\xEE\x80\x80") == 0) continue;
        if (strcmp(text, "\xEE\x80\x80" "PRINT_COMMA" "\xEE\x80\x80") == 0)
        {
            int next = (column / 8 + 1) * 8;
            while (column < next) { write_to_channel(channel, " "); column++; }
            continue;
        }
        if (strcmp(text, "\xEE\x80\x80" "PRINT_PLING" "\xEE\x80\x80") == 0)
        {
            if (column > 0) { write_to_channel(channel, " "); column++; }
            continue;
        }
        if (strcmp(text, "\xEE\x80\x80" "PRINT_NEWLINE" "\xEE\x80\x80") == 0)
        {
            write_to_channel(channel, "\n");
            column = 0;
            continue;
        }
        if (strcmp(text, "\xEE\x80\x80" "PRINT_TO" "\xEE\x80\x80") == 0)
        {
            if (i + 1 < prompt_count)
            {
                int target = as_int(va_arg(args, Value));
                i++;
                while (column < target) { write_to_channel(channel, " "); column++; }
            }
            continue;
        }
        write_to_channel(channel, text);
        column += (int)strlen(text);
    }
    va_end(args);
    if (!read_line_from_channel(channel, sb_input_buffer, sizeof(sb_input_buffer))) sb_input_buffer[0] = '\0';
    trim_right_in_place(sb_input_buffer);
    split_input_buffer();
}

Value read_input_value(int index, ValueType target_type)
{
    const char* raw = index < sb_input_part_count ? sb_input_parts[index] : "";
    int int_value;
    double float_value;
    switch (target_type)
    {
        case TYPE_STRING: return make_string(raw);
        case TYPE_FLOAT:
            return try_parse_float_strict(raw, &float_value) ? make_float(float_value) : make_float(0.0);
        default:
            return try_parse_int_strict(raw, &int_value) ? make_int(int_value) : make_int(0);
    }
}

Value read_data_value(ValueType target_type)
{
    Value value;
    if (sb_data_pointer >= sb_data_count) runtime_not_supported("READ moved past the end of DATA.");
    value = sb_data[sb_data_pointer++];
    switch (target_type)
    {
        case TYPE_STRING: return make_string(as_string(value));
        case TYPE_FLOAT: return make_float(as_double(value));
        default: return make_int(as_integer(value));
    }
}

void restore_to_line(int line)
{
    int i;
    for (i = 0; i < sb_restore_point_count; i++)
    {
        if (sb_restore_points[i].line >= line) { sb_data_pointer = sb_restore_points[i].slot; return; }
    }
    runtime_not_supported("RESTORE target does not exist in generated C backend.");
}

