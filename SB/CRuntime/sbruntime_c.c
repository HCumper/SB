#include "sbruntime_c.h"
#include <errno.h>
#include <limits.h>
#include <stdint.h>

#if defined(_WIN32)
#define WIN32_LEAN_AND_MEAN
#include <windows.h>
#include <conio.h>
#include <io.h>
#endif

typedef struct DynamicFrame DynamicFrame;
typedef struct ErrorFrame ErrorFrame;

struct DynamicFrame
{
    DynamicBinding* bindings;
    int binding_count;
    DynamicFrame* next;
};

struct ErrorFrame
{
    jmp_buf* target;
    /* Whether it is a run of the main program, and the variables in force when that started. */
    int is_main;
    /* Whether it is for the values of a SELect clause, whose errors are none. */
    int is_range;
    DynamicFrame* dynamic_frames;
    ErrorFrame* next;
};

/* The characters of a string, which need not end with a zero. */
typedef struct Text { const char* start; int length; } Text;

static int sb_runtime_initialized = 0;
static DynamicFrame* sb_dynamic_frames = NULL;
static ErrorFrame* sb_error_frames = NULL;
static int sb_error_number = 0;
static int sb_error_line = 0;
static const char* sb_error_name = "";
static char sb_error_description[256] = "";

static Text text_of(Value value);
static void prepare_console(void);

/* ---- Errors ---- */

static void out_of_memory(void) { sb_raise_error(-3, "ERR_OM", "Out of memory"); }
static void out_of_range(void) { sb_raise_error(-4, "ERR_OR", "Out of range"); }
static void channel_not_open(void) { sb_raise_error(-6, "ERR_NO", "Channel not open"); }
static void already_exists(void) { sb_raise_error(-8, "ERR_EX", "Already exists"); }
static void not_found(void) { sb_raise_error(-7, "ERR_NF", "Not found"); }
static void in_use(void) { sb_raise_error(-9, "ERR_IU", "In use"); }
static void end_of_file(void) { sb_raise_error(-10, "ERR_EF", "End of file"); }
static void bad_parameter(void) { sb_raise_error(-15, "ERR_BP", "Bad parameter"); }
static void error_in_expression(void) { sb_raise_error(-17, "ERR_XP", "Error in expression"); }
static void overflow(void) { sb_raise_error(-18, "ERR_OV", "Overflow"); }
static void read_only(void) { sb_raise_error(-20, "ERR_RO", "Read only"); }

static void* allocate(size_t size)
{
    void* block = malloc(size ? size : 1);
    if (!block) out_of_memory();
    return block;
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

static int is_graphics_builtin_name(const char* name)
{
    static const char* names[] =
    {
        "CLEAR", "WIDTH", "PAN", "PALETTE", "PLOT", "POINT", "POINT_R", "DRAW", "DLINE", "LINE_R", "CIRCLE_R",
        "ELLIPSE_R", "ARC_R", "FILL", "PENDOWN", "PENUP", "TURN", "TURNTO"
    };
    size_t i;
    for (i = 0; i < sizeof names / sizeof *names; i++)
        if (strcmp(name, names[i]) == 0) return 1;
    return 0;
}

static void raise_unsupported_builtin(const char* what, const char* name)
{
    char message[256];
    char prefix[6];
    const char* kind;
    snprintf(prefix, sizeof prefix, "%s", name);
    kind = is_graphics_builtin_name(name) ? "Graphics built-in" : ci_compare(prefix, "TURBO") == 0 ? "Turbo toolkit built-in" : "Built-in";
    snprintf(message, sizeof message, "%s %s '%s' is not supported by the generated C backend yet.", kind, what, name);
    runtime_not_supported(message);
}

/* ---- The stack ---- */

/* How far the stack can grow before a routine that calls itself has used up the memory. */
static const char* sb_stack_end = NULL;

static void find_stack_end(void)
{
#if defined(_WIN32)
    MEMORY_BASIC_INFORMATION memory;
    char here = 0;
    if (VirtualQuery(&here, &memory, sizeof memory)) sb_stack_end = (const char*)memory.AllocationBase + 128 * 1024;
#endif
}

/* A routine starts. One that calls itself too deeply runs out of memory, as on the QL. */
void sb_check_stack(void)
{
    char here;
    if (sb_stack_end && (uintptr_t)&here < (uintptr_t)sb_stack_end) out_of_memory();
}

void sb_runtime_init(void)
{
    if (sb_runtime_initialized) return;
    sb_runtime_initialized = 1;
    CP_Initialise();
    find_stack_end();
    prepare_console();
}

/* ---- WHEN ERRor, and jumps out of routines ---- */

void sb_push_error_frame(jmp_buf* target, int is_main)
{
    ErrorFrame* frame = (ErrorFrame*)allocate(sizeof(ErrorFrame));
    frame->target = target;
    frame->is_main = is_main;
    frame->is_range = 0;
    frame->dynamic_frames = sb_dynamic_frames;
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

/* Before the values of a SELect clause are worked out. An error in them means that the clause doesn't
   match, and leaves the last error as it was. A routine that they call has a frame of its own. */
void sb_begin_range(jmp_buf* target)
{
    sb_push_error_frame(target, 0);
    sb_error_frames->is_range = 1;
}

static void restore_error_frames(ErrorFrame* mark)
{
    while (sb_error_frames && sb_error_frames != mark) sb_pop_error_frame();
}

/* A routine's variables, in a program with a WHEN ERRor clause. */
void* sb_new_frame(size_t size)
{
    void* frame = calloc(1, size);
    if (!frame) exit(1);
    return frame;
}

/* A WHEN ERRor clause: its number, or -1, and the frame of the routine that holds it. */
typedef struct Clause { int number; void* frame; } Clause;
static Clause sb_when_error = { -1, NULL };
static Clause sb_when_error_1 = { -1, NULL };
/* What runs now: 0 for no clause, 1 for WHEN ERRor's and 2 for WHEN_ERROR 1's. */
static int sb_clause_running = 0;
static jmp_buf sb_level_one_exit;
static void* sb_error_place = NULL;
int sb_resume_line = 0;
int sb_error_statement = -1;

void sb_set_when_error(int level, int clause, void* frame)
{
    Clause* target = level == 0 ? &sb_when_error : &sb_when_error_1;
    target->number = clause;
    target->frame = frame;
}

/* Whether the error was in the call of a routine that has this frame. */
int sb_error_is_in(void* frame)
{
    return sb_error_place == frame;
}

/* Whether RETRY or CONTINUE comes after a clause for an error in this call was left by GO TO. That ends the
   clause. */
int sb_clause_was_left(void* frame)
{
    if (sb_clause_running != 1 || sb_error_place != frame) return 0;
    sb_clause_running = 0;
    return 1;
}

/* The line that GO TO and the like go to: this one, or if it does not exist the next one that does. After the
   last line the program ends. */
int sb_find_line(int line)
{
    int index;
    for (index = 0; index < sb_line_count; index++)
    {
        if (sb_lines[index] >= line) return sb_lines[index];
    }
    exit(0);
    return 0;
}

/* After a GO TO out of routines, one frame keeps their variables in force: the routines will not return. */
static void join_dynamic_frames(DynamicFrame* callers)
{
    DynamicFrame* frame;
    DynamicBinding* bindings;
    int count = 0;
    int size = 0;
    if (sb_dynamic_frames == callers || sb_dynamic_frames->next == callers) return;
    for (frame = sb_dynamic_frames; frame != callers; frame = frame->next) size += frame->binding_count;
    bindings = (DynamicBinding*)allocate(sizeof(DynamicBinding) * (size_t)(size + 1));
    while (sb_dynamic_frames != callers)
    {
        int index;
        for (index = 0; index < sb_dynamic_frames->binding_count; index++)
        {
            DynamicBinding* binding = &sb_dynamic_frames->bindings[index];
            int known = 0;
            while (known < count && ci_compare(bindings[known].name, binding->name) != 0) known++;
            if (known == count) bindings[count++] = *binding;
        }
        pop_dynamic_frame();
    }
    push_dynamic_frame(bindings, count);
}

/* A routine's GO TO to a line of the main program. The routine's variables stay in force, as on the QL. */
void sb_jump_to_main(int line)
{
    while (sb_error_frames && !sb_error_frames->is_main) sb_pop_error_frame();
    if (!sb_error_frames) exit(1);
    join_dynamic_frames(sb_error_frames->dynamic_frames);
    sb_resume_line = line;
    longjmp(*sb_error_frames->target, 1);
}

/* GO TO, RETRY or CONTINUE to a line of a routine that is not running. */
void sb_fail_bad_line(void)
{
    sb_error_frames = NULL;
    sb_raise_error(-21, "ERR_BL", "Bad line of Basic");
}

void sb_push_gosub(GosubStack* stack, int return_id)
{
    if (stack->count == stack->size)
    {
        stack->size = stack->size ? stack->size * 2 : 8;
        stack->returns = (int*)realloc(stack->returns, sizeof(int) * stack->size);
        if (!stack->returns) exit(1);
    }
    stack->returns[stack->count++] = return_id;
}

int sb_pop_gosub(GosubStack* stack)
{
    return stack->returns[--stack->count];
}

void sb_free_gosub(GosubStack* stack)
{
    free(stack->returns);
}

/* Has the active clause run for an error in this line, and returns how it ended: 1 for RETRY, 2 for
   CONTINUE, 3 for GO TO a line and 4 for RETurn. A WHEN_ERROR 1 clause is run first; unless it ends with
   RETRY, the error goes on to the WHEN ERRor clause, as in Turbo. An error in a clause ends the program,
   or for WHEN_ERROR 1 the clause. As on the QL, a clause left with GO TO still counts as running. */
int sb_handle_error(int (*run_clause)(int clause, void* frame), int statement, int line, void* frame)
{
    volatile int action = 0;
    if (sb_clause_running == 2) longjmp(sb_level_one_exit, 1);
    if (sb_clause_running != 0) sb_fail_last_error();
    sb_error_line = line;
    sb_error_statement = statement;
    sb_error_place = frame;
    sb_resume_line = 0;
    if (sb_when_error_1.number >= 0)
    {
        ErrorFrame* error_frames = sb_error_frames;
        DynamicFrame* dynamic_frames = sb_dynamic_frames;
        sb_clause_running = 2;
        if (setjmp(sb_level_one_exit) == 0)
        {
            action = run_clause(sb_when_error_1.number, sb_when_error_1.frame);
        }
        else
        {
            action = 0;
            restore_error_frames(error_frames);
            while (sb_dynamic_frames != dynamic_frames) pop_dynamic_frame();
        }
        sb_clause_running = action > 2 ? 1 : 0;
        if (action == 1 || action > 2) return action;
        sb_resume_line = 0;
    }
    if (sb_when_error.number < 0) sb_fail_last_error();
    sb_clause_running = 1;
    action = run_clause(sb_when_error.number, sb_when_error.frame);
    if (action <= 2) sb_clause_running = 0;
    return action;
}

void sb_raise_error(int number, const char* name, const char* description)
{
    if (sb_error_frames && sb_error_frames->is_range) longjmp(*sb_error_frames->target, 1);

    sb_error_number = number;
    sb_error_name = name ? name : "";
    /* A copy, for the message can be in a buffer of a function that this leaves. */
    snprintf(sb_error_description, sizeof sb_error_description, "%s", description ? description : "");

    if (sb_error_frames && sb_error_frames->target)
    {
        longjmp(*sb_error_frames->target, 1);
    }

    sb_fail_last_error();
}

/* Ends the program with the last error's message. */
void sb_fail_last_error(void)
{
    fprintf(stderr, "%s\n", sb_error_description[0] ? sb_error_description : "Runtime error");
    exit(1);
}

int sb_last_error_number(void) { return sb_error_number; }
int sb_last_error_line(void) { return sb_error_line; }
const char* sb_last_error_name(void) { return sb_error_name; }
const char* sb_last_error_description(void) { return sb_error_description; }

/* ---- The strings and arrays that statements make ---- */

typedef struct Bound { int last; int stride; } Bound;
typedef struct LooseElement LooseElement;

#define SB_MAX_SUBSCRIPTS 16

/* An array, or the part of one that a(1) or a(2 TO 4) is, which shares the array's elements. */
struct Array
{
    int references;
    Array* whole;
    ValueType type;
    Cell* elements;
    int element_count;
    /* For each dimension its greatest subscript, and how far apart its neighbours are among the elements. */
    int first;
    int bound_count;
    Bound bounds[SB_MAX_SUBSCRIPTS];
    /* The most characters of a string array's elements, the last bound of its DIM, or -1. */
    int text_length;
    /* The elements of an array that has not met its DIM yet, and so has no bounds. */
    LooseElement* loose;
};

struct LooseElement { LooseElement* next; int count; int indexes[SB_MAX_SUBSCRIPTS]; Cell cell; };

static void free_cell(Cell* cell);

static void release_array(Array* array)
{
    int i;
    if (!array || --array->references > 0) return;
    if (array->whole) release_array(array->whole);
    else
    {
        for (i = 0; i < array->element_count; i++) free_cell(&array->elements[i]);
        free(array->elements);
        while (array->loose)
        {
            LooseElement* next = array->loose->next;
            free_cell(&array->loose->cell);
            free(array->loose);
            array->loose = next;
        }
    }
    free(array);
}

/* What the statements being run have made, or hold: each a string or an array. */
typedef struct Kept { char* text; Array* array; } Kept;
static Kept* sb_kept = NULL;
static int sb_kept_count = 0;
static int sb_kept_size = 0;

static void keep(char* text, Array* array)
{
    if (sb_kept_count == sb_kept_size)
    {
        int size = sb_kept_size ? sb_kept_size * 2 : 64;
        Kept* kept = (Kept*)realloc(sb_kept, (size_t)size * sizeof *kept);
        if (!kept) out_of_memory();
        sb_kept = kept;
        sb_kept_size = size;
    }
    sb_kept[sb_kept_count].text = text;
    sb_kept[sb_kept_count++].array = array;
}

int sb_text_mark(void) { return sb_kept_count; }

void sb_free_texts(int mark)
{
    while (sb_kept_count > mark)
    {
        Kept* last = &sb_kept[--sb_kept_count];
        free(last->text);
        release_array(last->array);
    }
}

/* Room for a string of so many characters. A zero comes after them, for C's own functions. */
static char* new_text(int length)
{
    char* text = (char*)allocate((size_t)length + 1);
    text[length] = '\0';
    keep(text, NULL);
    return text;
}

/* ---- Values ---- */

static Value make_value(ValueType type)
{
    Value value;
    value.type = type;
    value.int_value = 0;
    value.float_value = 0.0;
    value.string_value = NULL;
    value.array_value = NULL;
    value.length = 0;
    return value;
}

Value make_null(void) { return make_value(TYPE_NULL); }
Value make_int(int number) { Value value = make_value(TYPE_INT); value.int_value = number; value.float_value = (double)number; return value; }
Value make_float(double number) { Value value = make_value(TYPE_FLOAT); value.float_value = number; return value; }
Value make_text(const char* text, int length) { Value value = make_value(TYPE_STRING); value.string_value = text; value.length = length; return value; }
Value make_string(const char* text) { return make_text(text ? text : "", text ? (int)strlen(text) : 0); }
/* A variable as an argument of a built-in, which reads it when all of the arguments have been worked out: one of them
   can call a function that changes it. */
Value make_place(Cell* cell) { Value value = make_value(TYPE_PLACE); value.array_value = (Array*)cell; return value; }
static Cell* cell_of_place(Value place) { return (Cell*)place.array_value; }
static Value argument_value(Value argument) { return argument.type == TYPE_PLACE ? cell_of_place(argument)->value : argument; }
Value make_channel(Value channel) { Value value = make_value(TYPE_CHANNEL); value.int_value = as_int(channel); return value; }

/* An array that has not met its DIM yet. */
Value make_array(ValueType element_type)
{
    Value value = make_value(TYPE_ARRAY);
    value.int_value = element_type;
    return value;
}

static Value copy_text(const char* text, int length)
{
    char* copy = new_text(length);
    memcpy(copy, text, (size_t)length);
    return make_text(copy, length);
}

/* A value that is worked out before a call of a function that can change the variable it comes from. */
Value keep_value(Value value)
{
    if (value.type == TYPE_STRING) return copy_text(value.string_value, value.length);
    if (value.type == TYPE_ARRAY && value.array_value)
    {
        value.array_value->references++;
        keep(NULL, value.array_value);
    }
    return value;
}

/* RETurn's value, which has the function's type, and no longer depends on the routine's variables. */
Value result_value(ValueType type, Value value)
{
    if (value.type == TYPE_ARRAY) error_in_expression();
    value = coerce_assignment_value(type, value);
    return value.type == TYPE_STRING ? copy_text(value.string_value, value.length) : value;
}

/* What a routine returns, when it ends: its strings are freed, but for this one. */
Value keep_result(int mark, Value value)
{
    char* text = NULL;
    int i;
    if (value.type == TYPE_STRING)
        for (i = sb_kept_count - 1; i >= mark && !text; i--)
            if (sb_kept[i].text == value.string_value)
            {
                text = sb_kept[i].text;
                sb_kept[i].text = NULL;
            }
    sb_free_texts(mark);
    if (text) keep(text, NULL);
    return value;
}

/* ---- Variables ---- */

Cell make_cell(Value value)
{
    Cell cell;
    cell.value = value;
    cell.has_max_length = 0;
    cell.max_length = 0;
    cell.type = value.type;
    cell.text = NULL;
    cell.room = 0;
    cell.loop = NULL;
    return cell;
}

/* A variable of a type that its value does not tell. */
Cell make_typed_cell(ValueType type, Value value)
{
    Cell cell = make_cell(value);
    cell.type = type;
    return cell;
}

static void free_cell(Cell* cell)
{
    free(cell->text);
    free(cell->loop);
    if (cell->value.type == TYPE_ARRAY) release_array(cell->value.array_value);
}

/* A routine's variable, when the routine ends. */
void clear_cell(Cell* cell)
{
    free_cell(cell);
    *cell = make_cell(make_null());
}

/* Puts a value into a variable as it is. The variable has a string of its own. */
static void put_value(Cell* cell, Value value)
{
    if (value.type == TYPE_ARRAY && value.array_value) value.array_value->references++;
    if (cell->value.type == TYPE_ARRAY) release_array(cell->value.array_value);
    if (value.type == TYPE_STRING)
    {
        if (cell->has_max_length && value.length > cell->max_length) value.length = cell->max_length;
        if (value.length >= cell->room)
        {
            int room = value.length + value.length / 2 + 16;
            char* text = (char*)allocate((size_t)room);
            memcpy(text, value.string_value, (size_t)value.length);
            free(cell->text);
            cell->text = text;
            cell->room = room;
        }
        else memmove(cell->text, value.string_value, (size_t)value.length);
        cell->text[value.length] = '\0';
        value.string_value = cell->text;
    }
    cell->value = value;
}

/* Assigns a value, which becomes the variable's type. */
void store_value(Cell* cell, Value value)
{
    if (value.type == TYPE_ARRAY) error_in_expression();
    switch (cell->type)
    {
        case TYPE_INT: cell->value = make_int(as_integer(value)); break;
        case TYPE_FLOAT: cell->value = make_float(as_double(value)); break;
        case TYPE_STRING: store_string(cell, value); break;
        default: put_value(cell, value); break;
    }
}

void store_string(Cell* cell, Value value)
{
    if (cell->type != TYPE_STRING && cell->type != TYPE_NULL) store_value(cell, value);
    else
    {
        Text text = text_of(value);
        put_value(cell, make_text(text.start, text.length));
    }
}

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
    ParamBinding binding = make_value_arg(make_null());
    binding.is_ref = 1;
    binding.ref_cell = cell;
    return binding;
}

ParamBinding make_invalid_ref_arg(const char* message)
{
    ParamBinding binding = make_value_arg(make_null());
    binding.invalid_ref = 1;
    binding.invalid_ref_message = message;
    return binding;
}

/* The cell of a parameter: that of the variable it stands for, or for a value the routine's own. */
Cell* bind_parameter(const ParamBinding* binding, Cell* local_cell)
{
    if (binding->invalid_ref)
        sb_raise_error(-15, "ERR_BP", binding->invalid_ref_message ? binding->invalid_ref_message : "Parameter requires a writable argument.");
    if (binding->is_ref && binding->ref_cell != NULL) return binding->ref_cell;
    put_value(local_cell, binding->value);
    return local_cell;
}

/* ---- Names ---- */

/* What a name means: the variable of the latest routine that declares it, or the global one. */
struct NameEntry { const char* name; Cell* global; DynamicBinding* routine; NameEntry* next; };

#define SB_NAME_TABLE_SIZE 1024
static NameEntry* sb_names[SB_NAME_TABLE_SIZE];

static NameEntry* name_entry(const char* name)
{
    unsigned int hash = 0;
    const char* character;
    NameEntry* entry;
    for (character = name; *character; character++) hash = hash * 31u + (unsigned int)toupper((unsigned char)*character);
    for (entry = sb_names[hash % SB_NAME_TABLE_SIZE]; entry; entry = entry->next)
        if (ci_compare(entry->name, name) == 0) return entry;
    entry = (NameEntry*)allocate(sizeof *entry);
    entry->name = name;
    entry->global = NULL;
    entry->routine = NULL;
    entry->next = sb_names[hash % SB_NAME_TABLE_SIZE];
    sb_names[hash % SB_NAME_TABLE_SIZE] = entry;
    return entry;
}

void push_dynamic_frame(DynamicBinding* bindings, int binding_count)
{
    int i;
    DynamicFrame* frame;
    sb_check_stack();
    frame = (DynamicFrame*)allocate(sizeof(DynamicFrame));
    for (i = 0; i < binding_count; i++)
    {
        bindings[i].entry = name_entry(bindings[i].name);
        bindings[i].hidden = bindings[i].entry->routine;
        bindings[i].entry->routine = &bindings[i];
    }
    frame->bindings = bindings;
    frame->binding_count = binding_count;
    frame->next = sb_dynamic_frames;
    sb_dynamic_frames = frame;
}

void pop_dynamic_frame(void)
{
    int i;
    DynamicFrame* frame = sb_dynamic_frames;
    if (!frame) return;
    for (i = frame->binding_count - 1; i >= 0; i--) frame->bindings[i].entry->routine = frame->bindings[i].hidden;
    sb_dynamic_frames = frame->next;
    free(frame);
}

void* sb_dynamic_frame(void)
{
    return sb_dynamic_frames;
}

/* Leaves a routine, with whatever GO TO has left in force in it. */
void sb_restore_dynamic_frame(void* frame)
{
    while (sb_dynamic_frames && sb_dynamic_frames != frame) pop_dynamic_frame();
}

void register_global(const char* name, Cell* cell)
{
    name_entry(name)->global = cell;
}

/* The variable that a name means now, as on the QL: that of the latest routine that declares it, or the
   global one. */
Cell* lookup_dynamic_cell(const char* name)
{
    NameEntry* entry = name_entry(name);
    Cell* cell = entry->routine ? entry->routine->cell : entry->global;
    if (!cell)
    {
        char message[256];
        snprintf(message, sizeof(message), "Dynamic storage '%s' does not exist.", name);
        sb_raise_error(-15, "ERR_BP", message);
    }
    return cell;
}

/* The same, for a global variable whose cell is known, or for a routine's variable in its WHEN ERRor clause.
   The routine may have returned, and then the name can mean a variable that has no value yet. */
Cell* visible_cell(const char* name, Cell* otherwise)
{
    NameEntry* entry = name_entry(name);
    if (entry->routine) return entry->routine->cell;
    if (otherwise) return otherwise;
    if (!entry->global)
    {
        size_t length = strlen(name);
        entry->global = (Cell*)allocate(sizeof(Cell));
        *entry->global = make_cell(length > 0 && name[length - 1] == '$' ? make_string("") : make_int(0));
    }
    return entry->global;
}

/* ---- The QL's floats ---- */

/* SuperBASIC's floats have a mantissa of 31 bits and a sign. These functions work as the QL ROM's routines do,
   bit for bit, so that a sum comes to the same, and compares the same, on a PC. The numbers are kept as doubles,
   whose range is smaller: past 1.8E308 they overflow, where the QL goes on to 1.6E616. */

/* The part of a double's mantissa that a QL float has no room for, and half of a QL float's last bit. */
#define EXTRA_BITS ((uint64_t)0x3FFFFF)
#define HALF_BIT ((uint64_t)0x200000)
#define MANTISSA_BITS (((uint64_t)1 << 52) - 1)

static uint64_t bits_of(double value) { uint64_t bits; memcpy(&bits, &value, sizeof bits); return bits; }
static double double_of(uint64_t bits) { double value; memcpy(&value, &bits, sizeof value); return value; }
static int is_finite(double value) { return value - value == 0.0; }

/* The nearest QL float to value + error, where error is smaller than a double can show beside value. */
static double round_with(double error, double value)
{
    uint64_t bits = bits_of(value);
    uint64_t extra = bits & EXTRA_BITS;
    if (extra == 0 || !is_finite(value)) return value;
    if (extra == HALF_BIT && error != 0.0 && (error < 0.0) != (value < 0.0)) return double_of(bits - extra);
    return double_of((bits + HALF_BIT) & ~EXTRA_BITS);
}

/* The QL float that is nearest to a number. */
static double ql_round(double value) { return round_with(0.0, value); }

/* left * right - product, exactly. */
static double product_error(double left, double right, double product)
{
    double scaled = left * 134217729.0;
    double left_high = scaled - (scaled - left);
    double left_low = left - left_high;
    double right_high;
    double right_low;
    scaled = right * 134217729.0;
    right_high = scaled - (scaled - right);
    right_low = right - right_high;
    return ((left_high * right_high - product) + left_high * right_low + left_low * right_high) + left_low * right_low;
}

static double ql_multiply(double left, double right)
{
    double product = left * right;
    return (bits_of(product) & EXTRA_BITS) == HALF_BIT ? round_with(product_error(left, right, product), product) : ql_round(product);
}

static double ql_divide(double left, double right)
{
    double quotient = left / right;
    if ((bits_of(quotient) & EXTRA_BITS) == HALF_BIT)
    {
        double product = quotient * right;
        double remainder = (left - product) - product_error(quotient, right, product);
        return round_with(right < 0.0 ? -remainder : remainder, quotient);
    }
    return ql_round(quotient);
}

/* The exponent of a QL float: its mantissa is from 2^30 up to 2^31, or from -2^31 up to -2^30. */
static int exponent_of(double value)
{
    int exponent = ilogb(value) + 1;
    return value < 0.0 && (bits_of(value) & MANTISSA_BITS) == 0 ? exponent - 1 : exponent;
}

static int fits_mantissa(double value) { return value >= -2147483648.0 && value <= 2147483647.0; }

/* The ROM shifts the smaller number's mantissa to match the larger one's, and rounds it then. When the sum has
   to be shifted back, it takes back one of the lost bits, and no more. */
static double add_shifted(double left, double right)
{
    int left_exponent = exponent_of(left);
    int right_exponent = exponent_of(right);
    int left_is_larger = left_exponent >= right_exponent;
    double larger = left_is_larger ? left : right;
    double smaller = left_is_larger ? right : left;
    int exponent = left_is_larger ? left_exponent : right_exponent;
    int count = left_is_larger ? left_exponent - right_exponent : right_exponent - left_exponent;
    double mantissa;
    double exact;
    double shifted;
    double sum;
    double recovered;
    if (count >= 32) return larger;
    mantissa = ldexp(larger, 31 - exponent);
    exact = ldexp(smaller, 31 - exponent);
    shifted = floor(exact);
    if (exact - shifted >= 0.5 && !(count == 1 && fmod(shifted, 2.0) == 0.0)) shifted += 1.0;
    sum = mantissa + shifted;
    if (sum == 0.0) return 0.0;
    if (!fits_mantissa(sum)) return ldexp(floor(sum / 2.0), exponent - 30);
    if (!fits_mantissa(sum * 2.0)) return ldexp(sum, exponent - 31);
    recovered = mantissa * 2.0 + floor(exact * 2.0);
    return ldexp(fits_mantissa(recovered) ? recovered : sum * 2.0, exponent - 32);
}

static double ql_add(double left, double right)
{
    double sum = left + right;
    double difference = sum - left;
    double error = (left - (sum - difference)) + (right - difference);
    uint64_t mantissa = bits_of(sum) & MANTISSA_BITS;
    /* An exact answer is the ROM's too, but for two cases: a number that is too small for the ROM to take from
       the other, which leaves a mantissa of ones, and numbers that are only half a last bit apart. */
    int is_rom = error == 0.0 && (mantissa & EXTRA_BITS) == 0 && mantissa != (uint64_t)0xFFFFFFFC00000;
    if ((is_rom && (mantissa != 0 || fabs(sum) > fabs(left) * 1E-8 || sum == 0.0)) || !is_finite(sum)) return sum;
    return add_shifted(ql_round(left), ql_round(right));
}

static double ql_subtract(double left, double right) { return ql_add(left, -right); }

static double power_of(double value, int count)
{
    double result = 1.0;
    while (count > 0)
    {
        if (count & 1) result = ql_multiply(result, value);
        count >>= 1;
        if (count > 0) value = ql_multiply(value, value);
    }
    return result;
}

/* A number with its point moved: number / 10^decimals. The ROM's power of ten can be past a double's range, so it
   is kept as a number from 1 up to 2 and a power of two. */
static double move_point(double number, int decimals)
{
    double tens = 1.0;
    double factor = 1.25;
    int tens_exponent = 0;
    int factor_exponent = 3;
    int count = abs(decimals);
    int exponent;
    while (count > 0)
    {
        if (count & 1)
        {
            tens = ql_multiply(tens, factor);
            tens_exponent += factor_exponent;
            if (tens >= 2.0) { tens /= 2.0; tens_exponent++; }
        }
        count >>= 1;
        factor = ql_multiply(factor, factor);
        factor_exponent *= 2;
        if (factor >= 2.0) { factor /= 2.0; factor_exponent++; }
    }
    number = decimals > 0 ? ql_divide(number, tens) : ql_multiply(number, tens);
    if (!is_finite(number)) return number;
    exponent = ilogb(number) + (decimals > 0 ? -tens_exponent : tens_exponent);
    if (exponent < -1022) return 0.0;
    number = ldexp(number, -ilogb(number));
    /* The rounding can take the largest numbers just past the range. */
    if (exponent == 1024 && number < 1.00000001) return ldexp(2.0 - ldexp(1.0, -30), 1023);
    return exponent > 1023 ? HUGE_VAL : ldexp(number, exponent);
}

static double ql_power(double value, double exponent)
{
    if (exponent == floor(exponent) && exponent >= -32768.0 && exponent <= 32767.0)
        return exponent >= 0.0 ? power_of(value, (int)exponent) : power_of(ql_divide(1.0, value), (int)-exponent);
    return ql_round(exp(ql_multiply(exponent, ql_round(log(value)))));
}

/* The six bytes that PUT writes for a number: the exponent and the mantissa, each with its high byte first. */
static void float_to_bytes(double value, unsigned char* bytes)
{
    int exponent;
    uint32_t mantissa;
    value = ql_round(value);
    memset(bytes, 0, 6);
    if (value == 0.0) return;
    exponent = exponent_of(value) + 0x800;
    mantissa = (uint32_t)(int32_t)ldexp(value, 0x800 + 31 - exponent);
    bytes[0] = (unsigned char)(exponent >> 8);
    bytes[1] = (unsigned char)exponent;
    bytes[2] = (unsigned char)(mantissa >> 24);
    bytes[3] = (unsigned char)(mantissa >> 16);
    bytes[4] = (unsigned char)(mantissa >> 8);
    bytes[5] = (unsigned char)mantissa;
}

static double float_of_bytes(const unsigned char* bytes)
{
    uint32_t mantissa = ((uint32_t)bytes[2] << 24) | ((uint32_t)bytes[3] << 16) | ((uint32_t)bytes[4] << 8) | bytes[5];
    double value = mantissa >= 0x80000000u ? (double)mantissa - 4294967296.0 : (double)mantissa;
    return ldexp(value, (bytes[0] << 8) + bytes[1] - 2079);
}

/* ---- Random numbers ---- */

/* SuperBASIC's random numbers, which come in the ROM's own order: RANDOMISE with a number gives the same ones as
   on the QL. */
static uint32_t sb_random = 0;
static int sb_random_is_set = 0;

static void randomise(int seed)
{
    uint32_t number = (uint32_t)seed;
    sb_random = (((number >> 16) | (number << 16)) + number) & ~(uint32_t)1;
    sb_random_is_set = 1;
}

static uint32_t next_random(void)
{
    if (!sb_random_is_set) randomise((int)(((uint32_t)time(NULL) ^ (uint32_t)clock()) * 7919u));
    sb_random = sb_random * 355u + 354u;
    return sb_random;
}

/* RND(first TO last). As on the QL, a range of all 65536 integers gives its first one. */
static int random_between(int first, int last)
{
    uint32_t count = (uint32_t)(last - first + 1) & 0xFFFF;
    if (first == last) return first;
    return first + (int)(((next_random() >> 16) * count) >> 16);
}

/* ---- Numbers and text ---- */

/* A float as an integer: SuperBASIC rounds to the nearest, and halves upwards (2.5 is 3, -2.5 is -2). */
static double round_to_integer(double value) { return floor(value + 0.5); }

static int fits_integer(double value) { return value >= -32768.0 && value <= 32767.0; }

static int is_digit(char character) { return character >= '0' && character <= '9'; }

static const char* skip_spaces(const char* text, const char* end)
{
    while (text < end && *text == ' ') text++;
    return text;
}

static const char* skip_digits(const char* text, const char* end)
{
    while (text < end && is_digit(*text)) text++;
    return text;
}

static const char* skip_sign(const char* text, const char* end)
{
    return text < end && (*text == '-' || *text == '+') ? text + 1 : text;
}

/* The whole number of some digits and perhaps a sign, but not past so large. */
static double whole_number(const char* text, const char* end, double limit)
{
    const char* digits = skip_sign(text, end);
    double number;
    for (number = 0.0; digits < end && number < limit; digits++) number = number * 10.0 + (*digits - '0');
    return *text == '-' ? -number : number;
}

/* The number that text starts with, as the QL ROM reads it (CN.DTOF) for INPUT and wherever text is used as
   a number: "7.5x" is 7.5 and "3,4" is 3. Text that does not start with a number, or in which a second point
   follows it, is an error in expression. */
static double parse_number(Text text)
{
    const char* end = text.start + text.length;
    const char* start = skip_spaces(text.start, end);
    const char* whole = skip_sign(start, end);
    const char* whole_end = skip_digits(whole, end);
    const char* fraction = whole_end < end && *whole_end == '.' ? whole_end + 1 : whole_end;
    const char* mantissa_end = skip_digits(fraction, end);
    const char* digit;
    double exponent = 0.0;
    double number = 0.0;
    int decimals;
    if ((whole_end == whole && mantissa_end == fraction) || (mantissa_end < end && *mantissa_end == '.')) error_in_expression();
    if (mantissa_end < end && (*mantissa_end == 'E' || *mantissa_end == 'e'))
    {
        const char* exponent_start = skip_spaces(mantissa_end + 1, end);
        const char* digits = skip_sign(exponent_start, end);
        const char* finish = skip_digits(digits, end);
        if (finish == digits) error_in_expression();
        exponent = whole_number(exponent_start, finish, 10000.0);
        if (fabs(exponent) >= 10000.0) overflow();
    }
    for (digit = whole; digit < mantissa_end; digit++)
        if (*digit != '.') number = ql_add(ql_multiply(number, 10.0), (double)(*digit - '0'));
    decimals = (int)(mantissa_end - fraction) - (int)exponent;
    if (number != 0.0) number = move_point(number, decimals);
    if (!is_finite(number)) overflow();
    return *start == '-' ? -number : number;
}

/* The whole number that text starts with, as the QL ROM reads it (CN.DTOI) for an integer: "3.7" is 3, and
   ".5" is an error in expression. */
static int parse_integer(Text text)
{
    const char* end = text.start + text.length;
    const char* start = skip_spaces(text.start, end);
    const char* digits = skip_sign(start, end);
    const char* finish = skip_digits(digits, end);
    double number;
    if (finish == digits) error_in_expression();
    number = whole_number(start, finish, 1E10);
    if (number < -2147483648.0 || number > 2147483647.0) error_in_expression();
    return (int)number;
}

int as_int(Value value)
{
    double number;
    switch (value.type)
    {
        case TYPE_INT:
        case TYPE_CHANNEL: return value.int_value;
        case TYPE_FLOAT:
            number = round_to_integer(value.float_value);
            return number >= 2147483647.0 ? INT_MAX : number <= -2147483648.0 ? INT_MIN : (int)number;
        case TYPE_STRING: return parse_integer(text_of(value));
        default: return 0;
    }
}

/* A value as a 16-bit integer. One that does not fit is SuperBASIC's overflow error, and in text an error
   in expression. */
int as_integer(Value value)
{
    double number;
    if (value.type == TYPE_STRING)
    {
        int parsed = parse_integer(text_of(value));
        if (parsed < -32767 || parsed > 32767) error_in_expression();
        return parsed;
    }
    number = value.type == TYPE_FLOAT ? round_to_integer(value.float_value) : (double)as_int(value);
    if (!fits_integer(number)) overflow();
    return (int)number;
}

double as_double(Value value)
{
    switch (value.type)
    {
        case TYPE_INT: return (double)value.int_value;
        case TYPE_FLOAT: return value.float_value;
        case TYPE_STRING: return parse_number(text_of(value));
        default: return 0.0;
    }
}

/* A number as SuperBASIC writes it, which is how the QL ROM's CN.FTOD writes a float: rounded to
   7 significant digits; from .1 to 999999.9 in fixed form with no leading or trailing zeros (.5,
   -2.25, 123456.7), otherwise in E form (1E6, 1.234568E7, 5E-2). Integers fit 16 bits on the QL,
   where they come out the same either way. */
static void format_ql_number(double value, char* buffer, size_t size)
{
    char digits[16];
    const char* sign = value < 0 ? "-" : "";
    int exponent = 6;
    int number;
    int kept;
    if (value == 0.0) { snprintf(buffer, size, "0"); return; }
    if (!is_finite(value)) { snprintf(buffer, size, "%g", value); return; }
    /* The 7 digits and the exponent of the first. These are the steps of CN.FTOD: it scales the number by tens in
       its own arithmetic, leaves out the fraction and rounds the 8th digit. */
    value = fabs(ql_round(value));
    for (; value >= 100007936.0; exponent++) value = ql_divide(value, 10.0);
    for (; value < 10000384.0; exponent--) value = ql_multiply(value, 10.0);
    number = ((int)value + 5) / 10;
    exponent++;
    if (number >= 10000000) { number = (number + 5) / 10; exponent++; }
    snprintf(digits, sizeof digits, "%d", number);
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

/* A value as text. That of a number is only for the statement that asks for it. */
static Text text_of(Value value)
{
    static char buffers[16][32];
    static int next_buffer = 0;
    Text text = { "", 0 };
    switch (value.type)
    {
        case TYPE_STRING:
            text.start = value.string_value;
            text.length = value.length;
            break;
        case TYPE_INT:
        case TYPE_FLOAT:
        case TYPE_CHANNEL:
            text.start = buffers[next_buffer];
            format_ql_number(value.type == TYPE_FLOAT ? value.float_value : (double)value.int_value, buffers[next_buffer], sizeof buffers[0]);
            text.length = (int)strlen(text.start);
            next_buffer = (next_buffer + 1) % 16;
            break;
        case TYPE_ARRAY:
            /* As on the QL, a whole array has no value. */
            error_in_expression();
            break;
        default: break;
    }
    return text;
}

/* The same for C's own functions, with a zero at its end. */
const char* as_string(Value value)
{
    Text text = text_of(value);
    return copy_text(text.start, text.length).string_value;
}

Value coerce_assignment_value(ValueType target_type, Value value)
{
    switch (target_type)
    {
        case TYPE_INT: return make_int(as_integer(value));
        case TYPE_FLOAT: return make_float(as_double(value));
        case TYPE_STRING:
        {
            Text text = text_of(value);
            return value.type == TYPE_STRING ? value : copy_text(text.start, text.length);
        }
        default: return value;
    }
}

int is_true(Value value)
{
    if (value.type == TYPE_STRING) return value.length > 0;
    return as_double(value) != 0.0;
}

/* ---- Operators ---- */

/* Division by zero, SQRT(-1) and the like are overflow errors. */
static Value finite_value(double value)
{
    if (!is_finite(value)) overflow();
    return make_float(value);
}

Value negate_value(Value value) { return make_float(-as_double(value)); }
/* NOT, AND, OR and XOR are logical: any number but 0 is true, and the result is 1 or 0. */
Value logical_not_value(Value value) { return make_int(as_double(value) == 0.0); }
Value logical_and_value(Value left, Value right) { int l = as_double(left) != 0.0; int r = as_double(right) != 0.0; return make_int(l && r); }
Value logical_or_value(Value left, Value right) { int l = as_double(left) != 0.0; int r = as_double(right) != 0.0; return make_int(l || r); }
Value logical_xor_value(Value left, Value right) { int l = as_double(left) != 0.0; int r = as_double(right) != 0.0; return make_int(l != r); }
Value bitwise_not_value(Value value) { return make_int(~as_integer(value)); }

Value concat_value(Value left, Value right)
{
    Text left_text = text_of(left);
    Text right_text = text_of(right);
    char* text = new_text(left_text.length + right_text.length);
    memcpy(text, left_text.start, (size_t)left_text.length);
    memcpy(text + left_text.length, right_text.start, (size_t)right_text.length);
    return make_text(text, left_text.length + right_text.length);
}

/* + adds numbers, converting a string operand as SuperBASIC does: "2026"+1 is 2027. & concatenates. */
Value add_value(Value left, Value right) { double l = as_double(left); return finite_value(ql_add(l, as_double(right))); }
Value subtract_value(Value left, Value right) { double l = as_double(left); return finite_value(ql_subtract(l, as_double(right))); }
Value multiply_value(Value left, Value right) { double l = as_double(left); return finite_value(ql_multiply(l, as_double(right))); }
Value divide_value(Value left, Value right) { double l = as_double(left); return finite_value(ql_divide(l, as_double(right))); }
Value power_value(Value left, Value right) { double l = as_double(left); return finite_value(ql_power(l, as_double(right))); }

/* DIV rounds down, and MOD has the divisor's sign. Dividing by zero is SuperBASIC's overflow error,
   which WHEN ERROR can trap. */
static int floor_divide(int left, int right)
{
    int quotient;
    if (right == 0) overflow();
    quotient = left / right;
    return left % right != 0 && (left < 0) != (right < 0) ? quotient - 1 : quotient;
}
Value integer_divide_value(Value left, Value right)
{
    int dividend = as_integer(left);
    int quotient = floor_divide(dividend, as_integer(right));
    return fits_integer(quotient) ? make_int(quotient) : make_float(quotient);
}
Value modulo_value(Value left, Value right) { int dividend = as_integer(left); int divisor = as_integer(right); return make_int(dividend - divisor * floor_divide(dividend, divisor)); }
Value bitwise_and_value(Value left, Value right) { int l = as_integer(left); return make_int(l & as_integer(right)); }
Value bitwise_or_value(Value left, Value right) { int l = as_integer(left); return make_int(l | as_integer(right)); }
Value bitwise_xor_value(Value left, Value right) { int l = as_integer(left); return make_int(l ^ as_integer(right)); }

static int to_upper(int character)
{
    return (character >= 'a' && character <= 'z') || (character >= 0xE0 && character <= 0xFE && character != 0xF7) ? character - 32 : character;
}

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

/* A number inside a string: its whole digits without leading zeros, and its fraction without
   trailing ones. */
typedef struct NumberText { const char* whole; int whole_length; const char* fraction; int fraction_length; } NumberText;

static int starts_number(const char* text, const char* end)
{
    return is_digit(*text) || (*text == '.' && text + 1 < end && is_digit(text[1]));
}

static const char* read_number(const char* text, const char* end, NumberText* number)
{
    while (text < end && *text == '0') text++;
    number->whole = text;
    text = skip_digits(text, end);
    number->whole_length = (int)(text - number->whole);
    number->fraction = text;
    number->fraction_length = 0;
    if (text < end && *text == '.')
    {
        number->fraction = ++text;
        text = skip_digits(text, end);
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
static int compare_strings(int ignore_case, Text left_text, Text right_text)
{
    const char* left = left_text.start;
    const char* right = right_text.start;
    const char* left_end = left + left_text.length;
    const char* right_end = right + right_text.length;
    while (left < left_end && right < right_end)
    {
        int order;
        if (starts_number(left, left_end) && starts_number(right, right_end))
        {
            NumberText left_number;
            NumberText right_number;
            left = read_number(left, left_end, &left_number);
            right = read_number(right, right_end, &right_number);
            order = compare_numbers(&left_number, &right_number);
        }
        else
        {
            int a = (unsigned char)*left++;
            int b = (unsigned char)*right++;
            order = character_rank(ignore_case ? to_upper(a) : a) - character_rank(ignore_case ? to_upper(b) : b);
        }
        if (order != 0) return order;
    }
    return (left < left_end) - (right < right_end);
}

static int compare_values(Value left, Value right)
{
    if (left.type == TYPE_STRING || right.type == TYPE_STRING) return compare_strings(0, text_of(left), text_of(right));
    {
        double l = as_double(left);
        double r = as_double(right);
        return (l > r) - (l < r);
    }
}
Value compare_equal(Value left, Value right) { return make_int(compare_values(left, right) == 0); }
/* SuperBASIC '==': strings equal ignoring case (QDOS comparison type 3); floats equal to within
   127 units of a QL float's 31-bit mantissa at the larger operand's exponent, about 1 part in
   10^7 (Turbo's mosteq_float). QL integers, which have 16 bits, are equal only when they are the same. */
Value compare_almost_equal(Value left, Value right)
{
    if (left.type == TYPE_STRING || right.type == TYPE_STRING)
    {
        return make_int(compare_strings(1, text_of(left), text_of(right)) == 0);
    }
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
    Text sought = text_of(left);
    Text text = text_of(right);
    int start;
    int i;
    for (start = 0; start + sought.length <= text.length; start++)
    {
        for (i = 0; i < sought.length && to_upper((unsigned char)sought.start[i]) == to_upper((unsigned char)text.start[start + i]); i++) {}
        if (i == sought.length) return make_int(start + 1);
    }
    return make_int(0);
}

/* A range of subscripts, a(2 TO 4). INT_MIN stands for an end that is left out. */
Value slice_range_value(Value left, Value right)
{
    Value range = make_value(TYPE_RANGE);
    range.int_value = left.type == TYPE_NULL ? INT_MIN : as_integer(left);
    range.length = right.type == TYPE_NULL ? INT_MIN : as_integer(right);
    return range;
}

Value unsupported_unary(const char* name, Value value) { runtime_not_supported(name); return value; }
Value unsupported_binary(const char* name, Value left, Value right) { (void)right; runtime_not_supported(name); return left; }

/* ---- Parts of strings ---- */

/* a$(start TO finish) of a variable. The characters that DIM made room for past the text are spaces, and an end
   past the string is its end. */
static Value get_string_slice(const Cell* source, Value range)
{
    Text text = text_of(source->value);
    int size = source->has_max_length ? source->max_length : text.length;
    int first = range.int_value == INT_MIN ? 1 : range.int_value;
    int last = range.length == INT_MIN || range.length > size ? size : range.length;
    char* slice;
    if (first < 1 || first > last + 1) out_of_range();
    if (source->value.type == TYPE_STRING && last <= text.length) return make_text(text.start + first - 1, last - first + 1);
    slice = new_text(last - first + 1);
    memset(slice, ' ', (size_t)(last - first + 1));
    if (first <= text.length)
        memcpy(slice, text.start + first - 1, (size_t)((last < text.length ? last : text.length) - first + 1));
    return make_text(slice, last - first + 1);
}

/* The same of a value. */
Value get_slice(Value text, Value range)
{
    Cell source = make_cell(text);
    return get_string_slice(&source, range);
}

/* Character 0 of a DIMmed string is its length, and those past its text read as spaces. A parameter,
   or a name found in a calling routine, may turn out to be a string array: then a$(2) is its element. */
Value get_string_char_value(Cell* source, int one_based_index)
{
    Text text;
    if (source->value.type == TYPE_ARRAY) return get_array_value(source, 1, make_int(one_based_index));
    text = text_of(source->value);
    if (one_based_index >= 1 && one_based_index <= text.length)
        return source->value.type == TYPE_STRING ? make_text(text.start + one_based_index - 1, 1) : copy_text(text.start + one_based_index - 1, 1);
    if (!source->has_max_length)
    {
        if (one_based_index != 0 || text.length != 0) out_of_range();
        return make_string("");
    }
    if (one_based_index == 0) return make_int(text.length);
    if (one_based_index < 0 || one_based_index > source->max_length) out_of_range();
    return make_string(" ");
}

/* Changes a character of the text. Room that DIM made past the text can be written to, but the
   string's length stays as it is. */
void set_string_char_value(Cell* target, int one_based_index, Value replacement)
{
    Text text;
    if (target->value.type == TYPE_ARRAY)
    {
        set_array_value(target, replacement, 1, make_int(one_based_index));
        return;
    }
    text = text_of(target->value);
    if (one_based_index >= 1 && one_based_index <= text.length)
    {
        Text character = text_of(replacement);
        char* changed = (char*)copy_text(text.start, text.length).string_value;
        changed[one_based_index - 1] = character.length > 0 ? character.start[0] : ' ';
        store_value(target, make_text(changed, text.length));
    }
    else if (one_based_index < 1 || !target->has_max_length || one_based_index > target->max_length) out_of_range();
}

/* a$(start TO finish) = value. A null start is the first character, and a null finish the end. Only
   characters of the text change, a short value being filled out with spaces. */
void set_string_slice(Cell* target, Value start, Value finish, Value replacement)
{
    Text text = text_of(target->value);
    Text source = text_of(replacement);
    int first = start.type == TYPE_NULL ? 1 : as_int(start);
    int last = finish.type != TYPE_NULL ? as_int(finish) : target->has_max_length ? target->max_length : text.length;
    int in_range = target->has_max_length ? first <= last && last <= target->max_length : first <= text.length && first <= last + 1;
    char* changed;
    int i;
    if (first < 1 || !in_range) out_of_range();
    changed = (char*)copy_text(text.start, text.length).string_value;
    for (i = first; i <= last && i <= text.length; i++) changed[i - 1] = i - first < source.length ? source.start[i - first] : ' ';
    store_value(target, make_text(changed, text.length));
}

/* ---- Arrays ---- */

static Cell new_element(const Array* array)
{
    Cell cell = make_cell(array->type == TYPE_STRING ? make_string("") : array->type == TYPE_FLOAT ? make_float(0.0) : make_int(0));
    cell.type = array->type;
    if (array->text_length >= 0)
    {
        cell.has_max_length = 1;
        cell.max_length = array->text_length;
    }
    return cell;
}

/* The characters that DIM a$(n) makes room for: n rounded up to an even number. */
static int dimensioned_length(int size) { return size + size % 2; }

/* An array with these bounds, or without any for one that has not met its DIM yet. */
static Array* new_array(ValueType type, int count, const int* dimensions)
{
    Array* array = (Array*)calloc(1, sizeof(Array));
    double size = 1.0;
    int i;
    if (!array) out_of_memory();
    array->references = 1;
    array->type = type;
    array->text_length = type == TYPE_STRING && count > 1 ? dimensioned_length(dimensions[--count]) : -1;
    array->bound_count = count;
    for (i = count - 1; i >= 0; i--)
    {
        array->bounds[i].last = dimensions[i];
        array->bounds[i].stride = (int)size;
        size *= dimensions[i] + 1.0;
        if (size > 100000000.0) out_of_memory();
    }
    if (count > 0)
    {
        Cell element = new_element(array);
        array->elements = (Cell*)allocate((size_t)size * sizeof(Cell));
        array->element_count = (int)size;
        for (i = 0; i < array->element_count; i++) array->elements[i] = element;
    }
    return array;
}

static void set_array(Cell* cell, Array* array)
{
    Value value = make_value(TYPE_ARRAY);
    value.array_value = array;
    put_value(cell, value);
    release_array(array); /* put_value has its own hold of it. */
}

static Array* array_of(Cell* cell)
{
    if (cell->value.type != TYPE_ARRAY) sb_raise_error(-15, "ERR_BP", "Target is not an array.");
    if (!cell->value.array_value) set_array(cell, new_array((ValueType)cell->value.int_value, 0, NULL));
    return cell->value.array_value;
}

/* What subscripts name: an element, or a string and one of its characters or a range of them, or a part of an
   array. A character that is null is none. */
typedef struct Place { Cell* cell; Array* array; Value character; } Place;

static Cell* find_loose_element(Array* array, int count, const Value* subscripts)
{
    LooseElement* element;
    int indexes[SB_MAX_SUBSCRIPTS];
    int i;
    for (i = 0; i < count; i++) indexes[i] = as_int(subscripts[i]);
    for (element = array->loose; element; element = element->next)
        if (element->count == count && memcmp(element->indexes, indexes, (size_t)count * sizeof *indexes) == 0) return &element->cell;
    element = (LooseElement*)allocate(sizeof *element);
    element->next = array->loose;
    element->count = count;
    memcpy(element->indexes, indexes, sizeof indexes);
    element->cell = new_element(array);
    array->loose = element;
    return &element->cell;
}

static Place find_place(Cell* cell, int count, const Value* subscripts)
{
    Place place = { NULL, NULL, { TYPE_NULL, 0, 0.0, NULL, NULL, 0 } };
    Array* array;
    Bound kept[SB_MAX_SUBSCRIPTS];
    int kept_count = 0;
    int first;
    int i;
    if (cell->value.type == TYPE_STRING && count == 1)
    {
        place.cell = cell;
        place.character = subscripts[0];
        return place;
    }
    array = array_of(cell);
    place.array = array;
    if (array->bound_count == 0 && !array->whole)
    {
        place.cell = find_loose_element(array, count, subscripts);
        return place;
    }
    first = array->first;
    for (i = 0; i < count; i++)
    {
        if (i == array->bound_count)
        {
            /* With DIM a$(2,3), a$(1) is a string and a$(1,2) its second character. */
            if (kept_count > 0 || array->text_length < 0 || i != count - 1) out_of_range();
            place.character = subscripts[i];
            break;
        }
        if (subscripts[i].type == TYPE_RANGE)
        {
            int start = subscripts[i].int_value == INT_MIN ? 0 : subscripts[i].int_value;
            int finish = subscripts[i].length == INT_MIN ? array->bounds[i].last : subscripts[i].length;
            if (start < 0 || start > finish || finish > array->bounds[i].last) out_of_range();
            first += start * array->bounds[i].stride;
            kept[kept_count].last = finish - start;
            kept[kept_count++].stride = array->bounds[i].stride;
        }
        else
        {
            int index = as_integer(subscripts[i]);
            if (index < 0 || index > array->bounds[i].last) out_of_range();
            first += index * array->bounds[i].stride;
        }
    }
    if (kept_count == 0 && count >= array->bound_count) place.cell = &array->elements[first];
    else
    {
        Array* part = (Array*)allocate(sizeof(Array));
        *part = *array;
        part->references = 1;
        part->whole = array->whole ? array->whole : array;
        part->whole->references++;
        part->first = first;
        for (i = count; i < array->bound_count; i++) kept[kept_count++] = array->bounds[i];
        part->bound_count = kept_count;
        memcpy(part->bounds, kept, (size_t)kept_count * sizeof *kept);
        keep(NULL, part);
        place.array = part;
    }
    return place;
}

static Value part_value(Array* part)
{
    Value value = make_value(TYPE_ARRAY);
    value.array_value = part;
    return value;
}

/* The subscripts of a call, given after their number. */
#define READ_SUBSCRIPTS(count, subscripts) \
    Value subscripts[SB_MAX_SUBSCRIPTS]; \
    do { \
        va_list args; \
        int subscript; \
        if (count > SB_MAX_SUBSCRIPTS) bad_parameter(); \
        va_start(args, count); \
        for (subscript = 0; subscript < count; subscript++) subscripts[subscript] = va_arg(args, Value); \
        va_end(args); \
    } while (0)

/* The variable that a routine's parameter stands for: an element, or a part of the array, such as a row. It is
   there until the statement ends, even when the array meets another DIM. */
Cell* get_array_cell(Cell* array_cell, int count, ...)
{
    READ_SUBSCRIPTS(count, subscripts);
    Place place = find_place(array_cell, count, subscripts);
    if (place.character.type != TYPE_NULL)
        sb_raise_error(-15, "ERR_BP", "String character targets cannot be used as by-reference storage locations.");
    if (!place.cell)
    {
        Cell* part = (Cell*)new_text((int)sizeof(Cell));
        *part = make_cell(part_value(place.array));
        return part;
    }
    keep_value(part_value(place.array));
    return place.cell;
}

static Value read_place(Place place)
{
    if (!place.cell) return part_value(place.array);
    if (place.character.type == TYPE_NULL) return place.cell->value;
    if (place.character.type == TYPE_RANGE) return get_string_slice(place.cell, place.character);
    return get_string_char_value(place.cell, as_int(place.character));
}

Value get_array_value(Cell* array_cell, int count, ...)
{
    READ_SUBSCRIPTS(count, subscripts);
    return read_place(find_place(array_cell, count, subscripts));
}

/* The same as an argument of a built-in, which reads an element, but not a part of a string, later. */
Value get_array_place(Cell* array_cell, int count, ...)
{
    READ_SUBSCRIPTS(count, subscripts);
    Place place = find_place(array_cell, count, subscripts);
    if (!place.cell || place.character.type != TYPE_NULL) return read_place(place);
    keep_value(part_value(place.array));
    return make_place(place.cell);
}

/* The same of a$(1), which is an element if a$ turns out to be an array. */
Value get_character_place(Cell* source, Value index)
{
    return source->value.type == TYPE_ARRAY ? get_array_place(source, 1, index) : get_string_char_value(source, as_int(index));
}

void set_array_value(Cell* array_cell, Value value, int count, ...)
{
    READ_SUBSCRIPTS(count, subscripts);
    Place place = find_place(array_cell, count, subscripts);
    if (!place.cell) sb_raise_error(-15, "ERR_BP", "Only one element of an array can be assigned at a time.");
    if (place.character.type == TYPE_NULL) store_value(place.cell, value);
    else if (place.character.type == TYPE_RANGE)
        set_string_slice(place.cell,
            place.character.int_value == INT_MIN ? make_null() : make_int(place.character.int_value),
            place.character.length == INT_MIN ? make_null() : make_int(place.character.length), value);
    else set_string_char_value(place.cell, as_int(place.character), value);
}

/* Bounds that are known before the program runs. */
void register_array_dimensions(Cell* array_cell, ValueType element_type, int count, ...)
{
    va_list args;
    int dimensions[SB_MAX_SUBSCRIPTS];
    int i;
    if (count <= 0 || count > SB_MAX_SUBSCRIPTS) return;
    va_start(args, count);
    for (i = 0; i < count; i++) dimensions[i] = va_arg(args, int);
    va_end(args);
    set_array(array_cell, new_array(element_type, count, dimensions));
}

static int dimension_size(Value value)
{
    int size = as_integer(value);
    if (size < 0) out_of_range();
    return size;
}

/* DIM empties the array and gives it its size, every time it runs. */
void dimension_array(Cell* array_cell, ValueType element_type, int count, ...)
{
    int dimensions[SB_MAX_SUBSCRIPTS];
    int i;
    READ_SUBSCRIPTS(count, bounds);
    for (i = 0; i < count; i++) dimensions[i] = dimension_size(bounds[i]);
    set_array(array_cell, new_array(element_type, count, dimensions));
}

void dimension_string(Cell* cell, Value length)
{
    int size = dimensioned_length(dimension_size(length));
    cell->has_max_length = 1;
    cell->max_length = size;
    put_value(cell, make_string(""));
}

/* DIMN: a bound of an array, or the length that DIM gave a string. */
Value get_dimension(Cell* cell, int one_based_dimension)
{
    Array* array;
    if (cell->value.type != TYPE_ARRAY) return make_int(cell->has_max_length && one_based_dimension == 1 ? cell->max_length : 0);
    array = array_of(cell);
    if (one_based_dimension < 1) return make_int(0);
    if (one_based_dimension <= array->bound_count) return make_int(array->bounds[one_based_dimension - 1].last);
    return make_int(one_based_dimension == array->bound_count + 1 && array->text_length >= 0 ? array->text_length : 0);
}

/* ---- FOR loops ---- */

static void set_for_variable(ForLoop* loop, double value)
{
    store_value(loop->variable, loop->is_integer ? make_int((int)round_to_integer(value)) : make_float(value));
}

/* As on the QL, the variable is cleared before the first start is worked out: FOR n=n TO 5 starts from 0. */
ForLoop new_for_loop(Cell* variable, int is_integer, int id, int item_count, int is_parameter)
{
    ForLoop loop;
    memset(&loop, 0, sizeof loop);
    loop.variable = variable;
    loop.id = id;
    loop.is_parameter = is_parameter;
    loop.is_integer = is_integer;
    if (!variable->loop) variable->loop = (ForState*)allocate(sizeof(ForState));
    memset(variable->loop, 0, sizeof(ForState));
    variable->loop->id = id;
    variable->loop->is_parameter = is_parameter;
    variable->loop->item_count = item_count;
    set_for_variable(&loop, 0.0);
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
    return (step > 0.0 ? ql_subtract(value, end) : ql_subtract(end, value)) <= for_loop_tolerance(step);
}

/* Steps the variable on in its range, or returns 0 when the loop has to go on to its next item. The body may
   have changed the variable. As in the ROM, a value within the tolerance of the end becomes the end, so 0 TO 1
   STEP .1 ends at 1 exactly. After the last pass the variable keeps the value it had there. */
int next_in_for_range(ForLoop* loop)
{
    /* GO TO can reach a loop's end before its FOR has run. */
    ForState* state = loop->variable ? loop->variable->loop : NULL;
    int is_other;
    if (!state) not_found();
    /* A later FOR on the variable has taken it from this loop, which ends when that one has no more passes. When it
       has, the QL goes on in that loop, even in a routine that has returned. That is an error here. The QL drops a
       loop on a parameter when its routine returns, so that this one finds none. */
    is_other = state->id != loop->id;
    if (is_other && (state->item < state->item_count || (state->is_parameter && !loop->is_parameter))) not_found();
    if (state->has_range && state->step != 0.0)
    {
        double value = ql_add(as_double(loop->variable->value), state->step);
        if (for_loop_covers(value, state->end, state->step))
        {
            if (is_other) not_found();
            set_for_variable(loop, fabs(ql_subtract(value, state->end)) <= for_loop_tolerance(state->step) ? state->end : value);
            loop->ended_by = 0;
            return 1;
        }
    }
    loop->item = is_other ? -1 : state->item;
    return 0;
}

/* An item of a FOR loop's list that is one value. */
void take_for_value(ForLoop* loop, Value value)
{
    set_for_variable(loop, as_double(value));
    loop->variable->loop->has_range = 0;
    loop->variable->loop->item++;
    loop->ended_by = 0;
}

/* One that is a range: first its start, then its end, and then its step, which returns 0 when it has no pass. */
void start_for_range(ForLoop* loop, Value start)
{
    loop->variable->loop->start = as_double(start);
    set_for_variable(loop, loop->variable->loop->start);
}

void end_for_range(ForLoop* loop, Value end) { loop->variable->loop->end = as_double(end); }

int step_for_range(ForLoop* loop, Value step)
{
    ForState* state = loop->variable->loop;
    state->step = as_double(step);
    state->has_range = 1;
    state->item++;
    if (!for_loop_covers(state->start, state->end, state->step)) return 0;
    loop->ended_by = 0;
    return 1;
}

/* After the last pass: which NEXT has ended it, and the program goes on behind that, or 0 for the loop's end. */
int take_for_next(ForLoop* loop)
{
    int ended_by = loop->ended_by;
    loop->ended_by = 0;
    return ended_by;
}

/* ---- The clock ---- */

/* The QL counts the seconds since the start of 1961, a Sunday. */
static double current_ql_seconds(void) { return (double)time(NULL) + 283996800.0; }

static Value day_text(double seconds)
{
    static const char* days[] = { "Sun", "Mon", "Tue", "Wed", "Thu", "Fri", "Sat" };
    int day = (int)fmod(floor(seconds / 86400.0), 7.0);
    return make_string(days[(day + 7) % 7]);
}

static Value date_text(double seconds)
{
    static const char* months[] = { "Jan", "Feb", "Mar", "Apr", "May", "Jun", "Jul", "Aug", "Sep", "Oct", "Nov", "Dec" };
    static const int lengths[] = { 31, 28, 31, 30, 31, 30, 31, 31, 30, 31, 30, 31 };
    long day = (long)floor(seconds / 86400.0);
    long second = (long)(seconds - day * 86400.0);
    int year = 1961;
    int month = 0;
    int is_leap = 0;
    char text[64];
    while (day < 0) { year -= 4; day += 1461; }
    while (day >= 1461) { year += 4; day -= 1461; }
    while (day >= (is_leap ? 366 : 365)) { day -= 365; year++; is_leap = year % 4 == 0; }
    while (day >= lengths[month] + (month == 1 && is_leap)) { day -= lengths[month] + (month == 1 && is_leap); month++; }
    snprintf(text, sizeof text, "%04d %s %02ld %02ld:%02ld:%02ld", year, months[month], day + 1, second / 3600, second / 60 % 60, second % 60);
    return copy_text(text, (int)strlen(text));
}

/* ---- Memory ---- */

/* On a QL PEEK and POKE work on its memory. On a PC a program has some of its own, which starts with noughts. */
#if defined(QDOS)
static int peek_byte(int address) { return SB_Peek(address) & 255; }
static void poke_byte(int address, int value) { SB_Poke(address, value & 255); }
#else
typedef struct MemoryPage { struct MemoryPage* next; int number; unsigned char bytes[4096]; } MemoryPage;
static MemoryPage* sb_memory = NULL;

static unsigned char* memory_byte(int address)
{
    MemoryPage* page;
    if (address < 0) bad_parameter();
    for (page = sb_memory; page && page->number != address / 4096; page = page->next) {}
    if (!page)
    {
        page = (MemoryPage*)allocate(sizeof *page);
        memset(page->bytes, 0, sizeof page->bytes);
        page->number = address / 4096;
        page->next = sb_memory;
        sb_memory = page;
    }
    return &page->bytes[address % 4096];
}
static int peek_byte(int address) { return *memory_byte(address); }
static void poke_byte(int address, int value) { *memory_byte(address) = (unsigned char)value; }
#endif

/* The high byte comes first, as on the QL, and a word has a sign. */
static Value peek_memory(int address, int width)
{
    uint32_t value = 0;
    int i;
    for (i = 0; i < width; i++) value = (value << 8) | (uint32_t)peek_byte(address + i);
    return width == 4 ? make_float((double)(int32_t)value) : make_int(width == 2 ? (int16_t)value : (int)value);
}

static void poke_memory(int address, int value, int width)
{
    int i;
    for (i = 0; i < width; i++) poke_byte(address + i, (int)((uint32_t)value >> (8 * (width - 1 - i))));
}

/* ---- The console ---- */

/* The console of a PC takes UTF-8 while the program runs. */
#if defined(_WIN32)
static UINT sb_console_code_page = 0;
static void restore_console(void) { SetConsoleOutputCP(sb_console_code_page); }
static void prepare_console(void)
{
    DWORD mode;
    if (!GetConsoleMode(GetStdHandle(STD_OUTPUT_HANDLE), &mode)) return;
    sb_console_code_page = GetConsoleOutputCP();
    if (sb_console_code_page != CP_UTF8 && SetConsoleOutputCP(CP_UTF8)) atexit(restore_console);
}
#else
static void prepare_console(void) {}
#endif

/* Whether keys can be read from the console one at a time. */
static int runtime_reads_keys(void)
{
#if defined(_WIN32)
    DWORD console_mode;
    return GetConsoleMode(GetStdHandle(STD_INPUT_HANDLE), &console_mode) != 0;
#else
    return 0;
#endif
}

/* The QL's code of a key pressed at the console, which this uses up, or -1. A key that the QL has no code
   for is 0. */
static int runtime_key_pressed(void)
{
#if defined(_WIN32)
    if (_kbhit())
    {
        int key = _getch();
        if (key == '\r') return 10;
        if (key != 0 && key != 0xE0) return key;
        switch (_getch())
        {
            case 75: return 192; /* left */
            case 77: return 200; /* right */
            case 72: return 208; /* up */
            case 80: return 216; /* down */
            default: return 0;
        }
    }
#endif
    return -1;
}

/* INKEY$ and INKEY: a key, waiting for one for so many of the QL's 50 frames a second, or as long as it takes
   when the number is negative. -1 is no key. Where the console's keys cannot be read there is none, but a wait
   for as long as it takes reads a character of the input. */
static int runtime_read_key(int frames)
{
    clock_t end_time = clock() + (clock_t)frames * (CLOCKS_PER_SEC / 50);
    int reads_keys = runtime_reads_keys();
    int key;
    if (frames < 0 && !reads_keys) return getchar();
    while ((key = reads_keys ? runtime_key_pressed() : -1) < 0 && (frames < 0 || clock() < end_time))
    {
#if defined(_WIN32)
        Sleep(10);
#endif
    }
    return key;
}

/* Waits for a key or for so many of the QL's 50 frames a second. A negative number waits for a key as
   long as it takes. Where the console's keys cannot be read, that takes a line of input. */
static void runtime_pause(int frames)
{
    clock_t ticks_per_frame = CLOCKS_PER_SEC / 50;
    clock_t end_time = (clock() / ticks_per_frame + frames) * ticks_per_frame;
    int reads_keys = runtime_reads_keys();
    if (frames < 0 && !reads_keys)
    {
        int character;
        do character = getchar(); while (character != EOF && character != '\n');
        return;
    }
    while (!(reads_keys && runtime_key_pressed() >= 0) && (frames < 0 || clock() < end_time))
    {
#if defined(_WIN32)
        Sleep(10);
#endif
    }
}

/* ---- Channels ---- */

/* The table of channels is libcport's. What it does not keep is kept here: what a channel is, PRINT's column,
   and whether its file was last read or written. Channels 0 to 2 are the console when the program starts. */
typedef enum ChannelKind { CHANNEL_CLOSED, CHANNEL_CONSOLE, CHANNEL_FILE } ChannelKind;
typedef struct ChannelState { ChannelKind kind; int can_read; int can_write; int column; int last_use; } ChannelState;
enum { USE_NONE, USE_READ, USE_WRITE };

static ChannelState* sb_channels = NULL;
static int sb_channel_count = 0;
static Value sb_input_channel;

static int channel_id(Value channel, int default_channel)
{
    int id = channel.type == TYPE_NULL ? default_channel : as_int(channel);
#ifdef SB_CPORT_CHANNEL_COUNT
    if (id >= SB_CPORT_CHANNEL_COUNT) runtime_not_supported("Channel number is outside the supported range.");
#endif
    if (id < 0) bad_parameter();
    return id;
}

static ChannelState* channel_state(int id)
{
    if (id >= sb_channel_count)
    {
        int count = id + 16;
        int i;
        ChannelState* channels = (ChannelState*)realloc(sb_channels, (size_t)count * sizeof *channels);
        if (!channels) out_of_memory();
        memset(channels + sb_channel_count, 0, (size_t)(count - sb_channel_count) * sizeof *channels);
        for (i = sb_channel_count; i < 3; i++) channels[i].kind = CHANNEL_CONSOLE;
        sb_channels = channels;
        sb_channel_count = count;
    }
    return &sb_channels[id];
}

/* The state of a channel that a statement works on, which has to be open. */
static ChannelState* open_channel(int id)
{
    ChannelState* state = channel_state(id);
    if (state->kind == CHANNEL_CLOSED) channel_not_open();
    return state;
}

static FILE* console_writer(int id)
{
    FILE* file = FNO(id);
    return !file || file == stdin ? stdout : file;
}

static FILE* console_reader(int id)
{
    FILE* file = FNO(id);
    return !file || file == stdout || file == stderr ? stdin : file;
}

/* C wants a file's position set between reading it and writing it, which OPEN's files allow. */
static FILE* use_file(int id, int use)
{
    ChannelState* state = open_channel(id);
    if (state->kind != CHANNEL_FILE) bad_parameter();
    if (use == USE_READ && !state->can_read) end_of_file();
    if (use == USE_WRITE && !state->can_write) read_only();
    if (state->last_use != USE_NONE && state->last_use != use) fseek(FNO(id), 0, SEEK_CUR);
    state->last_use = use;
    return FNO(id);
}

/* The window that a statement draws in. */
static FILE* window_of(int id)
{
    if (open_channel(id)->kind == CHANNEL_FILE) bad_parameter();
    return console_writer(id);
}

static int file_exists(const char* path)
{
#if defined(_WIN32)
    DWORD attributes = GetFileAttributesA(path);
    return attributes != INVALID_FILE_ATTRIBUTES && !(attributes & FILE_ATTRIBUTE_DIRECTORY);
#else
    FILE* file = fopen(path, "rb");
    if (file) fclose(file);
    return file != NULL;
#endif
}

/* The error that a file could not be opened, removed or renamed for. */
static void file_error(const char* path)
{
#if defined(_WIN32)
    if (file_exists(path)) in_use();
#else
    (void)path;
    if (errno != 0 && errno != ENOENT && errno != EINVAL) in_use();
#endif
    not_found();
}

/* A path without the spaces around it. */
static char* path_of(Value value)
{
    Text path = text_of(value);
    while (path.length > 0 && path.start[0] == ' ') { path.start++; path.length--; }
    while (path.length > 0 && path.start[path.length - 1] == ' ') path.length--;
    if (path.length == 0) bad_parameter();
    return (char*)copy_text(path.start, path.length).string_value;
}

static int is_console_device(const char* path)
{
    char device[4];
    memcpy(device, path, strlen(path) < 3 ? strlen(path) + 1 : 3);
    device[3] = '\0';
    return (ci_compare(device, "CON") == 0 || ci_compare(device, "SCR") == 0) && (path[3] == '\0' || path[3] == '_');
}

static void close_channel(int id)
{
    int other;
    ChannelState* state = channel_state(id);
    if (state->kind == CHANNEL_FILE)
        for (other = 0; other < sb_channel_count; other++)
            if (other != id && sb_channels[other].kind == CHANNEL_FILE && FNO(other) == FNO(id)) FNO(id) = NULL;
    if (FNO(id)) _SB_Close(&sb_channo[id]);
    memset(state, 0, sizeof *state);
}

static void set_file_position(int id, double position)
{
    FILE* file;
    long end;
    if (open_channel(id)->kind != CHANNEL_FILE) bad_parameter();
    file = FNO(id);
    fseek(file, 0, SEEK_END);
    end = ftell(file);
    fseek(file, position < 0.0 ? 0L : position > (double)end ? end : (long)position, SEEK_SET);
    channel_state(id)->last_use = USE_NONE;
}

/* How OPEN and its kin open a file. APPEND makes one that is not there, as OPEN_NEW does. */
typedef enum OpenMode { MODE_READ, MODE_UPDATE, MODE_NEW, MODE_APPEND } OpenMode;

static void open_file(int id, char* path, OpenMode mode)
{
    static char* modes[] = { "rb", "r+b", "w+b", "r+b" };
    ChannelState* state;
    close_channel(id);
    state = channel_state(id);
    if (is_console_device(path))
    {
#if defined(QDOS)
        if (_SB_Open(&sb_channo[id], path, "r+") != 0) not_found();
#endif
        state->kind = CHANNEL_CONSOLE;
        return;
    }
    errno = 0;
    if (mode == MODE_NEW && file_exists(path)) already_exists();
    if (_SB_Open(&sb_channo[id], path, modes[mode]) != 0)
        if (mode != MODE_APPEND || _SB_Open(&sb_channo[id], path, modes[MODE_NEW]) != 0) file_error(path);
    state->kind = CHANNEL_FILE;
    state->can_read = 1;
    state->can_write = mode != MODE_READ;
    if (mode == MODE_APPEND) set_file_position(id, HUGE_VAL);
}

static int channel_eof(int id)
{
    FILE* file;
    long position;
    long end;
    if (open_channel(id)->kind != CHANNEL_FILE) return 0;
    file = FNO(id);
    position = ftell(file);
    fseek(file, 0, SEEK_END);
    end = ftell(file);
    fseek(file, position, SEEK_SET);
    channel_state(id)->last_use = USE_NONE;
    return position >= end;
}

static int read_byte(FILE* file)
{
    int byte = fgetc(file);
    if (byte == EOF) end_of_file();
    return byte;
}

static void write_bytes(FILE* file, const void* bytes, int length)
{
    fwrite(bytes, 1, (size_t)length, file);
    fflush(file);
}

/* ---- PRINT ---- */

/* What a statement writes, which goes out at once. */
typedef struct Output { char* text; int length; int room; int column; } Output;

static void add_text(Output* output, const char* text, int length)
{
    int i;
    if (output->length + length > output->room)
    {
        int room = (output->length + length) * 2 + 64;
        char* longer = new_text(room);
        memcpy(longer, output->text, (size_t)output->length);
        output->text = longer;
        output->room = room;
    }
    memcpy(output->text + output->length, text, (size_t)length);
    output->length += length;
    for (i = 0; i < length; i++)
    {
        if (text[i] == '\n' || text[i] == '\r') output->column = 0;
        else output->column++;
    }
}

static void add_spaces(Output* output, int count)
{
    while (count-- > 0) add_text(output, " ", 1);
}

/* The markers that stand for the separators among PRINT's items. */
#define PRINT_MARKER(name) "\xEE\x80\x80" "PRINT_" name "\xEE\x80\x80"

static int is_marker(Value value, const char* marker)
{
    size_t length = strlen(marker);
    return value.type == TYPE_STRING && value.length == (int)length && memcmp(value.string_value, marker, length) == 0;
}

/* Lays out the items: a comma moves to the next 8-column zone, '!' gives a space unless at the start of the line,
   and 'TO n' moves to column n (the next item), by one space at least. Items that meet, after ';', are written one
   after the other. */
static void add_items(Output* output, const Value* items, int count)
{
    int i;
    for (i = 0; i < count; i++)
    {
        Text text;
        if (items[i].type == TYPE_STRING && items[i].length > 3 && items[i].string_value[0] == '\xEE')
        {
            if (is_marker(items[i], PRINT_MARKER("CONTINUE"))) continue;
            if (is_marker(items[i], PRINT_MARKER("COMMA"))) { add_spaces(output, 8 - output->column % 8); continue; }
            if (is_marker(items[i], PRINT_MARKER("PLING"))) { add_spaces(output, output->column > 0); continue; }
            if (is_marker(items[i], PRINT_MARKER("NEWLINE"))) { add_text(output, "\n", 1); continue; }
            if (is_marker(items[i], PRINT_MARKER("TO")) && i + 1 < count)
            {
                int spaces = as_int(items[++i]) - output->column;
                add_spaces(output, spaces > 1 ? spaces : 1);
                continue;
            }
        }
        text = text_of(items[i]);
        add_text(output, text.start, text.length);
    }
}

#if !defined(QDOS)
/* The length of the UTF-8 character that text starts with, when it is one that has no QL code, or 0. */
static int utf8_length(const unsigned char* text, int length)
{
    int count = text[0] >= 0xF0 && text[0] < 0xF5 ? 4 : text[0] >= 0xE0 && text[0] < 0xF0 ? 3 : text[0] >= 0xC4 && text[0] < 0xE0 ? 2 : 0;
    int i;
    if (count > length) return 0;
    for (i = 1; i < count; i++)
        if ((text[i] & 0xC0) != 0x80) return 0;
    return count;
}
#endif

/* A character is one byte. The console of a PC has it as UTF-8. */
static void write_to_console(FILE* writer, const char* text, int length)
{
#if defined(QDOS)
    fwrite(text, 1, (size_t)length, writer);
#else
    int start = 0;
    int i = 0;
    while (i < length)
    {
        unsigned char character = (unsigned char)text[i];
        int unit = character < 128 ? 1 : utf8_length((const unsigned char*)text + i, length - i);
        if (unit > 0) { i += unit; continue; }
        fwrite(text + start, 1, (size_t)(i - start), writer);
        fputc(0xC0 | (character >> 6), writer);
        fputc(0x80 | (character & 0x3F), writer);
        start = ++i;
    }
    fwrite(text + start, 1, (size_t)(length - start), writer);
#endif
    fflush(writer);
}

static void write_output(int id, const Output* output)
{
    ChannelState* state = open_channel(id);
    if (state->kind == CHANNEL_FILE) write_bytes(use_file(id, USE_WRITE), output->text, output->length);
    else write_to_console(console_writer(id), output->text, output->length);
    state->column = output->column;
}

static Output new_output(int column)
{
    Output output;
    output.text = NULL;
    output.length = 0;
    output.room = 0;
    output.column = column;
    add_text(&output, "", 0);
    return output;
}

static void print_items(Value channel, const Value* items, int count)
{
    int id = channel_id(channel, 1);
    Output output = new_output(open_channel(id)->column);
    add_items(&output, items, count);
    /* A separator at the end keeps the cursor on the line. */
    if (count == 0 || !is_marker(items[count - 1], PRINT_MARKER("CONTINUE"))) add_text(&output, "\n", 1);
    write_output(id, &output);
}

/* ---- INPUT, GET and PUT ---- */

/* Reads a line of any length, without its end. Returns 0 when there is no more. */
static int read_line(Value channel, Value* line)
{
    int id = channel_id(channel, 0);
    ChannelState* state = open_channel(id);
    int is_file = state->kind == CHANNEL_FILE;
    FILE* reader;
    int length = 0;
    int room = 120;
    char* text = new_text(room);
    int character;
    if (is_file && !state->can_read) return 0;
    reader = is_file ? use_file(id, USE_READ) : console_reader(id);
    while ((character = fgetc(reader)) != EOF && character != '\n')
    {
        if (length == room)
        {
            char* longer = new_text(room *= 2);
            memcpy(longer, text, (size_t)length);
            text = longer;
        }
        text[length++] = (char)character;
#if !defined(QDOS)
        /* The console of a PC has characters as UTF-8. */
        if (!is_file && length > 1 && (character & 0xC0) == 0x80 && ((unsigned char)text[length - 2] & 0xFE) == 0xC2)
        {
            length--;
            text[length - 1] = (char)((text[length - 1] & 3) << 6 | (character & 0x3F));
        }
#endif
    }
    if (length == 0 && character == EOF) return 0;
    while (length > 0 && text[length - 1] == '\r') length--;
    if (!is_file) state->column = 0;
    *line = make_text(text, length);
    return 1;
}

/* As on the QL, INPUT writes its prompts only to a window, not to a file that it reads. */
static int shows_prompts(Value channel) { return open_channel(channel_id(channel, 1))->kind != CHANNEL_FILE; }

/* Writes INPUT's prompts, which are laid out as PRINT's items are. Without a variable, INPUT waits for a line and
   forgets it. */
void execute_input(Value channel, int has_variables, int prompt_count, ...)
{
    Value prompts[prompt_count + 1];
    Value line;
    va_list args;
    int i;
    sb_runtime_init();
    va_start(args, prompt_count);
    for (i = 0; i < prompt_count; i++) prompts[i] = argument_value(va_arg(args, Value));
    va_end(args);
    channel = argument_value(channel);
    sb_input_channel = channel;
    if (!shows_prompts(channel)) return;
    if (prompt_count > 0)
    {
        Output output = new_output(0);
        add_items(&output, prompts, prompt_count);
        write_output(channel_id(channel, 1), &output);
    }
    if (!has_variables) read_line(channel, &line);
}

/* What INPUT and GET read for a variable: a parameter has the type of what it stands for. */
ValueType input_type(const Cell* cell)
{
    ValueType type = cell->type != TYPE_NULL ? cell->type : cell->value.type;
    return type == TYPE_STRING || type == TYPE_INT ? type : TYPE_FLOAT;
}

/* Each variable of an INPUT takes a line of its own. */
Value read_input_value(ValueType target_type)
{
    Value line;
    if (!read_line(sb_input_channel, &line)) end_of_file();
    return coerce_assignment_value(target_type, line);
}

/* GET, BGET, PUT and BPUT: finds the file, goes to the place in it that they start from, and returns its channel. */
int start_file_transfer(Value channel, Value position)
{
    int id;
    sb_runtime_init();
    id = channel_id(argument_value(channel), 3);
    if (open_channel(id)->kind != CHANNEL_FILE) bad_parameter();
    position = argument_value(position);
    if (position.type != TYPE_NULL) set_file_position(id, as_double(position));
    return id;
}

/* As in Toolkit II, a float variable that gave the place to start from is given the place where the file is now, but
   not one that a FOR loop has used. */
void return_file_position(int id, Value position)
{
    Cell* cell = position.type == TYPE_PLACE ? cell_of_place(position) : NULL;
    if (cell && !cell->loop && input_type(cell) == TYPE_FLOAT) store_value(cell, make_float((double)ftell(FNO(id))));
}

Value get_byte_from_file(int id, ValueType type)
{
    if (type == TYPE_STRING) bad_parameter();
    return make_int(read_byte(use_file(id, USE_READ)));
}

/* The QL holds an integer as two bytes, a float as six, and a string as its length, a word, and its characters. */
Value get_from_file(int id, ValueType type)
{
    FILE* file = use_file(id, USE_READ);
    unsigned char bytes[6];
    char* text;
    int length;
    int i;
    if (type != TYPE_INT && type != TYPE_STRING)
    {
        for (i = 0; i < 6; i++) bytes[i] = (unsigned char)read_byte(file);
        return make_float(float_of_bytes(bytes));
    }
    length = read_byte(file) << 8;
    length = (int16_t)(length | read_byte(file));
    if (type == TYPE_INT) return make_int(length);
    if (length < 0) out_of_range();
    text = new_text(length);
    for (i = 0; i < length; i++) text[i] = (char)read_byte(file);
    return make_text(text, length);
}

/* GET #6,a$(1). Toolkit II changes a copy of the character, unless DIM made the string. If a$ turns out to be an
   array, a$(1) is an element. */
void get_character_from_file(int id, Cell* target, Value index, int is_byte)
{
    int is_element = target->value.type == TYPE_ARRAY;
    Value value;
    if (is_element) get_array_cell(target, 1, index);
    else get_string_char_value(target, as_int(index));
    if (is_byte) bad_parameter();
    value = get_from_file(id, TYPE_STRING);
    if (is_element || target->has_max_length) set_string_char_value(target, as_int(index), value);
}

static void write_word(FILE* file, int number)
{
    unsigned char bytes[2];
    bytes[0] = (unsigned char)(number >> 8);
    bytes[1] = (unsigned char)number;
    write_bytes(file, bytes, 2);
}

/* PUT. Its values have been worked out by now, and that may have moved in the file. */
void put_to_file(Value channel, Value position, int count, ...)
{
    int id = start_file_transfer(channel, position);
    FILE* file = use_file(id, USE_WRITE);
    unsigned char bytes[6];
    va_list args;
    va_start(args, count);
    while (count-- > 0)
    {
        Value value = argument_value(va_arg(args, Value));
        if (value.type == TYPE_INT) write_word(file, value.int_value);
        else if (value.type == TYPE_STRING)
        {
            write_word(file, value.length);
            write_bytes(file, value.string_value, value.length);
        }
        else
        {
            if (value.type != TYPE_FLOAT) error_in_expression();
            float_to_bytes(value.float_value, bytes);
            write_bytes(file, bytes, 6);
        }
    }
    va_end(args);
    return_file_position(id, position);
}

/* BPUT writes a number as a byte, and a string's characters. */
void put_bytes_to_file(Value channel, Value position, int count, ...)
{
    int id = start_file_transfer(channel, position);
    FILE* file = use_file(id, USE_WRITE);
    va_list args;
    va_start(args, count);
    while (count-- > 0)
    {
        Value value = argument_value(va_arg(args, Value));
        int number = value.type == TYPE_STRING ? 0 : as_int(value);
        unsigned char byte = (unsigned char)number;
        if (number != byte) overflow();
        write_bytes(file, value.type == TYPE_STRING ? (const void*)value.string_value : &byte, value.type == TYPE_STRING ? value.length : 1);
    }
    va_end(args);
    return_file_position(id, position);
}

/* ---- DATA ---- */

Value read_data_value(ValueType target_type)
{
    Value value;
    if (sb_data_pointer >= sb_data_count) end_of_file();
    /* An item is used up even when it cannot be worked out. */
    value = sb_data[sb_data_pointer++];
    if (value.type == TYPE_NULL) value = evaluate_data(sb_data_pointer - 1);
    return coerce_assignment_value(target_type, value);
}

/* After the last DATA there is nothing for READ. */
void restore_to_line(int line)
{
    int i;
    sb_data_pointer = sb_data_count;
    for (i = sb_restore_point_count - 1; i >= 0; i--)
        if (sb_restore_points[i].line >= line) sb_data_pointer = sb_restore_points[i].slot;
}

/* ---- Files ---- */

static void copy_file(const char* source_path, const char* target_path)
{
    char buffer[4096];
    size_t count;
    FILE* source;
    FILE* target;
    int is_copied = 1;
    errno = 0;
    source = fopen(source_path, "rb");
    if (!source) file_error(source_path);
    if (file_exists(target_path))
    {
        fclose(source);
        already_exists();
    }
    errno = 0;
    target = fopen(target_path, "wb");
    if (!target)
    {
        fclose(source);
        file_error(target_path);
    }
    while (is_copied && (count = fread(buffer, 1, sizeof buffer, source)) > 0) is_copied = fwrite(buffer, 1, count, target) == count;
    is_copied = !ferror(source) && is_copied;
    fclose(source);
    if (fclose(target) != 0 || !is_copied) sb_raise_error(-11, "ERR_DF", "Drive full");
}

static void delete_file(char* path)
{
    if (SB_Delete(path) != 0 && file_exists(path)) in_use();
}

static void rename_file(char* old_name, char* new_name)
{
    if (!file_exists(old_name)) not_found();
    if (file_exists(new_name)) already_exists();
    errno = 0;
    if (SB_Rename(old_name, new_name) != 0) file_error(old_name);
}

/* ---- Built-in functions ---- */

static Value string_part(Value source, int start, int length)
{
    Text text = text_of(source);
    if (start < 0) start = 0;
    if (start > text.length) start = text.length;
    if (length < 0) length = 0;
    if (length > text.length - start) length = text.length - start;
    return source.type == TYPE_STRING ? make_text(text.start + start, length) : copy_text(text.start + start, length);
}

/* FILL$: the first two characters of the string, repeated to the given length. */
static Value fill_string(Value source, int length)
{
    Text text = text_of(source);
    char* filled;
    int i;
    if (length < 0 || text.length == 0) bad_parameter();
    filled = new_text(length);
    for (i = 0; i < length; i++) filled[i] = text.start[text.length > 1 ? i % 2 : 0];
    return make_text(filled, length);
}

/* REPL$: a string with characters of it, from start on, replaced. A negative count is as many as the new ones. */
static Value replace_string(Value source, Value replacement, int start, int count)
{
    Text text = text_of(source);
    Text new_part = text_of(replacement);
    char* replaced;
    int first = start < 1 ? 0 : start - 1;
    if (first > text.length) first = text.length;
    if (count > text.length - first) count = text.length - first;
    replaced = new_text(text.length - count + new_part.length);
    memcpy(replaced, text.start, (size_t)first);
    memcpy(replaced + first, new_part.start, (size_t)new_part.length);
    memcpy(replaced + first + new_part.length, text.start + first + count, (size_t)(text.length - first - count));
    return make_text(replaced, text.length - count + new_part.length);
}

/* VAL: the number that the whole of a text is, or 0. */
static double number_of_text(Value value)
{
    Text text = text_of(value);
    char* digits = new_text(text.length);
    char* end;
    double number;
    int length = 0;
    int i;
    for (i = 0; i < text.length; i++)
    {
        if (text.start[i] == ',' && length > 0) continue;
        if (!strchr("0123456789+-.eE \t\n\r", text.start[i])) return 0.0;
        digits[length++] = text.start[i];
    }
    digits[length] = '\0';
    number = strtod(digits, &end);
    while (*end != '\0' && isspace((unsigned char)*end)) end++;
    return *end == '\0' ? ql_round(number) : 0.0;
}

/* When the sound of BEEP ends. */
static double sb_beep_end = 0.0;
static double clock_seconds(void) { return (double)clock() / CLOCKS_PER_SEC; }

/* BEEP duration, pitch: the duration counts 72 millionths of a second, and 0 goes on until the next BEEP. Without
   any number the sound stops. */
static void beep(const Value* args, int arg_count)
{
    int duration = arg_count > 0 ? as_integer(args[0]) & 0xFFFF : 0;
    if (arg_count == 1) bad_parameter();
    sb_beep_end = arg_count == 0 ? 0.0 : duration == 0 ? HUGE_VAL : clock_seconds() + duration * 0.000072;
    if (arg_count == 0) return;
    fputc('\a', stdout);
    fflush(stdout);
}

/* The names of the built-ins, with the fewest and the most arguments that a function takes. */
typedef enum BuiltInId
{
    F_ABS, F_ACOS, F_ACOT, F_ADATE, F_ASC, F_CODE, F_ASIN, F_ATAN, F_BEEPING, F_CHR, F_COS, F_COT, F_DATE, F_DATE_TEXT,
    F_DAY_TEXT, F_DEG, F_EOF, F_ERLIN, F_ERNUM, F_EXP, F_FILL, F_FPOS, F_GETENV, F_INKEY, F_INKEY_TEXT, F_INT, F_KEYROW,
    F_LEFT, F_LEN, F_LN, F_LOG, F_LOG10, F_MID, F_PEEK, F_PEEK_W, F_PEEK_L, F_PI, F_RAD, F_REPL, F_RIGHT, F_RND, F_ROUND,
    F_SGN, F_SIN, F_SQRT, F_STR, F_TAN, F_TIME, F_VAL,
    S_PRINT, S_INPUT, S_REFERENCE, S_RANDOMISE, S_MODE, S_PAUSE, S_FLUSH, S_BEEP, S_POKE, S_POKE_W, S_POKE_L, S_OPEN, S_OPEN_IN,
    S_OPEN_NEW, S_APPEND, S_CLOSE, S_DIR, S_CLS, S_REPORT, S_WINDOW, S_AT, S_CURSOR, S_CSIZE, S_CHAR_USE, S_S_FONT, S_INK,
    S_PAPER, S_STRIP, S_BORDER, S_LINE, S_CIRCLE, S_BLOCK, S_OVER, S_UNDER, S_FLASH, S_SCROLL, S_RECOL, S_SCALE, S_ARC,
    S_ELLIPSE, S_DELETE, S_COPY, S_COPY_N, S_RENAME, S_TRUNCATE, S_SET_POSITION, S_SET_CHANNEL, S_RUN, S_LOAD, S_LRUN,
    S_MERGE, S_MRUN, S_SAVE, S_NEW, S_SEXEC, S_SBYTES, S_CALL, S_MOVE, S_RESPR, S_LOADMEM, S_SAVEMEM, S_SYSVAR,
    BUILT_IN_COUNT, BUILT_IN_ERROR_NAME, BUILT_IN_UNKNOWN
} BuiltInId;

typedef struct BuiltIn { const char* name; int fewest; int most; } BuiltIn;

static const BuiltIn sb_builtins[BUILT_IN_COUNT] =
{
    { "ABS", 1, 1 }, { "ACOS", 1, 1 }, { "ACOT", 1, 1 }, { "ADATE", 1, 1 }, { "ASC", 1, 1 }, { "CODE", 1, 1 }, { "ASIN", 1, 1 },
    { "ATAN", 1, 1 }, { "BEEPING", 0, 0 }, { "CHR$", 1, 1 }, { "COS", 1, 1 }, { "COT", 1, 1 }, { "DATE", 0, 0 }, { "DATE$", 0, 1 },
    { "DAY$", 0, 1 }, { "DEG", 1, 1 }, { "EOF", 1, 1 }, { "ERLIN", 0, 0 }, { "ERNUM", 0, 0 }, { "EXP", 1, 1 }, { "FILL$", 2, 2 },
    { "FPOS", 1, 1 }, { "GETENV$", 1, 1 }, { "INKEY", 0, 2 }, { "INKEY$", 0, 2 }, { "INT", 1, 1 }, { "KEYROW", 1, 1 },
    { "LEFT$", 2, 2 }, { "LEN", 1, 1 }, { "LN", 1, 1 }, { "LOG", 1, 1 }, { "LOG10", 1, 1 }, { "MID$", 2, 3 }, { "PEEK", 1, 1 },
    { "PEEK_W", 1, 1 }, { "PEEK_L", 1, 1 }, { "PI", 0, 0 }, { "RAD", 1, 1 }, { "REPL$", 3, 4 }, { "RIGHT$", 2, 2 }, { "RND", 0, 2 },
    { "ROUND", 1, 1 }, { "SGN", 1, 1 }, { "SIN", 1, 1 }, { "SQRT", 1, 1 }, { "STR$", 1, 1 }, { "TAN", 1, 1 }, { "TIME", 0, 1 },
    { "VAL", 1, 1 },
    { "PRINT", 0, -1 }, { "INPUT", 0, -1 }, { "REFERENCE", 0, -1 }, { "RANDOMISE", 0, 1 }, { "MODE", 0, -1 }, { "PAUSE", 0, 1 }, { "FLUSH", 0, -1 },
    { "BEEP", 0, 8 }, { "POKE", 2, 2 }, { "POKE_W", 2, 2 }, { "POKE_L", 2, 2 }, { "OPEN", 1, -1 }, { "OPEN_IN", 1, -1 },
    { "OPEN_NEW", 1, -1 }, { "APPEND", 1, -1 }, { "CLOSE", 0, -1 }, { "DIR", 0, 1 }, { "CLS", 0, -1 }, { "REPORT", 0, 1 },
    { "WINDOW", 0, -1 }, { "AT", 0, -1 }, { "CURSOR", 0, -1 }, { "CSIZE", 0, -1 }, { "CHAR_USE", 0, -1 }, { "S_FONT", 0, -1 },
    { "INK", 0, -1 }, { "PAPER", 0, -1 }, { "STRIP", 0, -1 }, { "BORDER", 0, -1 }, { "LINE", 0, -1 }, { "CIRCLE", 0, -1 },
    { "BLOCK", 0, -1 }, { "OVER", 0, -1 }, { "UNDER", 0, -1 }, { "FLASH", 0, -1 }, { "SCROLL", 0, -1 }, { "RECOL", 0, -1 },
    { "SCALE", 0, -1 }, { "ARC", 0, -1 }, { "ELLIPSE", 0, -1 }, { "DELETE", 1, 1 }, { "COPY", 2, 2 }, { "COPY_N", 2, 2 },
    { "RENAME", 2, 2 }, { "TRUNCATE", 0, -1 }, { "SET_POSITION", 0, -1 }, { "SET_CHANNEL", 0, -1 }, { "RUN", 0, -1 },
    { "LOAD", 0, -1 }, { "LRUN", 0, -1 }, { "MERGE", 0, -1 }, { "MRUN", 0, -1 }, { "SAVE", 0, -1 }, { "NEW", 0, -1 },
    { "SEXEC", 0, -1 }, { "SBYTES", 0, -1 }, { "CALL", 0, -1 }, { "MOVE", 0, -1 }, { "RESPR", 0, -1 }, { "LOADMEM", 0, -1 },
    { "SAVEMEM", 0, -1 }, { "SYSVAR", 0, -1 }
};

/* The built-in that a name means. The generated program names it by a constant, so the last ones found are kept by
   where their names are. */
static BuiltInId find_builtin(const char* name)
{
    static struct { const char* name; BuiltInId id; } found[256];
    size_t place = ((uintptr_t)name >> 2) % 256;
    int id;
    if (found[place].name == name) return found[place].id;
    for (id = 0; id < BUILT_IN_COUNT && ci_compare(sb_builtins[id].name, name) != 0; id++) {}
    if (id == BUILT_IN_COUNT)
        id = toupper((unsigned char)name[0]) == 'E' && ci_compare(name, "ERR_") > 0 && ci_compare(name, "ERR_ZZ") < 0 && strlen(name) == 6
            ? BUILT_IN_ERROR_NAME
            : BUILT_IN_UNKNOWN;
    found[place].name = name;
    found[place].id = (BuiltInId)id;
    return (BuiltInId)id;
}

static void check_argument_count(BuiltInId id, int count)
{
    if (id < BUILT_IN_COUNT && (count < sb_builtins[id].fewest || (sb_builtins[id].most >= 0 && count > sb_builtins[id].most))) bad_parameter();
}

/* What the ROM's own functions give is a QL float. */
static Value function_result(double value)
{
    if (!is_finite(value)) overflow();
    return make_float(ql_round(value));
}

/* The ROM's functions take numbers from -limit up to, but not including, limit. Any other is an overflow. */
static double within(double limit, double number)
{
    if (!(number >= -limit && number < limit)) overflow();
    return number;
}

/* A result that is a whole number, which has an integer's type where it fits one. */
static Value whole_result(double value)
{
    return fabs(value) <= 2147483647.0 ? make_int((int)value) : make_float(ql_round(value));
}

/* INKEY$(#3) of a file is its next character. */
static Value read_key(BuiltInId id, const Value* args, int arg_count)
{
    int key;
    if (arg_count > 0 && args[0].type == TYPE_CHANNEL)
    {
        int channel = args[0].int_value;
        if (open_channel(channel_id(make_int(channel), 0))->kind == CHANNEL_FILE)
        {
            key = channel_eof(channel) ? 0 : read_byte(use_file(channel, USE_READ));
            return id == F_INKEY ? make_int(key) : invoke_builtin_function("CHR$", 1, make_int(key));
        }
        args++;
        arg_count--;
    }
    /* The last number is the time to wait. */
    key = runtime_read_key(arg_count > 0 ? as_int(args[arg_count - 1]) : 0);
    if (id == F_INKEY) return make_int(key < 0 ? 0 : key);
    return key < 0 ? make_string("") : invoke_builtin_function("CHR$", 1, make_int(key));
}

/* RND(n) is RND(0 TO n). */
static Value random_value(const Value* args, int arg_count)
{
    double first;
    double last;
    if (arg_count == 0) return make_float(ql_round((double)next_random() / 4294967296.0));
    first = arg_count == 1 ? 0.0 : round_to_integer(as_double(args[0]));
    last = round_to_integer(as_double(args[arg_count - 1]));
    if (!fits_integer(first) || !fits_integer(last)) overflow();
    if (first > last) bad_parameter();
    return make_int(random_between((int)first, (int)last));
}

Value invoke_builtin_function(const char* name, int arg_count, ...)
{
    Value args[4];
    va_list list;
    BuiltInId id = find_builtin(name);
    double number;
    int i;
    sb_runtime_init();
    if (id < S_PRINT || id == BUILT_IN_ERROR_NAME)
    {
        check_argument_count(id, arg_count);
        if (arg_count > 4) bad_parameter();
        va_start(list, arg_count);
        for (i = 0; i < arg_count; i++) args[i] = argument_value(va_arg(list, Value));
        va_end(list);
    }
    switch (id)
    {
        case F_ABS: return function_result(fabs(as_double(args[0])));
        case F_ACOS: return function_result(acos(as_double(args[0])));
        case F_ACOT: number = as_double(args[0]); return function_result(number == 0.0 ? M_PI / 2.0 : atan(1.0 / number));
        case F_ADATE: return whole_result(current_ql_seconds() + as_int(args[0]));
        case F_ASC:
        case F_CODE:
        {
            Text text = text_of(args[0]);
            return make_int(text.length > 0 ? (unsigned char)text.start[0] : 0);
        }
        case F_ASIN: return function_result(asin(as_double(args[0])));
        case F_ATAN: return function_result(atan(as_double(args[0])));
        case F_BEEPING: return make_float(clock_seconds() < sb_beep_end ? 1.0 : 0.0);
        case F_CHR:
        {
            char character = (char)(as_integer(args[0]) & 255);
            return copy_text(&character, 1);
        }
        case F_COS: return function_result(cos(within(65536.0, fabs(as_double(args[0])))));
        case F_COT: return function_result(-1.0 / tan(within(32768.0, -as_double(args[0]))));
        case F_DATE: return make_float(current_ql_seconds());
        case F_DATE_TEXT: return date_text(arg_count > 0 ? (double)as_int(args[0]) : current_ql_seconds());
        case F_DAY_TEXT: return day_text(arg_count > 0 ? (double)as_int(args[0]) : current_ql_seconds());
        case F_DEG: return function_result(ql_multiply(as_double(args[0]), ql_round(180.0 / M_PI)));
        case F_EOF: return make_float((double)channel_eof(channel_id(args[0], 0)));
        case F_ERLIN: return make_int(sb_last_error_line());
        case F_ERNUM: return make_int(sb_last_error_number());
        case F_EXP: return function_result(exp(within(512.0, as_double(args[0]))));
        case F_FILL: return fill_string(args[0], as_integer(args[1]));
        case F_FPOS:
            i = channel_id(args[0], 3);
            if (open_channel(i)->kind != CHANNEL_FILE) bad_parameter();
            return make_float((double)ftell(FNO(i)));
        case F_GETENV:
        {
            const char* text = getenv(as_string(args[0]));
            return make_string(text ? text : "");
        }
        case F_INKEY:
        case F_INKEY_TEXT: return read_key(id, args, arg_count);
        case F_INT:
            number = floor(as_double(args[0]));
            if (!(number >= -2147483648.0 && number <= 2147483647.0)) overflow();
            return make_float(number);
        case F_KEYROW: return make_int(0);
        case F_LEFT: return string_part(args[0], 0, as_int(args[1]));
        case F_LEN: return make_int(text_of(args[0]).length);
        case F_LN: return function_result(log(as_double(args[0])));
        case F_LOG:
        case F_LOG10: return function_result(log10(as_double(args[0])));
        case F_MID: i = as_int(args[1]); return string_part(args[0], i < 1 ? 0 : i - 1, arg_count > 2 ? as_int(args[2]) : INT_MAX);
        case F_PEEK: return peek_memory(as_int(args[0]), 1);
        case F_PEEK_W: return peek_memory(as_int(args[0]), 2);
        case F_PEEK_L: return peek_memory(as_int(args[0]), 4);
        case F_PI: return function_result(M_PI);
        case F_RAD: return function_result(ql_multiply(as_double(args[0]), ql_round(M_PI / 180.0)));
        case F_REPL:
            i = arg_count > 3 ? as_int(args[3]) : text_of(args[1]).length;
            return replace_string(args[0], args[1], as_int(args[2]), i < 0 ? 0 : i);
        case F_RIGHT:
            i = as_int(args[1]);
            return string_part(args[0], i < 0 ? text_of(args[0]).length : text_of(args[0]).length - i, i);
        case F_RND: return random_value(args, arg_count);
        case F_ROUND: return whole_result(rint(as_double(args[0])));
        case F_SGN: number = as_double(args[0]); return make_int((number > 0.0) - (number < 0.0));
        case F_SIN: return function_result(sin(within(65536.0, as_double(args[0]))));
        case F_SQRT: return function_result(sqrt(as_double(args[0])));
        case F_STR: { Text text = text_of(args[0]); return copy_text(text.start, text.length); }
        case F_TAN: return function_result(tan(within(32768.0, as_double(args[0]))));
        case F_TIME:
            number = fmod(floor(fmod(current_ql_seconds(), 86400.0)) + (arg_count > 0 ? (double)as_int(args[0]) : 0.0), 86400.0);
            return make_int((int)(number < 0.0 ? number + 86400.0 : number));
        case F_VAL: return make_float(number_of_text(args[0]));
        case BUILT_IN_ERROR_NAME: return make_int(ci_compare(sb_last_error_name(), name) == 0);
        default:
            raise_unsupported_builtin("function", name);
            return make_null();
    }
}

/* ---- Built-in statements ---- */

static void require_cport_success(int status, const char* name)
{
    char message[128];
    if (status == 0) return;
    snprintf(message, sizeof message, "%s failed in generated C backend.", name);
    runtime_not_supported(message);
}

static void share_channel(int id, int source)
{
    ChannelState state = *open_channel(source);
    FILE* file = FNO(source);
    chanid_t source_id = sb_channo[source].chanid;
    if (id == source) return;
    close_channel(id);
    FNO(id) = file;
    sb_channo[id].chanid = source_id;
    *channel_state(id) = state;
}

static void randomise_statement(const Value* args, int arg_count)
{
    double seed;
    if (arg_count == 0)
    {
        sb_random_is_set = 0;
        return;
    }
    seed = floor(as_double(args[0]));
    if (fabs(seed) > 2147483647.0) overflow();
    randomise((int)seed);
}

void execute_builtin_statement(const char* name, Value channel, int arg_count, ...)
{
    /* A statement that draws takes what is left out as 0. */
    int size = arg_count > 8 ? arg_count : 8;
    Value args[size];
    va_list list;
    BuiltInId id = find_builtin(name);
    int i;
    sb_runtime_init();
    check_argument_count(id, arg_count);
    va_start(list, arg_count);
    for (i = 0; i < size; i++) args[i] = i < arg_count ? argument_value(va_arg(list, Value)) : make_null();
    va_end(list);
    channel = argument_value(channel);
    if (channel.type != TYPE_NULL && id != S_OPEN && id != S_OPEN_IN && id != S_OPEN_NEW && id != S_APPEND && id != S_CLOSE && id != S_SET_CHANNEL)
        open_channel(channel_id(channel, 1));

#define NUMBER(index) as_int(args[index])
#define REAL(index) as_double(args[index])
#define WINDOW window_of(channel_id(channel, 1))
    switch (id)
    {
        case S_PRINT: print_items(channel, args, arg_count); return;
        /* The prompts behind INPUT's last variable. */
        case S_INPUT: if (shows_prompts(channel)) print_items(channel, args, arg_count); return;
        case S_REFERENCE:
        case S_FLUSH: return;
        case S_RANDOMISE: randomise_statement(args, arg_count); return;
        case S_MODE: SB_Mode(arg_count == 0 ? 4 : NUMBER(0)); return;
        case S_PAUSE:
        {
            double frames = arg_count == 0 ? -1.0 : round_to_integer(REAL(0));
            runtime_pause(frames < 0.0 ? -1 : frames > 32767.0 ? 32767 : (int)frames);
            return;
        }
        case S_BEEP: beep(args, arg_count); return;
        case S_POKE: poke_memory(NUMBER(0), NUMBER(1), 1); return;
        case S_POKE_W: poke_memory(NUMBER(0), NUMBER(1), 2); return;
        case S_POKE_L: poke_memory(NUMBER(0), NUMBER(1), 4); return;
        case S_OPEN: open_file(channel_id(channel, 3), path_of(args[0]), MODE_UPDATE); return;
        case S_OPEN_IN: open_file(channel_id(channel, 3), path_of(args[0]), MODE_READ); return;
        case S_OPEN_NEW: open_file(channel_id(channel, 3), path_of(args[0]), MODE_NEW); return;
        case S_APPEND: open_file(channel_id(channel, 3), path_of(args[0]), MODE_APPEND); return;
        case S_CLOSE: close_channel(channel_id(channel, 3)); return;
        case S_DIR:
            i = channel_id(channel, 1);
            SB_Dir(open_channel(i)->kind == CHANNEL_FILE ? use_file(i, USE_WRITE) : console_writer(i), arg_count > 0 ? path_of(args[0]) : (char*)"*");
            return;
        case S_CLS:
            SB_Cls(WINDOW, NUMBER(0));
            channel_state(channel_id(channel, 1))->column = 0;
            return;
        case S_REPORT:
        {
            char report[320];
            if (arg_count == 0)
            {
                if (sb_error_number == 0) return;
                snprintf(report, sizeof report, sb_error_line > 0 ? "%s (%d) at line %d" : "%s (%d)", sb_error_description, sb_error_number, sb_error_line);
                args[0] = make_string(report);
            }
            print_items(channel, args, 1);
            return;
        }
        case S_WINDOW:
            require_cport_success(_SB_Window(WINDOW, (short)NUMBER(0), (short)NUMBER(1), (short)NUMBER(2), (short)NUMBER(3)), name);
            channel_state(channel_id(channel, 1))->column = 0;
            return;
        case S_AT:
            require_cport_success(_SB_At(WINDOW, (short)NUMBER(0), (short)NUMBER(1)), name);
            channel_state(channel_id(channel, 1))->column = NUMBER(1) < 0 ? 0 : NUMBER(1);
            return;
        case S_CURSOR:
            if (arg_count >= 4) require_cport_success(SB_Cursor_gf(WINDOW, REAL(0), REAL(1), REAL(2), REAL(3)), name);
            else require_cport_success(SB_Cursor(WINDOW, NUMBER(0), NUMBER(1)), name);
            return;
        case S_CSIZE: require_cport_success(SB_Csize(WINDOW, NUMBER(0), NUMBER(1)), name); return;
        case S_CHAR_USE:
        case S_S_FONT: require_cport_success(SB_Set_Font(WINDOW, (char*)as_string(args[0]), (char*)as_string(args[1])), name); return;
        case S_INK: require_cport_success(_SB_Ink(WINDOW, (colour_t)NUMBER(0)), name); return;
        case S_PAPER: require_cport_success(_SB_Paper(WINDOW, (colour_t)NUMBER(0)), name); return;
        case S_STRIP: SB_Strip(WINDOW, NUMBER(0)); return;
        case S_BORDER: require_cport_success(_SB_Border(WINDOW, (short)(arg_count > 0 ? NUMBER(0) : 1), (colour_t)NUMBER(1)), name); return;
        case S_LINE: SB_Line(WINDOW, NUMBER(0), NUMBER(1), NUMBER(2), NUMBER(3)); return;
        case S_CIRCLE: SB_Circle(WINDOW, NUMBER(0), NUMBER(1), NUMBER(2)); return;
        case S_BLOCK:
            require_cport_success(_SB_Block(WINDOW, (short)NUMBER(0), (short)NUMBER(1), (short)NUMBER(2), (short)NUMBER(3), (colour_t)NUMBER(4)), name);
            return;
        case S_OVER: SB_Over(WINDOW, NUMBER(0)); return;
        case S_UNDER: SB_Under(WINDOW, NUMBER(0)); return;
        case S_FLASH: SB_Flash(WINDOW, NUMBER(0)); return;
        case S_SCROLL: require_cport_success(SB_Scroll(WINDOW, NUMBER(0), NUMBER(1)), name); return;
        case S_RECOL:
            require_cport_success(SB_Recol(WINDOW, NUMBER(0), NUMBER(1), NUMBER(2), NUMBER(3), NUMBER(4), NUMBER(5), NUMBER(6), NUMBER(7)), name);
            return;
        case S_SCALE: require_cport_success(SB_Scale_f(WINDOW, REAL(0), REAL(1), REAL(2)), name); return;
        case S_ARC: require_cport_success(SB_Arc_f(WINDOW, REAL(0), REAL(1), REAL(2), REAL(3), REAL(4)), name); return;
        case S_ELLIPSE:
            require_cport_success(SB_Elipse_f(WINDOW, REAL(0), REAL(1), REAL(2), arg_count > 3 ? REAL(3) : 1.0, REAL(4)), name);
            return;
        case S_DELETE: delete_file(path_of(args[0])); return;
        case S_COPY:
        case S_COPY_N: copy_file(path_of(args[0]), path_of(args[1])); return;
        case S_RENAME: rename_file(path_of(args[0]), path_of(args[1])); return;
        case S_TRUNCATE: require_cport_success(SB_Truncate(use_file(channel_id(channel, 3), USE_WRITE)), name); return;
        case S_SET_POSITION: set_file_position(channel_id(channel, 3), REAL(0)); return;
        case S_SET_CHANNEL:
            i = channel_id(channel, 1);
            share_channel(i, arg_count > 0 ? channel_id(args[0], 1) : i);
            return;
        case S_RUN:
        case S_LOAD:
        case S_LRUN:
        case S_MERGE:
        case S_MRUN:
        case S_SAVE:
        case S_NEW: runtime_not_supported("Program-management built-ins are not meaningful in generated C programs."); return;
        case S_SEXEC:
        case S_SBYTES:
        case S_CALL:
        case S_MOVE:
        case S_RESPR:
        case S_LOADMEM:
        case S_SAVEMEM:
        case S_SYSVAR:
            runtime_not_supported("Built-in statement depends on host-specific behavior that is not supported by the generated C backend.");
            return;
        default:
            raise_unsupported_builtin("statement", name);
    }
#undef NUMBER
#undef REAL
#undef WINDOW
}
