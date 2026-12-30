#ifndef SBRUNTIME_C_H
#define SBRUNTIME_C_H

#include <ctype.h>
#include <setjmp.h>
#include <stdarg.h>
#include <time.h>
#include "cport.h"

typedef struct Array Array;
typedef struct Cell Cell;
typedef struct NameEntry NameEntry;
typedef struct ParamBinding ParamBinding;
typedef struct DynamicBinding DynamicBinding;
typedef struct ForState ForState;
/* A range is a pair of subscripts, 2 TO 4, and a channel is the #3 of INKEY$(#3). */
typedef enum ValueType { TYPE_NULL, TYPE_INT, TYPE_FLOAT, TYPE_STRING, TYPE_ARRAY, TYPE_RANGE, TYPE_CHANNEL, TYPE_PLACE } ValueType;
/* A string has a length, for any character can be in it, and need not end with a zero. A value doesn't own its
   string or its array: they are a constant's, a variable's, or freed with the statement that made them. */
typedef struct Value { ValueType type; int int_value; double float_value; const char* string_value; Array* array_value; int length; } Value;
/* A variable or an element of an array, with the type that it converts what it is given to. TYPE_NULL is for a
   parameter that takes any value. DIM gives a string the most characters it can hold. */
struct Cell { Value value; int has_max_length; int max_length; ValueType type; int room; char* text; ForState* loop; };
/* As on the QL, a variable has the state of the last FOR loop that it was in, which the END FOR of any other loop on it
   finds there: the loop, the length of its list and the next item in it, and the last range that it came to. */
struct ForState { int id; int is_parameter; int item_count; int item; int has_range; double start; double end; double step; };
/* A FOR loop: its variable, the item of its list to work out, and which of its NEXTs has ended the pass, or 0 for the
   loop's end. */
typedef struct ForLoop { Cell* variable; int id; int is_parameter; int is_integer; int item; int ended_by; } ForLoop;
/* Where the GO SUBs that have not ended return to. */
typedef struct GosubStack { int* returns; int count; int size; } GosubStack;
struct ParamBinding { int is_ref; int invalid_ref; const char* invalid_ref_message; Cell* ref_cell; Value value; };
struct DynamicBinding { const char* name; Cell* cell; NameEntry* entry; DynamicBinding* hidden; };
typedef Value DataValue;
typedef struct RestorePoint { int line; int slot; } RestorePoint;

#ifndef M_PI
#define M_PI 3.14159265358979323846
#endif

extern DataValue sb_data[];
extern int sb_data_count;
extern RestorePoint sb_restore_points[];
extern int sb_restore_point_count;
extern int sb_data_pointer;
extern const int sb_lines[];
extern const int sb_line_count;
/* The line that a WHEN ERRor clause's RETRY, CONTINUE or GO TO names, or a routine's GO TO or GO SUB to a
   line of the main program, or 0. */
extern int sb_resume_line;
/* The statement that the last error was in. */
extern int sb_error_statement;
/* In the generated program: works out a DATA item that is not a constant. */
Value evaluate_data(int slot);

void sb_runtime_init(void);
void sb_check_stack(void);
void sb_push_error_frame(jmp_buf* target, int is_main);
void sb_pop_error_frame(void);
void sb_begin_range(jmp_buf* target);
void* sb_new_frame(size_t size);
void sb_set_when_error(int level, int clause, void* frame);
int sb_error_is_in(void* frame);
int sb_clause_was_left(void* frame);
int sb_handle_error(int (*run_clause)(int clause, void* frame), int statement, int line, void* frame);
int sb_find_line(int line);
void sb_jump_to_main(int line);
void sb_fail_bad_line(void);
void sb_push_gosub(GosubStack* stack, int return_id);
int sb_pop_gosub(GosubStack* stack);
void sb_free_gosub(GosubStack* stack);
void* sb_dynamic_frame(void);
void sb_restore_dynamic_frame(void* frame);
void sb_raise_error(int number, const char* name, const char* description);
void sb_fail_last_error(void);
int sb_last_error_number(void);
int sb_last_error_line(void);
const char* sb_last_error_name(void);
const char* sb_last_error_description(void);
/* The strings and arrays that statements make. Freeing them takes a mark back to where it was made. */
int sb_text_mark(void);
void sb_free_texts(int mark);
Value keep_value(Value value);
Value keep_result(int mark, Value value);
Value result_value(ValueType type, Value value);
Cell make_cell(Value value);
Cell make_typed_cell(ValueType type, Value value);
void clear_cell(Cell* cell);
void store_value(Cell* cell, Value value);
Value make_null(void);
Value make_int(int value);
Value make_float(double value);
Value make_string(const char* value);
Value make_text(const char* text, int length);
Value make_array(ValueType element_type);
Value make_channel(Value value);
Value make_place(Cell* cell);
void runtime_not_supported(const char* message);
Value unsupported_dynamic_read(const char* name);
Value unsupported_dynamic_write(const char* name);
Value invalid_reference_actual_value(const char* message);
ParamBinding make_value_arg(Value value);
ParamBinding make_ref_arg(Cell* cell);
ParamBinding make_invalid_ref_arg(const char* message);
Cell* bind_parameter(const ParamBinding* binding, Cell* local_cell);
void push_dynamic_frame(DynamicBinding* bindings, int binding_count);
void pop_dynamic_frame(void);
void register_global(const char* name, Cell* cell);
Cell* lookup_dynamic_cell(const char* name);
Cell* visible_cell(const char* name, Cell* otherwise);
int as_int(Value value);
int as_integer(Value value);
double as_double(Value value);
const char* as_string(Value value);
Value coerce_assignment_value(ValueType target_type, Value value);
int is_true(Value value);
Value negate_value(Value value);
Value logical_not_value(Value value);
Value logical_and_value(Value left, Value right);
Value logical_or_value(Value left, Value right);
Value logical_xor_value(Value left, Value right);
Value bitwise_not_value(Value value);
Value concat_value(Value left, Value right);
Value add_value(Value left, Value right);
Value subtract_value(Value left, Value right);
Value multiply_value(Value left, Value right);
Value divide_value(Value left, Value right);
Value power_value(Value left, Value right);
Value integer_divide_value(Value left, Value right);
Value modulo_value(Value left, Value right);
Value bitwise_and_value(Value left, Value right);
Value bitwise_or_value(Value left, Value right);
Value bitwise_xor_value(Value left, Value right);
Value compare_equal(Value left, Value right);
Value compare_almost_equal(Value left, Value right);
Value compare_not_equal(Value left, Value right);
Value compare_less_than(Value left, Value right);
Value compare_less_than_or_equal(Value left, Value right);
Value compare_greater_than(Value left, Value right);
Value compare_greater_than_or_equal(Value left, Value right);
Value instr_value(Value left, Value right);
Value slice_range_value(Value left, Value right);
Value unsupported_unary(const char* name, Value value);
Value unsupported_binary(const char* name, Value left, Value right);
Cell* get_array_cell(Cell* array_cell, int count, ...);
Value get_array_value(Cell* array_cell, int count, ...);
Value get_array_place(Cell* array_cell, int count, ...);
Value get_character_place(Cell* source, Value index);
void set_array_value(Cell* array_cell, Value value, int count, ...);
void register_array_dimensions(Cell* array_cell, ValueType element_type, int count, ...);
void dimension_array(Cell* array_cell, ValueType element_type, int count, ...);
void dimension_string(Cell* cell, Value length);
void store_string(Cell* cell, Value value);
ForLoop new_for_loop(Cell* variable, int is_integer, int id, int item_count, int is_parameter);
int next_in_for_range(ForLoop* loop);
void take_for_value(ForLoop* loop, Value value);
void start_for_range(ForLoop* loop, Value start);
void end_for_range(ForLoop* loop, Value end);
int step_for_range(ForLoop* loop, Value step);
int take_for_next(ForLoop* loop);
Value get_dimension(Cell* cell, int one_based_dimension);
Value get_slice(Value text, Value range);
Value get_string_char_value(Cell* source, int one_based_index);
void set_string_char_value(Cell* target, int one_based_index, Value replacement);
void set_string_slice(Cell* target, Value start, Value finish, Value replacement);
Value invoke_builtin_function(const char* name, int arg_count, ...);
void execute_builtin_statement(const char* name, Value channel, int arg_count, ...);
void execute_input(Value channel, int has_variables, int prompt_count, ...);
ValueType input_type(const Cell* cell);
Value read_input_value(ValueType target_type);
int start_file_transfer(Value channel, Value position);
void return_file_position(int id, Value position);
Value get_from_file(int id, ValueType type);
Value get_byte_from_file(int id, ValueType type);
void get_character_from_file(int id, Cell* target, Value index, int is_byte);
void put_to_file(Value channel, Value position, int count, ...);
void put_bytes_to_file(Value channel, Value position, int count, ...);
Value read_data_value(ValueType target_type);
void restore_to_line(int line);

#endif
