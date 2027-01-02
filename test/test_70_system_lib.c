/*
    This file is part of the PascalScript Pascal interpreter.
    SPDX-FileCopyrightText: 2026 Christophe "CHiPs" Petit <chips44@gmail.com>
    SPDX-License-Identifier: LGPL-3.0-or-later
*/

#include <math.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

#include "ps_ast.h"
#include "ps_execute_system.h"
#include "ps_frame_stack.h"
#include "ps_functions.h"
#include "ps_procedures.h"
#include "ps_string.h"
#include "ps_string_heap.h"
#include "ps_symbol.h"
#include "ps_system.h"
#include "ps_type_definition.h"

static ps_ast_block *system_block = NULL;
static ps_string_heap *string_heap = NULL;
static ps_interpreter *interpreter = NULL;
static int failures = 0;
static int successes = 0;
static bool show_successes = false;

#define CHECK(expression)                                                                                              \
    do                                                                                                                 \
    {                                                                                                                  \
        if ((expression))                                                                                              \
        {                                                                                                              \
            if (show_successes)                                                                                        \
                fprintf(stderr, "    OK! %s:%d: %s\n", __FILE__, __LINE__, #expression);                               \
            successes++;                                                                                               \
        }                                                                                                              \
        else                                                                                                           \
        {                                                                                                              \
            fprintf(stderr, "FAILED! %s:%d: %s\n", __FILE__, __LINE__, #expression);                                   \
            failures++;                                                                                                \
        }                                                                                                              \
    } while (0)

#define CHECK_REAL(expression, expected) CHECK(fabs((double)(expression) - (double)(expected)) < 0.0001)

static ps_value integer_value(ps_integer value) { return (ps_value){.type = &ps_system_integer, .data.i = value}; }

static ps_value unsigned_value(ps_unsigned value) { return (ps_value){.type = &ps_system_unsigned, .data.u = value}; }

static ps_value real_value(ps_real value) { return (ps_value){.type = &ps_system_real, .data.r = value}; }

static ps_value boolean_value(ps_boolean value) { return (ps_value){.type = &ps_system_boolean, .data.b = value}; }

static ps_value char_value(ps_char value) { return (ps_value){.type = &ps_system_char, .data.c = value}; }

static bool string_equals(const ps_string *string, const char *expected)
{
    // strnlen() is not standard, so simulate it
    const char *terminator = memchr(expected, '\0', PS_STRING_MAX_LEN + 1);
    size_t expected_length = terminator == NULL ? PS_STRING_MAX_LEN + 1 : (size_t)(terminator - expected);
    return string != NULL && string->len == expected_length && memcmp(string->str, expected, expected_length) == 0;
}

static void test_ps_functions_init(void)
{
    ps_ast_block *block = ps_ast_create_block(0, 0, NULL, PS_AST_PROGRAM, "FUNCTIONS", ps_symbol_table_alloc(64, 4));
    CHECK(block != NULL);
    if (block == NULL)
        return;
    CHECK(ps_functions_init(block));
    CHECK(ps_symbol_table_find(block->symbols, "ABS") == &ps_system_function_abs);
    CHECK(ps_symbol_table_find(block->symbols, "CONCAT") == &ps_system_function_concat);
    CHECK(ps_symbol_table_find(block->symbols, "COPY") == &ps_system_function_copy);
    CHECK(ps_symbol_table_find(block->symbols, "GETTICKCOUNT") == &ps_system_function_get_tick_count);
    ps_ast_free_block(block);
}

static void test_ps_randseed_variable(void)
{
    CHECK(ps_symbol_table_find(system_block->symbols, "RANDSEED") == &ps_system_variable_unsigned_randseed);
    CHECK(ps_system_variable_unsigned_randseed.value->type == &ps_system_unsigned);
    CHECK(ps_system_variable_unsigned_randseed.value->data.h == 2);
    const ps_frame *frame = ps_frame_stack_find_frame_for_block(interpreter->stack, system_block);
    CHECK(frame != NULL);
    if (frame != NULL)
        CHECK(frame->data[2].u == 0);
}

static void test_ps_interpreter_set_randseed_by_reference(void)
{
    ps_symbol_table *symbols = ps_symbol_table_alloc(8, 4);
    CHECK(symbols != NULL);
    if (symbols == NULL)
        return;

    ps_ast_block *parameter_block = ps_ast_create_block(0, 0, system_block, PS_AST_PROCEDURE, "SETSEED", symbols);
    CHECK(parameter_block != NULL);
    if (parameter_block == NULL)
    {
        ps_symbol_table_free(symbols);
        return;
    }

    ps_value parameter_slot = {.type = &ps_system_unsigned, .data.h = 0};
    ps_symbol *parameter = ps_symbol_alloc(PS_SYMBOL_KIND_VARIABLE, "SEED", &parameter_slot);
    CHECK(parameter != NULL);
    if (parameter == NULL)
        goto cleanup;

    if (ps_symbol_table_add(parameter_block->symbols, parameter) != PS_ERROR_NONE)
    {
        CHECK(false);
        ps_symbol_free(parameter);
        goto cleanup;
    }
    parameter_block->n_vars = 1;

    ps_ast_variable *parameter_variable =
            ps_ast_create_variable_simple(1, 1, parameter_block, PS_AST_LVALUE, parameter);
    ps_ast_variable *randseed_variable =
            ps_ast_create_variable_simple(1, 1, system_block, PS_AST_LVALUE, &ps_system_variable_unsigned_randseed);
    CHECK(parameter_variable != NULL && randseed_variable != NULL);
    if (parameter_variable == NULL || randseed_variable == NULL)
    {
        ps_ast_free_node((ps_ast_node *)parameter_variable);
        ps_ast_free_node((ps_ast_node *)randseed_variable);
        goto cleanup;
    }

    bool entered = ps_interpreter_enter_frame(interpreter, parameter_block);
    CHECK(entered);
    if (!entered)
    {
        ps_ast_free_node((ps_ast_node *)parameter_variable);
        ps_ast_free_node((ps_ast_node *)randseed_variable);
        goto cleanup;
    }

    bool bound = ps_interpreter_bind_variable_reference(interpreter, parameter_variable, randseed_variable);
    CHECK(bound);
    if (!bound)
    {
        ps_interpreter_exit_frame(interpreter);
        ps_ast_free_node((ps_ast_node *)parameter_variable);
        ps_ast_free_node((ps_ast_node *)randseed_variable);
        goto cleanup;
    }

    CHECK(ps_interpreter_set_random_seed(interpreter, 42));
    int expected = rand(); // NOSONAR
    ps_value seed = unsigned_value(42);
    CHECK(ps_interpreter_set_variable_value(interpreter, parameter_variable, &seed));
    CHECK(rand() == expected); // NOSONAR

    const ps_frame *system_frame = ps_frame_stack_find_frame_for_block(interpreter->stack, system_block);
    CHECK(system_frame != NULL);
    if (system_frame != NULL)
        CHECK(system_frame->data[ps_system_variable_unsigned_randseed.value->data.h].u == 42);

    CHECK(ps_interpreter_exit_frame(interpreter));
    ps_ast_free_node((ps_ast_node *)parameter_variable);
    ps_ast_free_node((ps_ast_node *)randseed_variable);

cleanup:
    ps_ast_free_block(parameter_block);
}

#if PS_BITNESS == 64
static void test_ps_interpreter_wide_random_seed_truncation(void)
{
    ps_unsigned wide_seed = UINT64_C(4294967297);
    CHECK(ps_interpreter_set_random_seed(interpreter, 1));
    int seed_one_first = rand(); // NOSONAR

    CHECK(ps_interpreter_set_random_seed(interpreter, wide_seed));
    int wide_seed_first = rand(); // NOSONAR
    CHECK(wide_seed_first == seed_one_first);

    CHECK(ps_interpreter_set_random_seed(interpreter, wide_seed));
    CHECK(rand() == wide_seed_first); // NOSONAR

    ps_value seed_value = unsigned_value(wide_seed);
    CHECK(ps_procedure_randomize(interpreter, &seed_value));
    CHECK(rand() == wide_seed_first); // NOSONAR

    const ps_frame *frame = ps_frame_stack_find_frame_for_block(interpreter->stack, system_block);
    CHECK(frame != NULL);
    if (frame != NULL)
        CHECK(frame->data[ps_system_variable_unsigned_randseed.value->data.h].u == wide_seed);
}
#endif

static void test_ps_procedures_init(void)
{
    ps_ast_block *block = ps_ast_create_block(0, 0, NULL, PS_AST_PROGRAM, "PROCEDURES", ps_symbol_table_alloc(32, 4));
    CHECK(block != NULL);
    if (block == NULL)
        return;
    CHECK(ps_procedures_init(block));
    CHECK(ps_symbol_table_find(block->symbols, "DELETE") == &ps_system_procedure_delete);
    CHECK(ps_symbol_table_find(block->symbols, "INSERT") == &ps_system_procedure_insert);
    CHECK(ps_symbol_table_find(block->symbols, "WRITELN") == &ps_system_procedure_writeln);
    ps_ast_free_block(block);
}

static void test_ps_function_exec_1arg(void)
{
    ps_value input = integer_value(-12);
    ps_value result = {0};
    CHECK(ps_function_exec_1arg(interpreter, &ps_system_function_abs, &input, &result) == PS_ERROR_NONE);
    CHECK(result.type == &ps_system_integer && result.data.i == 12);
    CHECK(ps_function_exec_1arg(interpreter, &ps_system_function_random, NULL, &result) == PS_ERROR_NONE);
    CHECK(result.type == &ps_system_real && result.data.r >= 0.0 && result.data.r < 1.0);
}

static void test_ps_function_exec_1arg_s(void)
{
    ps_value result = {0};
    CHECK(ps_function_exec_1arg_s(interpreter, &ps_system_function_low, &ps_system_integer, &result) == PS_ERROR_NONE);
    CHECK(result.type == &ps_system_integer && result.data.i == PS_INTEGER_MIN);
}

static void test_ps_function_exec_2args(void)
{
    ps_value base = real_value(2.0);
    ps_value exponent = real_value(3.0);
    ps_value result = {0};
    CHECK(ps_function_exec_2args(interpreter, &ps_system_function_power, &base, &exponent, &result) == PS_ERROR_NONE);
    CHECK(result.type == &ps_system_real && result.data.r == 8.0);
}

static void test_ps_function_abs(void)
{
    ps_value value = integer_value(-12);
    ps_value result = {0};
    CHECK(ps_function_abs(interpreter, &value, &result) == PS_ERROR_NONE);
    CHECK(result.type == &ps_system_integer && result.data.i == 12);
    value = unsigned_value(7);
    CHECK(ps_function_abs(interpreter, &value, &result) == PS_ERROR_NONE);
    CHECK(result.type == &ps_system_unsigned && result.data.u == 7);
    value = real_value(-2.5);
    CHECK(ps_function_abs(interpreter, &value, &result) == PS_ERROR_NONE);
    CHECK(result.type == &ps_system_real && result.data.r == 2.5);
}

static void test_ps_function_arctan(void)
{
    ps_value value = real_value(1.0);
    ps_value result = {0};
    CHECK(ps_function_arctan(interpreter, &value, &result) == PS_ERROR_NONE);
    CHECK(result.type == &ps_system_real);
    CHECK_REAL(result.data.r, atan(1.0));
}

static void test_ps_function_cos(void)
{
    ps_value value = real_value(0.0);
    ps_value result = {0};
    CHECK(ps_function_cos(interpreter, &value, &result) == PS_ERROR_NONE);
    CHECK(result.type == &ps_system_real && result.data.r == 1.0);
}

static void test_ps_function_even(void)
{
    ps_value value = integer_value(-4);
    ps_value result = {0};
    CHECK(ps_function_even(interpreter, &value, &result) == PS_ERROR_NONE);
    CHECK(result.type == &ps_system_boolean && result.data.b);
    value = integer_value(3);
    CHECK(ps_function_even(interpreter, &value, &result) == PS_ERROR_NONE);
    CHECK(!result.data.b);
}

static void test_ps_function_exp(void)
{
    ps_value value = real_value(0.0);
    ps_value result = {0};
    CHECK(ps_function_exp(interpreter, &value, &result) == PS_ERROR_NONE);
    CHECK(result.type == &ps_system_real && result.data.r == 1.0);
    value = real_value(-1.0);
    CHECK(ps_function_exp(interpreter, &value, &result) == PS_ERROR_NONE);
    CHECK_REAL(result.data.r, exp(-1.0));
}

static void test_ps_function_frac(void)
{
    ps_value value = real_value(-3.25);
    ps_value result = {0};
    CHECK(ps_function_frac(interpreter, &value, &result) == PS_ERROR_NONE);
    CHECK(result.type == &ps_system_real && result.data.r == -0.25);
    value = real_value(4.0);
    CHECK(ps_function_frac(interpreter, &value, &result) == PS_ERROR_NONE);
    CHECK(result.data.r == 0.0);
}

static void test_ps_function_int(void)
{
    ps_value value = real_value(-3.75);
    ps_value result = {0};
    CHECK(ps_function_int(interpreter, &value, &result) == PS_ERROR_NONE);
    CHECK(result.type == &ps_system_real && result.data.r == -3.0);
}

static void test_ps_function_ln(void)
{
    ps_value value = real_value(1.0);
    ps_value result = {0};
    CHECK(ps_function_ln(interpreter, &value, &result) == PS_ERROR_NONE);
    CHECK(result.type == &ps_system_real && result.data.r == 0.0);
    value = real_value(0.0);
    CHECK(ps_function_ln(interpreter, &value, &result) == PS_ERROR_OUT_OF_RANGE);
}

static void test_ps_function_log10(void)
{
    ps_value value = real_value(100.0);
    ps_value result = {0};
    CHECK(ps_function_log10(interpreter, &value, &result) == PS_ERROR_NONE);
    CHECK_REAL(result.data.r, 2.0);
    value = real_value(-1.0);
    CHECK(ps_function_log10(interpreter, &value, &result) == PS_ERROR_OUT_OF_RANGE);
}

static void test_ps_function_log2(void)
{
    ps_value value = real_value(8.0);
    ps_value result = {0};
    CHECK(ps_function_log2(interpreter, &value, &result) == PS_ERROR_NONE);
    CHECK_REAL(result.data.r, 3.0);
    value = real_value(0.0);
    CHECK(ps_function_log2(interpreter, &value, &result) == PS_ERROR_OUT_OF_RANGE);
}

static void test_ps_function_logn(void)
{
    ps_value base = real_value(2.0);
    ps_value value = real_value(8.0);
    ps_value result = {0};
    CHECK(ps_function_logn(interpreter, &base, &value, &result) == PS_ERROR_NONE);
    CHECK_REAL(result.data.r, 3.0);
    base = real_value(1.0);
    CHECK(ps_function_logn(interpreter, &base, &value, &result) == PS_ERROR_OUT_OF_RANGE);
}

static void test_ps_function_odd(void)
{
    ps_value value = integer_value(-3);
    ps_value result = {0};
    CHECK(ps_function_odd(interpreter, &value, &result) == PS_ERROR_NONE);
    CHECK(result.type == &ps_system_boolean && result.data.b);
    value = integer_value(4);
    CHECK(ps_function_odd(interpreter, &value, &result) == PS_ERROR_NONE);
    CHECK(!result.data.b);
}

static void test_ps_function_random(void)
{
    ps_value limit = integer_value(5);
    ps_value result = {0};
    ps_value seed = integer_value(1);
    CHECK(ps_procedure_randomize(interpreter, &seed));
    CHECK(ps_function_random(interpreter, &limit, &result) == PS_ERROR_NONE);
    CHECK(result.type == &ps_system_integer && result.data.i >= 0 && result.data.i < 5);
    limit = integer_value(1);
    CHECK(ps_function_random(interpreter, &limit, &result) == PS_ERROR_NONE);
    CHECK(result.data.i == 0);
    limit = unsigned_value(3);
    CHECK(ps_function_random(interpreter, &limit, &result) == PS_ERROR_NONE);
    CHECK(result.type == &ps_system_unsigned && result.data.u < 3);
    CHECK(ps_function_random(interpreter, NULL, &result) == PS_ERROR_NONE);
    CHECK(result.type == &ps_system_real && result.data.r >= 0.0 && result.data.r < 1.0);

    const ps_frame *frame = ps_frame_stack_find_frame_for_block(interpreter->stack, system_block);
    CHECK(frame != NULL);
    if (frame != NULL)
    {
        ps_interpreter_set_random_seed(interpreter, 42);
        ps_value integer_limit = integer_value(100);
        CHECK(ps_function_random(interpreter, &integer_limit, &result) == PS_ERROR_NONE);
        ps_integer first = result.data.i;
        ps_interpreter_set_random_seed(interpreter, 42);
        CHECK(ps_function_random(interpreter, &integer_limit, &result) == PS_ERROR_NONE);
        CHECK(result.data.i == first);
    }
}

static void test_ps_function_round(void)
{
    ps_value value = real_value(2.5);
    ps_value result = {0};
    CHECK(ps_function_round(interpreter, &value, &result) == PS_ERROR_NONE);
    CHECK(result.type == &ps_system_integer && result.data.i == 3);
    value = real_value(-2.5);
    CHECK(ps_function_round(interpreter, &value, &result) == PS_ERROR_NONE);
    CHECK(result.data.i == -3);
}

static void test_ps_function_sin(void)
{
    ps_value value = real_value(0.0);
    ps_value result = {0};
    CHECK(ps_function_sin(interpreter, &value, &result) == PS_ERROR_NONE);
    CHECK(result.type == &ps_system_real && result.data.r == 0.0);
}

static void test_ps_function_sqr(void)
{
    ps_value value = real_value(-3.0);
    ps_value result = {0};
    CHECK(ps_function_sqr(interpreter, &value, &result) == PS_ERROR_NONE);
    CHECK(result.type == &ps_system_real && result.data.r == 9.0);
}

static void test_ps_function_sqrt(void)
{
    ps_value value = real_value(9.0);
    ps_value result = {0};
    CHECK(ps_function_sqrt(interpreter, &value, &result) == PS_ERROR_NONE);
    CHECK(result.type == &ps_system_real && result.data.r == 3.0);
    value = real_value(-1.0);
    CHECK(ps_function_sqrt(interpreter, &value, &result) == PS_ERROR_OUT_OF_RANGE);
}

static void test_ps_function_tan(void)
{
    ps_value value = real_value((ps_real)(PS_REAL_PI / 4.0));
    ps_value result = {0};
    CHECK(ps_function_tan(interpreter, &value, &result) == PS_ERROR_NONE);
    CHECK_REAL(result.data.r, 1.0);
}

static void test_ps_function_trunc(void)
{
    ps_value value = real_value(-3.75);
    ps_value result = {0};
    CHECK(ps_function_trunc(interpreter, &value, &result) == PS_ERROR_NONE);
    CHECK(result.type == &ps_system_integer && result.data.i == -3);
}

static void test_ps_function_power(void)
{
    ps_value base = real_value(2.0);
    ps_value exponent = real_value(3.0);
    ps_value result = {0};
    CHECK(ps_function_power(interpreter, &base, &exponent, &result) == PS_ERROR_NONE);
    CHECK(result.type == &ps_system_real && result.data.r == 8.0);
    exponent = real_value(0.0);
    CHECK(ps_function_power(interpreter, &base, &exponent, &result) == PS_ERROR_NONE);
    CHECK(result.data.r == 1.0);
}

static void test_ps_function_chr(void)
{
    ps_value value = integer_value(65);
    ps_value result = {0};
    CHECK(ps_function_chr(interpreter, &value, &result) == PS_ERROR_NONE);
    CHECK(result.type == &ps_system_char && result.data.c == 'A');
    value = integer_value(256);
    CHECK(ps_function_chr(interpreter, &value, &result) == PS_ERROR_OUT_OF_RANGE);
}

static void test_ps_function_high(void)
{
    ps_value result = {0};
    CHECK(ps_function_high(interpreter, &ps_system_integer, &result) == PS_ERROR_NONE);
    CHECK(result.type == &ps_system_integer && result.data.i == PS_INTEGER_MAX);
    CHECK(ps_function_high(interpreter, &ps_system_unsigned, &result) == PS_ERROR_NONE);
    CHECK(result.type == &ps_system_unsigned && result.data.u == PS_UNSIGNED_MAX);
    CHECK(ps_function_high(interpreter, &ps_system_char, &result) == PS_ERROR_NONE);
    CHECK(result.type == &ps_system_char && result.data.c == PS_CHAR_MAX);
}

static void test_ps_function_low(void)
{
    ps_value result = {0};
    CHECK(ps_function_low(interpreter, &ps_system_integer, &result) == PS_ERROR_NONE);
    CHECK(result.type == &ps_system_integer && result.data.i == PS_INTEGER_MIN);
    CHECK(ps_function_low(interpreter, &ps_system_unsigned, &result) == PS_ERROR_NONE);
    CHECK(result.type == &ps_system_unsigned && result.data.u == 0);
    CHECK(ps_function_low(interpreter, &ps_system_char, &result) == PS_ERROR_NONE);
    CHECK(result.type == &ps_system_char && result.data.c == 0);
}

static void test_ps_function_ord(void)
{
    ps_value value = char_value('A');
    ps_value result = {0};
    CHECK(ps_function_ord(interpreter, &value, &result) == PS_ERROR_NONE);
    CHECK(result.type == &ps_system_unsigned && result.data.u == 'A');
    value = boolean_value(true);
    CHECK(ps_function_ord(interpreter, &value, &result) == PS_ERROR_NONE);
    CHECK(result.data.u == 1);
    value = boolean_value(false);
    CHECK(ps_function_ord(interpreter, &value, &result) == PS_ERROR_NONE);
    CHECK(result.data.u == 0);
}

static void test_ps_function_pred(void)
{
    // Integer
    ps_value value = integer_value(10);
    ps_value result = {0};
    CHECK(ps_function_pred(interpreter, &value, &result) == PS_ERROR_NONE);
    CHECK(result.type == &ps_system_integer && result.data.i == 9);
    // Unsigned
    value = unsigned_value(0);
    CHECK(ps_function_pred(interpreter, &value, &result) == PS_ERROR_OUT_OF_RANGE);
    // Boolean
    value = boolean_value(true);
    CHECK(ps_function_pred(interpreter, &value, &result) == PS_ERROR_NONE);
    CHECK(result.type == &ps_system_boolean && !result.data.b);
}

static void test_ps_function_succ(void)
{
    // Integer
    ps_value value = integer_value(-1);
    ps_value result = {0};
    CHECK(ps_function_succ(interpreter, &value, &result) == PS_ERROR_NONE);
    CHECK(result.type == &ps_system_integer && result.data.i == 0);
    value = integer_value(PS_INTEGER_MAX);
    CHECK(ps_function_succ(interpreter, &value, &result) == PS_ERROR_OUT_OF_RANGE);
    // Boolean
    value = boolean_value(false);
    CHECK(ps_function_succ(interpreter, &value, &result) == PS_ERROR_NONE);
    CHECK(result.type == &ps_system_boolean && result.data.b);
    // Enum
    ps_type_definition enum_type_def = {.type = PS_TYPE_ENUM, .base = PS_TYPE_UNSIGNED};
    enum_type_def.def.e.count = 3;
    ps_value enum_type_value = {.type = &ps_system_type_def, .data.t = &enum_type_def};
    ps_symbol enum_type = {.kind = PS_SYMBOL_KIND_TYPE_DEFINITION, .value = &enum_type_value};
    value = (ps_value){.type = &enum_type, .data.u = 1};
    CHECK(ps_function_succ(interpreter, &value, &result) == PS_ERROR_NONE);
    CHECK(result.type == &enum_type && result.data.u == 2);
    value.data.u = 2;
    CHECK(ps_function_succ(interpreter, &value, &result) == PS_ERROR_OUT_OF_RANGE);
}

static void test_ps_function_length(void)
{
    ps_string *text = ps_string_create("Hello");
    CHECK(text != NULL);
    if (text == NULL)
        return;
    ps_value value = {.type = &ps_system_string, .data.s = text};
    ps_value result = {0};
    CHECK(ps_function_length(interpreter, &value, &result) == PS_ERROR_NONE);
    CHECK(result.type == &ps_system_unsigned && result.data.u == 5);
    value = char_value('x');
    CHECK(ps_function_length(interpreter, &value, &result) == PS_ERROR_NONE);
    CHECK(result.data.u == 1);
    ps_string_free(text);
}

static void test_ps_function_concat(void)
{
    ps_string *first = ps_string_create("Hello");
    ps_string *second = ps_string_create(", ");
    ps_string *third = ps_string_create("World!");
    CHECK(first != NULL && second != NULL && third != NULL);
    if (first == NULL || second == NULL || third == NULL)
    {
        ps_string_free(first);
        ps_string_free(second);
        ps_string_free(third);
        return;
    }

    ps_value values[3] = {
            {.allocated = false, .type = &ps_system_string, .data.s = first},
            {.allocated = false, .type = &ps_system_string, .data.s = second},
            {.allocated = false, .type = &ps_system_string, .data.s = third},
    };
    const ps_value *arguments[3] = {&values[0], &values[1], &values[2]};
    ps_value result = {.allocated = false, .type = &ps_system_none, .data = {0}};

    CHECK(ps_function_concat(interpreter, arguments, 3, &result) == PS_ERROR_NONE);
    CHECK(result.type == &ps_system_string);
    CHECK(string_equals(result.data.s, "Hello, World!"));
    ps_string_heap_free_string(string_heap, result.data.s);

    const ps_value *single_argument[1] = {&values[0]};
    CHECK(ps_function_concat(interpreter, single_argument, 1, &result) == PS_ERROR_NONE);
    CHECK(string_equals(result.data.s, "Hello"));
    ps_string_heap_free_string(string_heap, result.data.s);

    ps_value character = char_value('!');
    const ps_value *mixed_arguments[2] = {&character, &values[0]};
    CHECK(ps_function_concat(interpreter, mixed_arguments, 2, &result) == PS_ERROR_NONE);
    CHECK(string_equals(result.data.s, "!Hello"));
    ps_string_heap_free_string(string_heap, result.data.s);

    ps_value invalid = integer_value(42);
    const ps_value *invalid_arguments[1] = {&invalid};
    CHECK(ps_function_concat(interpreter, invalid_arguments, 1, &result) == PS_ERROR_EXPECTED_CHAR_OR_STRING);

    CHECK(ps_function_concat(interpreter, NULL, 0, &result) == PS_ERROR_PARAMETER_COUNT_MISMATCH);
    CHECK(ps_function_concat(interpreter, NULL, 17, &result) == PS_ERROR_TOO_MANY_ARGUMENTS);

    ps_string_free(first);
    ps_string_free(second);
    ps_string_free(third);
}

static void test_ps_function_lowercase(void)
{
    ps_string *text = ps_string_create("HeLLo");
    CHECK(text != NULL);
    if (text == NULL)
        return;
    ps_value value = {.type = &ps_system_string, .data.s = text};
    ps_value result = {0};
    CHECK(ps_function_lowercase(interpreter, &value, &result) == PS_ERROR_NONE);
    CHECK(result.type == &ps_system_string && string_equals(result.data.s, "hello"));
    value = char_value('Q');
    CHECK(ps_function_lowercase(interpreter, &value, &result) == PS_ERROR_NONE);
    CHECK(result.type == &ps_system_char && result.data.c == 'q');
    ps_string_free(text);
}

static void test_ps_function_uppercase(void)
{
    ps_string *text = ps_string_create("HeLLo");
    CHECK(text != NULL);
    if (text == NULL)
        return;
    ps_value value = {.type = &ps_system_string, .data.s = text};
    ps_value result = {0};
    CHECK(ps_function_uppercase(interpreter, &value, &result) == PS_ERROR_NONE);
    CHECK(result.type == &ps_system_string && string_equals(result.data.s, "HELLO"));
    value = char_value('q');
    CHECK(ps_function_uppercase(interpreter, &value, &result) == PS_ERROR_NONE);
    CHECK(result.type == &ps_system_char && result.data.c == 'Q');
    ps_string_free(text);
}

static void test_ps_function_pos(void)
{
    ps_string *string_needle = ps_string_create("World");
    CHECK(string_needle != NULL);
    if (string_needle == NULL)
        return;
    //                                             1234567890123
    ps_string *string_haystack = ps_string_create("Hello, World!");
    CHECK(string_haystack != NULL);
    if (string_haystack == NULL)
    {
        ps_string_free(string_needle);
        return;
    }
    ps_value value_needle = {.allocated = false, .type = &ps_system_string, .data.s = string_needle};
    ps_value value_haystack = {.allocated = false, .type = &ps_system_string, .data.s = string_haystack};
    ps_value result = {.allocated = false, .type = &ps_system_none, .data = {0}};

    ps_error error = ps_function_pos(interpreter, &value_needle, &value_haystack, &result);
    CHECK(error == PS_ERROR_NONE);
    if (error != PS_ERROR_NONE)
        fprintf(stderr, "\tERROR: %s\n", ps_error_get_message(error));
    CHECK(result.type == &ps_system_unsigned);
    CHECK(result.data.u == 8);

    ps_value value_integer_needle = {.allocated = false, .type = &ps_system_integer, .data = {.i = 42}};
    error = ps_function_pos(interpreter, &value_integer_needle, &value_haystack, &result);
    CHECK(error == PS_ERROR_EXPECTED_CHAR_OR_STRING);
    if (error != PS_ERROR_EXPECTED_CHAR_OR_STRING)
        fprintf(stderr, "\tERROR: %s\n", ps_error_get_message(error));

    ps_value value_real_haystack = {.allocated = false, .type = &ps_system_real, .data = {.r = 42.0}};
    error = ps_function_pos(interpreter, &value_needle, &value_real_haystack, &result);
    CHECK(error == PS_ERROR_EXPECTED_STRING);
    CHECK(strcmp(interpreter->message, "Pos: String expected, got REAL") == 0);
    if (error != PS_ERROR_EXPECTED_STRING)
        fprintf(stderr, "\tERROR: %s\n", ps_error_get_message(error));

    ps_string_free(string_needle);
    ps_string_free(string_haystack);
}

static void test_ps_function_copy(void)
{
    ps_string *source = ps_string_create("Hello");
    CHECK(source != NULL);
    if (source == NULL)
        return;

    ps_value source_value = {.allocated = false, .type = &ps_system_string, .data.s = source};
    ps_value index = integer_value(2);
    ps_value count = integer_value(3);
    ps_value result = {.allocated = false, .type = &ps_system_none, .data = {0}};

    CHECK(ps_function_copy(interpreter, &source_value, &index, &count, &result) == PS_ERROR_NONE);
    CHECK(result.type == &ps_system_string);
    CHECK(string_equals(result.data.s, "ell"));
    ps_string_heap_free_string(string_heap, result.data.s);

    count = integer_value(0);
    CHECK(ps_function_copy(interpreter, &source_value, &index, &count, &result) == PS_ERROR_NONE);
    CHECK(result.data.s->len == 0);
    ps_string_heap_free_string(string_heap, result.data.s);

    ps_value invalid_source = real_value(42.0);
    CHECK(ps_function_copy(interpreter, &invalid_source, &index, &count, &result) == PS_ERROR_EXPECTED_STRING);
    index = real_value(2.0);
    CHECK(ps_function_copy(interpreter, &source_value, &index, &count, &result) == PS_ERROR_OUT_OF_RANGE);
    index = integer_value(0);
    count = integer_value(1);
    CHECK(ps_function_copy(interpreter, &source_value, &index, &count, &result) == PS_ERROR_OUT_OF_RANGE);

    ps_string_free(source);
}

static void test_ps_function_get_tick_count(void)
{
    ps_value result = {0};
    CHECK(ps_function_get_tick_count(interpreter, NULL, &result) == PS_ERROR_NONE);
    CHECK(result.type == &ps_system_unsigned);
}

static void test_ps_procedure_change(bool (*procedure)(ps_interpreter *, const ps_ast_variable *, const ps_value *),
                                     ps_value initial, ps_value expected, ps_value amount, ps_error expected_error)
{
    ps_symbol_table *symbols = ps_symbol_table_alloc(8, 4);
    CHECK(symbols != NULL);
    if (symbols == NULL)
        return;

    ps_ast_block *block = ps_ast_create_block(0, 0, NULL, PS_AST_PROCEDURE, "CHANGE", symbols);
    CHECK(block != NULL);
    if (block == NULL)
    {
        ps_symbol_table_free(symbols);
        return;
    }

    ps_value slot = {.type = initial.type, .data.h = 0};
    ps_symbol *symbol = ps_symbol_alloc(PS_SYMBOL_KIND_VARIABLE, "VALUE", &slot);
    CHECK(symbol != NULL);
    if (symbol == NULL)
        goto cleanup;

    if (ps_symbol_table_add(block->symbols, symbol) != PS_ERROR_NONE)
    {
        CHECK(false);
        ps_symbol_free(symbol);
        goto cleanup;
    }
    block->n_vars = 1;

    ps_ast_variable *variable = ps_ast_create_variable_simple(0, 0, block, PS_AST_LVALUE, symbol);
    CHECK(variable != NULL);
    if (variable == NULL)
        goto cleanup;

    bool entered = ps_interpreter_enter_frame(interpreter, block);
    CHECK(entered);
    if (!entered)
    {
        ps_ast_free_node((ps_ast_node *)variable);
        goto cleanup;
    }

    CHECK(ps_interpreter_set_variable_value(interpreter, variable, &initial));
    interpreter->error = PS_ERROR_NONE;
    bool success = procedure(interpreter, variable, &amount);
    if (expected_error == PS_ERROR_NONE)
    {
        CHECK(success);
        CHECK(interpreter->error == PS_ERROR_NONE);
    }
    else
    {
        CHECK(!success);
        CHECK(interpreter->error == expected_error);
        CHECK(ps_interpreter_exit_frame(interpreter));
        ps_ast_free_node((ps_ast_node *)variable);
        goto cleanup;
    }

    ps_value result = {0};
    CHECK(ps_interpreter_get_variable_value(interpreter, variable, &result));
    CHECK(result.type == expected.type);
    if (expected.type == &ps_system_boolean)
        CHECK(result.data.b == expected.data.b);
    else
        CHECK(result.data.i == expected.data.i);

    CHECK(ps_interpreter_exit_frame(interpreter));
    ps_ast_free_node((ps_ast_node *)variable);

cleanup:
    ps_ast_free_block(block);
}

static void test_ps_procedure_dec(void)
{
    test_ps_procedure_change(ps_procedure_dec, integer_value(0), integer_value(-1), integer_value(1), PS_ERROR_NONE);
    test_ps_procedure_change(ps_procedure_dec, boolean_value(true), boolean_value(false), integer_value(1),
                             PS_ERROR_NONE);
    test_ps_procedure_change(ps_procedure_dec, integer_value(5), integer_value(2), integer_value(3), PS_ERROR_NONE);
    test_ps_procedure_change(ps_procedure_dec, integer_value(5), integer_value(7), integer_value(-2), PS_ERROR_NONE);
    test_ps_procedure_change(ps_procedure_dec, integer_value(5), integer_value(5), integer_value(0), PS_ERROR_NONE);
    test_ps_procedure_change(ps_procedure_dec, unsigned_value(5), unsigned_value(2), unsigned_value(3), PS_ERROR_NONE);
    test_ps_procedure_change(ps_procedure_dec, char_value('C'), char_value('A'), integer_value(2), PS_ERROR_NONE);
    test_ps_procedure_change(ps_procedure_dec, unsigned_value(0), unsigned_value(0), unsigned_value(1),
                             PS_ERROR_OUT_OF_RANGE);
}

static void test_ps_procedure_inc(void)
{
    test_ps_procedure_change(ps_procedure_inc, integer_value(0), integer_value(1), integer_value(1), PS_ERROR_NONE);
    test_ps_procedure_change(ps_procedure_inc, boolean_value(false), boolean_value(true), integer_value(1),
                             PS_ERROR_NONE);
    test_ps_procedure_change(ps_procedure_inc, integer_value(5), integer_value(8), unsigned_value(3), PS_ERROR_NONE);
    test_ps_procedure_change(ps_procedure_inc, integer_value(5), integer_value(3), integer_value(-2), PS_ERROR_NONE);
    test_ps_procedure_change(ps_procedure_inc, integer_value(5), integer_value(5), unsigned_value(0), PS_ERROR_NONE);
    test_ps_procedure_change(ps_procedure_inc, unsigned_value(5), unsigned_value(8), unsigned_value(3), PS_ERROR_NONE);
    test_ps_procedure_change(ps_procedure_inc, char_value('A'), char_value('C'), integer_value(2), PS_ERROR_NONE);
    test_ps_procedure_change(ps_procedure_inc, integer_value(PS_INTEGER_MAX), integer_value(0), integer_value(1),
                             PS_ERROR_OUT_OF_RANGE);
    test_ps_procedure_change(ps_procedure_inc, char_value('A'), char_value(0), integer_value(-66),
                             PS_ERROR_OUT_OF_RANGE);
}

static void test_ps_procedure_string_change(bool (*procedure)(ps_interpreter *, const ps_ast_variable *),
                                            const char *initial, const char *expected)
{
    ps_symbol_table *symbols = ps_symbol_table_alloc(8, 4);
    CHECK(symbols != NULL);
    if (symbols == NULL)
        return;

    ps_ast_block *block = ps_ast_create_block(0, 0, NULL, PS_AST_PROCEDURE, "STRING_CHANGE", symbols);
    CHECK(block != NULL);
    if (block == NULL)
    {
        ps_symbol_table_free(symbols);
        return;
    }

    ps_value slot = {.type = &ps_system_string, .data.h = 0};
    ps_symbol *symbol = ps_symbol_alloc(PS_SYMBOL_KIND_VARIABLE, "VALUE", &slot);
    CHECK(symbol != NULL);
    if (symbol == NULL)
        goto cleanup;

    if (ps_symbol_table_add(block->symbols, symbol) != PS_ERROR_NONE)
    {
        CHECK(false);
        ps_symbol_free(symbol);
        goto cleanup;
    }
    block->n_vars = 1;

    ps_ast_variable *variable = ps_ast_create_variable_simple(0, 0, block, PS_AST_LVALUE, symbol);
    CHECK(variable != NULL);
    if (variable == NULL)
        goto cleanup;

    bool entered = ps_interpreter_enter_frame(interpreter, block);
    CHECK(entered);
    if (!entered)
    {
        ps_ast_free_node((ps_ast_node *)variable);
        goto cleanup;
    }

    ps_string *initial_string = ps_string_create(initial);
    CHECK(initial_string != NULL);
    if (initial_string == NULL)
    {
        ps_interpreter_exit_frame(interpreter);
        ps_ast_free_node((ps_ast_node *)variable);
        goto cleanup;
    }
    ps_string *heap_initial = ps_string_heap_add(string_heap, initial_string);
    CHECK(heap_initial != NULL);
    if (heap_initial == NULL)
    {
        ps_string_free(initial_string);
        ps_interpreter_exit_frame(interpreter);
        ps_ast_free_node((ps_ast_node *)variable);
        goto cleanup;
    }
    ps_value initial_value = {.allocated = false, .type = &ps_system_string, .data.s = heap_initial};
    CHECK(ps_interpreter_set_variable_value(interpreter, variable, &initial_value));
    CHECK(procedure(interpreter, variable));

    ps_value result = {0};
    CHECK(ps_interpreter_get_variable_value(interpreter, variable, &result));
    CHECK(result.type == &ps_system_string);
    CHECK(string_equals(result.data.s, expected));
    ps_string_release(result.data.s);

    CHECK(ps_interpreter_exit_frame(interpreter));
    ps_ast_free_node((ps_ast_node *)variable);

cleanup:
    ps_ast_free_block(block);
}

static bool test_ps_procedure_delete_wrapper(ps_interpreter *interpreter2, const ps_ast_variable *variable)
{
    ps_value index = integer_value(3);
    ps_value count = integer_value(2);
    return ps_procedure_delete(interpreter2, variable, &index, &count);
}

static bool test_ps_procedure_insert_wrapper(ps_interpreter *interpreter2, const ps_ast_variable *variable)
{
    ps_string *source = ps_string_create("XY");
    if (source == NULL)
        return false;
    ps_value source_value = {.allocated = false, .type = &ps_system_string, .data.s = source};
    ps_value index = integer_value(3);
    bool success = ps_procedure_insert(interpreter2, &source_value, variable, &index);
    ps_string_free(source);
    return success;
}

static void test_ps_procedure_delete(void)
{
    test_ps_procedure_string_change(test_ps_procedure_delete_wrapper, "ABCDEFG", "ABEFG");
}

static void test_ps_procedure_insert(void)
{
    test_ps_procedure_string_change(test_ps_procedure_insert_wrapper, "ABCDEFG", "ABXYCDEFG");
}

static void test_ps_execute_procedure_change_invalid_argument(void)
{
    ps_ast_node *args[1] = {(ps_ast_node *)ps_ast_create_literal_value(0, 0, integer_value(0))};
    CHECK(args[0] != NULL);
    if (args[0] == NULL)
        return;

    ps_ast_call *inc_call = ps_ast_create_call(0, 0, PS_AST_PROCEDURE_CALL, &ps_system_procedure_inc, 1, args, NULL);
    CHECK(inc_call != NULL);
    if (inc_call != NULL)
    {
        CHECK(!ps_execute_procedure_call_system(interpreter, inc_call));
        CHECK(interpreter->error == PS_ERROR_EXPECTED_VARIABLE);
        ps_ast_free_call(inc_call);
    }
    else
        ps_ast_free_node(args[0]);

    args[0] = (ps_ast_node *)ps_ast_create_literal_value(0, 0, integer_value(0));
    CHECK(args[0] != NULL);
    if (args[0] == NULL)
        return;

    ps_ast_call *dec_call = ps_ast_create_call(0, 0, PS_AST_PROCEDURE_CALL, &ps_system_procedure_dec, 1, args, NULL);
    CHECK(dec_call != NULL);
    if (dec_call != NULL)
    {
        CHECK(!ps_execute_procedure_call_system(interpreter, dec_call));
        CHECK(interpreter->error == PS_ERROR_EXPECTED_VARIABLE);
        ps_ast_free_call(dec_call);
    }
    else
        ps_ast_free_node(args[0]);
}

static void test_ps_procedure_randomize(void)
{
    ps_value seed = integer_value(42);
    CHECK(ps_procedure_randomize(interpreter, &seed));
    const ps_frame *frame = ps_frame_stack_find_frame_for_block(interpreter->stack, system_block);
    CHECK(frame != NULL);
    if (frame != NULL)
        CHECK(frame->data[ps_system_variable_unsigned_randseed.value->data.h].u == 42);
    int expected = rand(); // NOSONAR
    CHECK(ps_procedure_randomize(interpreter, &seed));
    CHECK(rand() == expected);
    seed = real_value(1.0);
    CHECK(!ps_procedure_randomize(interpreter, &seed));
    CHECK(interpreter->error == PS_ERROR_UNEXPECTED_TYPE);
    CHECK(ps_procedure_randomize(interpreter, NULL));

    ps_ast_block *save_system_block = interpreter->system;
    interpreter->system = NULL;
    seed = unsigned_value(42);
    CHECK(!ps_procedure_randomize(interpreter, &seed));
    CHECK(interpreter->error == PS_ERROR_GENERIC);
    interpreter->error = PS_ERROR_NONE;
    CHECK(!ps_procedure_randomize(interpreter, NULL));
    CHECK(interpreter->error == PS_ERROR_GENERIC);
    interpreter->system = save_system_block;
    interpreter->error = PS_ERROR_NONE;
}

static void test_ps_procedure_read(void)
{
    ps_value value = integer_value(0);
    FILE *input = tmpfile();
    CHECK(input != NULL);
    if (input != NULL)
    {
        CHECK(fputs("123 456\n", input) >= 0);
        rewind(input);
        CHECK(ps_procedure_read(interpreter, input, &value));
        CHECK(value.data.i == 123);
        CHECK(ps_procedure_read(interpreter, input, &value));
        CHECK(value.data.i == 456);
        fclose(input);
    }
}

static void test_ps_procedure_readln(void)
{
    ps_value value = integer_value(0);
    FILE *input = tmpfile();
    CHECK(input != NULL);
    if (input != NULL)
    {
        CHECK(fputs("123 999\n456\n", input) >= 0);
        rewind(input);
        CHECK(ps_procedure_readln(interpreter, input, &value));
        CHECK(value.data.i == 123);
        CHECK(ps_procedure_read(interpreter, input, &value));
        CHECK(value.data.i == 456);
        fclose(input);
    }
}

static void test_ps_procedure_readstr(void)
{
    ps_string *input = ps_string_create("123 4.5");
    CHECK(input != NULL);
    if (input == NULL)
        return;
    ps_value value = integer_value(0);
    CHECK(ps_procedure_readstr(interpreter, input, &value));
    CHECK(value.data.i == 123);
    ps_value real = real_value(0.0);
    CHECK(ps_procedure_readstr(interpreter, input, &real));
    CHECK_REAL(real.data.r, 4.5);
    ps_string_free(input);

    static const char *boolean_inputs[] = {"0", "-0", "1", "-2", "18446744073709551615", "TRUE", "FALSE"};
    static const bool boolean_results[] = {false, false, true, true, true, true, false};
    input = ps_string_alloc(32, NULL);
    CHECK(input != NULL);
    if (input == NULL)
        return;
    ps_value boolean = boolean_value(false);
    for (size_t i = 0; i < sizeof(boolean_inputs) / sizeof(boolean_inputs[0]); i += 1)
    {
        CHECK(ps_string_set(input, (ps_string_len)strlen(boolean_inputs[i]), boolean_inputs[i]) != NULL);
        CHECK(ps_procedure_readstr(interpreter, input, &boolean));
        CHECK(boolean.data.b == boolean_results[i]);
    }
    ps_string_free(input);
}

static void test_ps_procedure_write(void)
{
    ps_value value = integer_value(123);
    FILE *output = tmpfile();
    CHECK(output != NULL);
    if (output == NULL)
        return;
    CHECK(ps_procedure_write(interpreter, output, &value, 0, 0));
    rewind(output);
    char buffer[16] = {0};
    CHECK(fread(buffer, 1, sizeof(buffer) - 1, output) == 3);
    CHECK(strcmp(buffer, "123") == 0);
    fclose(output);
}

static void test_ps_procedure_writeln(void)
{
    ps_value value = integer_value(7);
    FILE *output = tmpfile();
    CHECK(output != NULL);
    if (output == NULL)
        return;
    CHECK(ps_procedure_writeln(interpreter, output, &value, 3, 0));
    rewind(output);
    char buffer[16] = {0};
    CHECK(fread(buffer, 1, sizeof(buffer) - 1, output) == 3);
    CHECK(strcmp(buffer, "  7") == 0);
    fclose(output);
}

static void test_ps_procedure_writestr(void)
{
    ps_string *buffer = ps_string_alloc(16, NULL);
    CHECK(buffer != NULL);
    if (buffer == NULL)
        return;
    ps_value value = integer_value(12345);
    CHECK(ps_procedure_writestr(interpreter, buffer, &value, 0, 0));
    CHECK(strcmp((char *)buffer->str, "12345") == 0);
    ps_string_free(buffer);
}

#define RUN_TEST(test)                                                                                                 \
    do                                                                                                                 \
    {                                                                                                                  \
        printf("TEST: %s\n", #test);                                                                                   \
        test();                                                                                                        \
    } while (0)

int main(void)
{
    system_block = ps_system_alloc();
    string_heap = ps_string_heap_alloc(8, 4);
    CHECK(system_block != NULL && string_heap != NULL);
    if (system_block == NULL || string_heap == NULL)
        goto cleanup;
    interpreter = ps_interpreter_alloc(system_block, string_heap, true, false, false);
    CHECK(interpreter != NULL);
    if (interpreter == NULL)
        goto cleanup;

    RUN_TEST(test_ps_functions_init);
    RUN_TEST(test_ps_procedures_init);
    RUN_TEST(test_ps_randseed_variable);
    RUN_TEST(test_ps_interpreter_set_randseed_by_reference);
#if PS_BITNESS == 64
    RUN_TEST(test_ps_interpreter_wide_random_seed_truncation);
#endif
    RUN_TEST(test_ps_function_exec_1arg);
    RUN_TEST(test_ps_function_exec_1arg_s);
    RUN_TEST(test_ps_function_exec_2args);
    RUN_TEST(test_ps_function_abs);
    RUN_TEST(test_ps_function_arctan);
    RUN_TEST(test_ps_function_cos);
    RUN_TEST(test_ps_function_even);
    RUN_TEST(test_ps_function_exp);
    RUN_TEST(test_ps_function_frac);
    RUN_TEST(test_ps_function_int);
    RUN_TEST(test_ps_function_ln);
    RUN_TEST(test_ps_function_log10);
    RUN_TEST(test_ps_function_log2);
    RUN_TEST(test_ps_function_logn);
    RUN_TEST(test_ps_function_odd);
    RUN_TEST(test_ps_function_random);
    RUN_TEST(test_ps_function_round);
    RUN_TEST(test_ps_function_sin);
    RUN_TEST(test_ps_function_sqr);
    RUN_TEST(test_ps_function_sqrt);
    RUN_TEST(test_ps_function_tan);
    RUN_TEST(test_ps_function_trunc);
    RUN_TEST(test_ps_function_power);
    RUN_TEST(test_ps_function_chr);
    RUN_TEST(test_ps_function_high);
    RUN_TEST(test_ps_function_low);
    RUN_TEST(test_ps_function_ord);
    RUN_TEST(test_ps_function_pred);
    RUN_TEST(test_ps_function_succ);
    RUN_TEST(test_ps_function_length);
    RUN_TEST(test_ps_function_concat);
    RUN_TEST(test_ps_function_lowercase);
    RUN_TEST(test_ps_function_uppercase);
    RUN_TEST(test_ps_function_pos);
    RUN_TEST(test_ps_function_copy);
    RUN_TEST(test_ps_function_get_tick_count);
    RUN_TEST(test_ps_procedure_dec);
    RUN_TEST(test_ps_procedure_inc);
    RUN_TEST(test_ps_procedure_delete);
    RUN_TEST(test_ps_procedure_insert);
    RUN_TEST(test_ps_execute_procedure_change_invalid_argument);
    RUN_TEST(test_ps_procedure_randomize);
    RUN_TEST(test_ps_procedure_read);
    RUN_TEST(test_ps_procedure_readln);
    RUN_TEST(test_ps_procedure_readstr);
    RUN_TEST(test_ps_procedure_write);
    RUN_TEST(test_ps_procedure_writeln);
    RUN_TEST(test_ps_procedure_writestr);

cleanup:
    if (interpreter != NULL)
    {
        ps_interpreter_free(interpreter);
    }
    if (string_heap)
    {
        ps_string_heap_free(string_heap);
    }
    if (system_block)
    {
        ps_system_free(system_block);
    }
    printf("TEST SYSTEM LIB: %s (%d%%)\n", failures == 0 ? "OK!" : "FAILED!",
           successes > 0 ? successes * 100 / (successes + failures) : 0);
    return failures == 0 ? EXIT_SUCCESS : EXIT_FAILURE;
}
