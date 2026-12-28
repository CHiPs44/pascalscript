/*
    This file is part of the PascalScript Pascal interpreter.
    SPDX-FileCopyrightText: 2026 Christophe "CHiPs" Petit <chips44@gmail.com>
    SPDX-License-Identifier: LGPL-3.0-or-later
*/

#include <errno.h>
#include <stdio.h>
#include <time.h>

#include "ps_ast.h"
#include "ps_error.h"
#include "ps_executable.h"
#include "ps_functions.h"
#include "ps_interpreter.h"
#include "ps_procedures.h"
#include "ps_string.h"
#include "ps_string_heap.h"
#include "ps_system.h"
#include "ps_type_definition.h"

/**********************************************************************************************************************/
/* STANDARD PROCEDURES                                                                                                */
/**********************************************************************************************************************/

/* clang-format off */
PS_SYSTEM_PROCEDURE(dec      , "DEC"      , PS_EXECUTABLE_PROC_2ARG_SV     , .proc_2arg_sv     , &ps_procedure_dec      )
PS_SYSTEM_PROCEDURE(delete   , "DELETE"   , PS_EXECUTABLE_PROC_STRING_DELETE, .proc_string_delete, &ps_procedure_delete   )
PS_SYSTEM_PROCEDURE(inc      , "INC"      , PS_EXECUTABLE_PROC_2ARG_SV     , .proc_2arg_sv     , &ps_procedure_inc      )
PS_SYSTEM_PROCEDURE(insert   , "INSERT"   , PS_EXECUTABLE_PROC_STRING_INSERT, .proc_string_insert, &ps_procedure_insert   )
PS_SYSTEM_PROCEDURE(randomize, "RANDOMIZE", PS_EXECUTABLE_PROC_1ARG_V      , .proc_1arg_v      , &ps_procedure_randomize)
PS_SYSTEM_PROCEDURE(read     , "READ"     , PS_EXECUTABLE_PROC_FILE_READ   , .proc_file_read   , &ps_procedure_read     )
PS_SYSTEM_PROCEDURE(readln   , "READLN"   , PS_EXECUTABLE_PROC_FILE_READ   , .proc_file_read   , &ps_procedure_readln   )
PS_SYSTEM_PROCEDURE(readstr  , "READSTR"  , PS_EXECUTABLE_PROC_STRING_READ , .proc_string_read , &ps_procedure_readstr  )
PS_SYSTEM_PROCEDURE(write    , "WRITE"    , PS_EXECUTABLE_PROC_FILE_WRITE  , .proc_file_write  , &ps_procedure_write    )
PS_SYSTEM_PROCEDURE(writeln  , "WRITELN"  , PS_EXECUTABLE_PROC_FILE_WRITE  , .proc_file_write  , &ps_procedure_writeln  )
PS_SYSTEM_PROCEDURE(writestr , "WRITESTR" , PS_EXECUTABLE_PROC_STRING_WRITE, .proc_string_write, &ps_procedure_writestr )
/* clang-format on */

bool ps_procedures_init(ps_ast_block *system)
{
    ps_error system_error = PS_ERROR_NONE;

    ADD_SYSTEM_SYMBOL(ps_system_procedure_dec)
    ADD_SYSTEM_SYMBOL(ps_system_procedure_delete)
    ADD_SYSTEM_SYMBOL(ps_system_procedure_inc)
    ADD_SYSTEM_SYMBOL(ps_system_procedure_insert)
    ADD_SYSTEM_SYMBOL(ps_system_procedure_randomize)
    ADD_SYSTEM_SYMBOL(ps_system_procedure_read)
    ADD_SYSTEM_SYMBOL(ps_system_procedure_readln)
    ADD_SYSTEM_SYMBOL(ps_system_procedure_readstr)
    ADD_SYSTEM_SYMBOL(ps_system_procedure_write)
    ADD_SYSTEM_SYMBOL(ps_system_procedure_writeln)
    ADD_SYSTEM_SYMBOL(ps_system_procedure_writestr)

    return true;

error:
    return false;
}

static ps_unsigned ps_procedure_amount_magnitude(const ps_value *amount, bool *is_positive)
{
    if (ps_value_get_base(amount) == PS_TYPE_UNSIGNED)
    {
        *is_positive = true;
        return amount->data.u;
    }

    *is_positive = amount->data.i >= 0;
    return amount->data.i >= 0 ? (ps_unsigned)amount->data.i : (ps_unsigned)(-(amount->data.i + 1)) + 1;
}

static bool ps_procedure_inc_or_dec(ps_interpreter *interpreter, const ps_ast_variable *variable, bool is_inc,
                                    const ps_value *amount)
{
    ps_value old_value = {0};

    if (!ps_interpreter_get_variable_value(interpreter, variable, &old_value))
        return false;

    if (!ps_value_is_ordinal(&old_value))
        return ps_interpreter_return_false(interpreter, PS_ERROR_UNEXPECTED_TYPE);

    ps_value_type amount_base = amount == NULL ? PS_TYPE_UNKNOWN : ps_value_get_base(amount);
    if (amount_base != PS_TYPE_INTEGER && amount_base != PS_TYPE_UNSIGNED)
        return ps_interpreter_return_false(interpreter, PS_ERROR_UNEXPECTED_TYPE);

    bool amount_is_positive = false;
    ps_unsigned magnitude = ps_procedure_amount_magnitude(amount, &amount_is_positive);
    if (magnitude == 0)
        return true;

    ps_value new_value = {.allocated = false, .type = old_value.type, .data = {0}};
    bool increment = is_inc ? amount_is_positive : !amount_is_positive;

    switch (ps_value_get_base(&old_value))
    {
    case PS_TYPE_INTEGER:
        if (increment)
        {
            if (interpreter->range_check &&
                (magnitude > (ps_unsigned)PS_INTEGER_MAX || old_value.data.i > PS_INTEGER_MAX - (ps_integer)magnitude))
                return ps_interpreter_return_false(interpreter, PS_ERROR_OUT_OF_RANGE);
            new_value.data.i = (ps_integer)((ps_unsigned)old_value.data.i + magnitude);
        }
        else
        {
            if (interpreter->range_check &&
                (magnitude > (ps_unsigned)PS_INTEGER_MAX || old_value.data.i < PS_INTEGER_MIN + (ps_integer)magnitude))
                return ps_interpreter_return_false(interpreter, PS_ERROR_OUT_OF_RANGE);
            new_value.data.i = (ps_integer)((ps_unsigned)old_value.data.i - magnitude);
        }
        break;

    case PS_TYPE_UNSIGNED:
        if (increment)
        {
            if (interpreter->range_check && magnitude > PS_UNSIGNED_MAX - old_value.data.u)
                return ps_interpreter_return_false(interpreter, PS_ERROR_OUT_OF_RANGE);
            new_value.data.u = old_value.data.u + magnitude;
        }
        else
        {
            if (interpreter->range_check && old_value.data.u < magnitude)
                return ps_interpreter_return_false(interpreter, PS_ERROR_OUT_OF_RANGE);
            new_value.data.u = old_value.data.u - magnitude;
        }
        break;

    case PS_TYPE_CHAR:
        if (increment)
        {
            if (interpreter->range_check && magnitude > (ps_unsigned)(PS_CHAR_MAX - old_value.data.c))
                return ps_interpreter_return_false(interpreter, PS_ERROR_OUT_OF_RANGE);
            new_value.data.c = (ps_char)(old_value.data.c + magnitude);
        }
        else
        {
            if (interpreter->range_check && old_value.data.c < magnitude)
                return ps_interpreter_return_false(interpreter, PS_ERROR_OUT_OF_RANGE);
            new_value.data.c = (ps_char)(old_value.data.c - magnitude);
        }
        break;

    case PS_TYPE_ENUM:
        if (increment)
        {
            if (interpreter->range_check && magnitude > PS_UNSIGNED_MAX - old_value.data.u)
                return ps_interpreter_return_false(interpreter, PS_ERROR_OUT_OF_RANGE);
            if (interpreter->range_check && ps_value_get_type(&old_value) == PS_TYPE_ENUM &&
                old_value.data.u + magnitude >= old_value.type->value->data.t->def.e.count)
                return ps_interpreter_return_false(interpreter, PS_ERROR_OUT_OF_RANGE);
            new_value.data.u = old_value.data.u + magnitude;
        }
        else
        {
            if (interpreter->range_check && old_value.data.u < magnitude)
                return ps_interpreter_return_false(interpreter, PS_ERROR_OUT_OF_RANGE);
            new_value.data.u = old_value.data.u - magnitude;
        }
        break;

    case PS_TYPE_BOOLEAN:
        if (interpreter->range_check &&
            (magnitude > 1 || (increment && old_value.data.b) || (!increment && !old_value.data.b)))
            return ps_interpreter_return_false(interpreter, PS_ERROR_OUT_OF_RANGE);
        new_value.data.b = increment;
        break;

    default:
        return ps_interpreter_return_false(interpreter, PS_ERROR_UNEXPECTED_TYPE);
    }

    if (interpreter->range_check && ps_value_get_type(&old_value) == PS_TYPE_SUBRANGE)
    {
        const ps_type_definition *type_def = old_value.type->value->data.t;
        switch (ps_value_get_base(&old_value))
        {
        case PS_TYPE_CHAR:
            if (new_value.data.c < type_def->def.g.c.min || new_value.data.c > type_def->def.g.c.max)
                return ps_interpreter_return_false(interpreter, PS_ERROR_OUT_OF_RANGE);
            break;
        case PS_TYPE_INTEGER:
            if (new_value.data.i < type_def->def.g.i.min || new_value.data.i > type_def->def.g.i.max)
                return ps_interpreter_return_false(interpreter, PS_ERROR_OUT_OF_RANGE);
            break;
        case PS_TYPE_UNSIGNED:
            if (new_value.data.u < type_def->def.g.u.min || new_value.data.u > type_def->def.g.u.max)
                return ps_interpreter_return_false(interpreter, PS_ERROR_OUT_OF_RANGE);
            break;
        case PS_TYPE_ENUM:
            if (new_value.data.u < type_def->def.g.e.min || new_value.data.u > type_def->def.g.e.max)
                return ps_interpreter_return_false(interpreter, PS_ERROR_OUT_OF_RANGE);
            break;
        default:
            break;
        }
    }

    if (!ps_interpreter_copy_value(interpreter, &new_value, &old_value))
        return false;

    if (!ps_interpreter_set_variable_value(interpreter, variable, &old_value))
        return false;

    return true;
}

bool ps_procedure_dec(ps_interpreter *interpreter, const ps_ast_variable *variable, const ps_value *amount)
{
    return ps_procedure_inc_or_dec(interpreter, variable, false, amount);
}

bool ps_procedure_inc(ps_interpreter *interpreter, const ps_ast_variable *variable, const ps_value *amount)
{
    return ps_procedure_inc_or_dec(interpreter, variable, true, amount);
}

static bool ps_procedure_string_index(const ps_value *value, ps_string_len *result)
{
    switch (ps_value_get_base(value))
    {
    case PS_TYPE_INTEGER:
        if (value->data.i < 0 || value->data.i > PS_STRING_MAX_LEN)
            return false;
        *result = (ps_string_len)value->data.i;
        return true;
    case PS_TYPE_UNSIGNED:
        if (value->data.u > PS_STRING_MAX_LEN)
            return false;
        *result = (ps_string_len)value->data.u;
        return true;
    default:
        return false;
    }
}

static ps_string *ps_procedure_copy_string(const ps_string *source)
{
    ps_string *copy = ps_string_alloc(source->max, NULL);
    if (copy == NULL)
        return NULL;
    if (ps_string_set(copy, source->len, (const char *)source->str) == NULL)
    {
        ps_string_free(copy);
        return NULL;
    }
    return copy;
}

static bool ps_procedure_set_string(ps_interpreter *interpreter, const ps_ast_variable *variable, ps_string *string)
{
    ps_string *heap_string = ps_string_heap_add(interpreter->string_heap, string);
    if (heap_string == NULL)
    {
        ps_string_free(string);
        return ps_interpreter_return_false(interpreter, PS_ERROR_OUT_OF_MEMORY);
    }

    ps_value value = {.allocated = false, .type = &ps_system_string, .data.s = heap_string};
    if (!ps_interpreter_set_variable_value(interpreter, variable, &value))
    {
        ps_string_heap_release(interpreter->string_heap, heap_string);
        return false;
    }
    ps_string_heap_release(interpreter->string_heap, heap_string);
    return true;
}

bool ps_procedure_delete(ps_interpreter *interpreter, const ps_ast_variable *variable, const ps_value *index,
                         const ps_value *count)
{
    ps_value target = {0};
    if (!ps_interpreter_get_variable_value(interpreter, variable, &target))
        return false;
    if (!ps_value_is_string(&target))
    {
        return ps_interpreter_set_error_message(interpreter, PS_ERROR_EXPECTED_STRING,
                                                "Delete: String variable expected");
    }

    ps_string_len start = 0;
    ps_string_len length = 0;
    if (!ps_procedure_string_index(index, &start) || !ps_procedure_string_index(count, &length))
    {
        ps_string_heap_release(interpreter->string_heap, target.data.s);
        return ps_interpreter_set_error_message(interpreter, PS_ERROR_OUT_OF_RANGE,
                                                "Delete: Index and Count must be valid string lengths");
    }
    if (length == 0)
    {
        ps_string_heap_release(interpreter->string_heap, target.data.s);
        return true;
    }
    if (start < 1 || start > target.data.s->len)
    {
        ps_string_heap_release(interpreter->string_heap, target.data.s);
        return ps_interpreter_set_error_message(interpreter, PS_ERROR_OUT_OF_RANGE, "Delete: Index is out of range");
    }

    ps_string *string = ps_procedure_copy_string(target.data.s);
    ps_string_heap_release(interpreter->string_heap, target.data.s);
    if (string == NULL)
        return ps_interpreter_return_false(interpreter, PS_ERROR_OUT_OF_MEMORY);
    ps_string_delete(string, start, length);
    return ps_procedure_set_string(interpreter, variable, string);
}

bool ps_procedure_insert(ps_interpreter *interpreter, const ps_value *source, const ps_ast_variable *variable,
                         const ps_value *index)
{
    if (!ps_value_is_string(source))
    {
        return ps_interpreter_set_error_message(interpreter, PS_ERROR_EXPECTED_STRING,
                                                "Insert: Source must be a String");
    }

    ps_value target = {0};
    if (!ps_interpreter_get_variable_value(interpreter, variable, &target))
        return false;
    if (!ps_value_is_string(&target))
    {
        return ps_interpreter_set_error_message(interpreter, PS_ERROR_EXPECTED_STRING,
                                                "Insert: String variable expected");
    }

    ps_string_len position = 0;
    if (!ps_procedure_string_index(index, &position))
    {
        ps_string_heap_release(interpreter->string_heap, target.data.s);
        return ps_interpreter_set_error_message(interpreter, PS_ERROR_OUT_OF_RANGE,
                                                "Insert: Index must be a valid string length");
    }
    if (position < 1 || position > target.data.s->len + 1)
    {
        ps_string_heap_release(interpreter->string_heap, target.data.s);
        return ps_interpreter_set_error_message(interpreter, PS_ERROR_OUT_OF_RANGE, "Insert: Index is out of range");
    }
    if (source->data.s->len > target.data.s->max - target.data.s->len)
    {
        ps_string_heap_release(interpreter->string_heap, target.data.s);
        return ps_interpreter_set_error_message(interpreter, PS_ERROR_STRING_TOO_LONG,
                                                "Insert: Result string is too long");
    }

    ps_string *string = ps_procedure_copy_string(target.data.s);
    ps_string_heap_release(interpreter->string_heap, target.data.s);
    if (string == NULL)
        return ps_interpreter_return_false(interpreter, PS_ERROR_OUT_OF_MEMORY);
    if (ps_string_insert_string(string, source->data.s, position) == NULL)
    {
        ps_string_free(string);
        return ps_interpreter_set_error_message(interpreter, PS_ERROR_INVALID_PARAMETERS,
                                                "Insert: Cannot insert string");
    }
    return ps_procedure_set_string(interpreter, variable, string);
}

/**
 * Execute system procedure Randomize / Randomize(Seed)
 */
bool ps_procedure_randomize(ps_interpreter *interpreter, const ps_value *value)
{
    ps_unsigned seed = 0;
    // No argument: use current time as seed
    if (value != NULL && value->type != NULL && value->type->value != NULL)
    {
        // Argument: use its value as seed
        switch (value->type->value->data.t->base)
        {
        case PS_TYPE_INTEGER:
            seed = (ps_unsigned)value->data.i;
            break;
        case PS_TYPE_UNSIGNED:
            seed = value->data.u;
            break;
        default:
            return ps_interpreter_set_error_message(interpreter, PS_ERROR_UNEXPECTED_TYPE,
                                                    "Unexpected type %s for random seed",
                                                    ps_type_definition_get_name(value->type->value->data.t));
        }
        if (!ps_interpreter_set_random_seed(interpreter, seed))
            return false;
        if (interpreter->logger->debug_level >= PS_DEBUG_VERBOSE)
            fprintf(stderr, "RANDOMIZE(%" PS_UNSIGNED_FMT_10 ")\n", seed);
        return true;
    }
    seed = (ps_unsigned)time(NULL);
    if (!ps_interpreter_set_random_seed(interpreter, seed))
        return false;
    if (interpreter->logger->debug_level >= PS_DEBUG_VERBOSE)
        fprintf(stderr, "RANDOMIZE\n");
    return true;
}
