/*
    This file is part of the PascalScript Pascal interpreter.
    SPDX-FileCopyrightText: 2026 Christophe "CHiPs" Petit <chips44@gmail.com>
    SPDX-License-Identifier: LGPL-3.0-or-later
*/

#include <stdio.h>
#include <time.h>

#include "ps_ast.h"
#include "ps_error.h"
#include "ps_executable.h"
#include "ps_interpreter.h"
#include "ps_procedures.h"
#include "ps_system.h"
#include "ps_type_definition.h"

/**********************************************************************************************************************/
/* STANDARD PROCEDURES                                                                                                */
/**********************************************************************************************************************/

/* clang-format off */
PS_SYSTEM_PROCEDURE(dec      , "DEC"      , PS_EXECUTABLE_PROC_1ARG_S      , .proc_1arg_s      , &ps_procedure_dec      )
PS_SYSTEM_PROCEDURE(inc      , "INC"      , PS_EXECUTABLE_PROC_1ARG_S      , .proc_1arg_s      , &ps_procedure_inc      )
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
    ADD_SYSTEM_SYMBOL(ps_system_procedure_inc)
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

bool ps_procedure_inc_or_dec(ps_interpreter *interpreter, ps_symbol *variable, bool is_inc)
{
    (void)variable;
    (void)is_inc;
    return ps_interpreter_set_error_message(interpreter, PS_ERROR_NOT_IMPLEMENTED, "%s", is_inc ? "INC" : "DEC");
    /*
    ps_value value = {0};
    if (!ps_interpreter_get_variable_value(interpreter, variable, &value))
        return false;
    if (!ps_value_is_ordinal(&value))
        return ps_interpreter_return_false(interpreter, PS_ERROR_UNEXPECTED_TYPE);
    ps_value new_value = {.allocated = false, .type = value.type, .data = {0}};
    ps_value_type base = ps_value_get_base(&value);
    switch (base)
    {
    case PS_TYPE_CHAR:
    case PS_TYPE_INTEGER:
    case PS_TYPE_UNSIGNED:
        ps_error error = is_inc ? ps_function_succ(interpreter, &value, &new_value)
                                : ps_function_pred(interpreter, &value, &new_value);
        if (error != PS_ERROR_NONE)
            return ps_interpreter_return_false(interpreter, error);
        break;
    default:
        return ps_interpreter_return_false(interpreter, PS_ERROR_UNEXPECTED_TYPE);
    }
    ps_error error = ps_value_copy(&new_value, &value, interpreter->range_check);
    if (error != PS_ERROR_NONE)
        return ps_interpreter_return_false(interpreter, error);
    if (!ps_interpreter_set_variable_value(interpreter, variable, &value))
        return false;
    return true;
    */
}

bool ps_procedure_dec(ps_interpreter *interpreter, ps_symbol *variable)
{
    return ps_procedure_inc_or_dec(interpreter, variable, false);
}

bool ps_procedure_inc(ps_interpreter *interpreter, ps_symbol *variable)
{
    return ps_procedure_inc_or_dec(interpreter, variable, true);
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
