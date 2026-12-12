/*
    This file is part of the PascalScript Pascal interpreter.
    SPDX-FileCopyrightText: 2024 Christophe "CHiPs" Petit <chips44@gmail.com>
    SPDX-License-Identifier: LGPL-3.0-or-later
*/

#ifndef _PS_SYSTEM_H
#define _PS_SYSTEM_H

#include "ps_interpreter.h"
#include "ps_symbol.h"
#include "ps_symbol_table.h"

#ifdef __cplusplus
extern "C"
{
#endif

    typedef struct s_ps_ast_block ps_ast_block;

#ifndef PS_SYSTEM_SYMBOL_TABLE_SIZE
#define PS_SYSTEM_SYMBOL_TABLE_SIZE 32
#endif

#define PS_SYSTEM_FUNCTION(VALUE, NAME, KIND, CALLABLE_FIELD, CALLABLE, RETURN_TYPE)                                   \
    ps_executable ps_executable_function_##VALUE = {                                                                   \
            .kind = KIND, CALLABLE_FIELD = CALLABLE, .return_type = RETURN_TYPE};                                      \
    ps_value ps_value_function_##VALUE = {.type = &ps_system_function,                                                 \
                                          .data = {.x = &ps_executable_function_##VALUE}};                             \
    ps_symbol ps_system_function_##VALUE = {.kind = PS_SYMBOL_KIND_FUNCTION,                                           \
                                            .name = NAME,                                                              \
                                            .value = &ps_value_function_##VALUE,                                       \
                                            .system = true,                                                            \
                                            .allocated = false};

#define PS_SYSTEM_PROCEDURE(VALUE, NAME, KIND, CALLABLE_FIELD, CALLABLE)                                               \
    ps_executable ps_executable_procedure_##VALUE = {.kind = KIND, CALLABLE_FIELD = CALLABLE};                         \
    ps_value ps_value_procedure_##VALUE = {.type = &ps_system_procedure,                                               \
                                           .data = {.x = &ps_executable_procedure_##VALUE}};                           \
    ps_symbol ps_system_procedure_##VALUE = {.kind = PS_SYMBOL_KIND_PROCEDURE,                                         \
                                             .name = NAME,                                                             \
                                             .value = &ps_value_procedure_##VALUE,                                     \
                                             .system = true,                                                           \
                                             .allocated = false};

#define ADD_SYSTEM_SYMBOL(__SYMBOL__)                                                                                  \
    if (system_error || (system_error = ps_symbol_table_add(system->symbols, &__SYMBOL__)) != PS_ERROR_NONE)           \
        goto error;

    /** @brief Type definition type defintion (!) */
    extern ps_symbol ps_system_type_def;

    /* Unknown or not defined type */
    extern ps_symbol ps_system_none;

    /* System types (with type==base) */
    extern ps_symbol ps_system_boolean;
    extern ps_symbol ps_system_char;
    extern ps_symbol ps_system_integer;
    extern ps_symbol ps_system_unsigned;
    extern ps_symbol ps_system_real;
    extern ps_symbol ps_system_string;
    extern ps_symbol ps_system_procedure;
    extern ps_symbol ps_system_function;

    /* Derived types */
    extern ps_symbol ps_system_enum;
    extern ps_symbol ps_system_subrange_char;
    extern ps_symbol ps_system_subrange_integer;
    extern ps_symbol ps_system_subrange_unsigned;
    extern ps_symbol ps_system_subrange_enum;
    extern ps_symbol ps_system_array;
    extern ps_symbol ps_system_record;

    /* System variables */
    extern ps_symbol ps_system_variable_integer_ioresult;
    extern ps_symbol ps_system_variable_integer_exitcode;
    extern ps_symbol ps_system_variable_unsigned_randseed;

    /* System constants */
    extern ps_symbol ps_system_constant_boolean_false;
    extern ps_symbol ps_system_constant_boolean_true;
    extern ps_symbol ps_system_constant_integer_maxint;
    extern ps_symbol ps_system_constant_integer_minint;
    extern ps_symbol ps_system_constant_unsigned_maxuint;
    extern ps_symbol ps_system_constant_real_maxreal;
    extern ps_symbol ps_system_constant_real_minreal;
    extern ps_symbol ps_system_constant_real_epsreal;
    extern ps_symbol ps_system_constant_real_pi;
    extern ps_symbol ps_system_constant_unsigned_ps_bitness;
    extern ps_symbol ps_system_constant_string_ps_version;
    extern ps_symbol ps_system_constant_unsigned_ps_version_index;
    extern ps_symbol ps_system_constant_unsigned_ps_version_major;
    extern ps_symbol ps_system_constant_unsigned_ps_version_minor;
    extern ps_symbol ps_system_constant_unsigned_ps_version_patch;

    /** @brief Allocate & initialize system block */
    ps_ast_block *ps_system_alloc(void);

    /** @brief Free system block */
    ps_ast_block *ps_system_free(ps_ast_block *system);

    /** @brief Add symbol to system block */
    bool ps_system_add_symbol(ps_ast_block *system, ps_symbol *symbol);

#ifdef __cplusplus
}
#endif

#endif
