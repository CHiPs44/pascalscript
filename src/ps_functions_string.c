/*
    This file is part of the PascalScript Pascal interpreter.
    SPDX-FileCopyrightText: 2026 Christophe "CHiPs" Petit <chips44@gmail.com>
    SPDX-License-Identifier: LGPL-3.0-or-later
*/

#include <errno.h>

#include "ps_char.h"
#include "ps_config.h"
#include "ps_functions.h"
#include "ps_functions_internal.h"
#include "ps_string.h"
#include "ps_string_heap.h"
#include "ps_system.h"
#include "ps_type_definition.h"

/******************************************************************************/
/* STRINGS                                                                    */
/******************************************************************************/

ps_error ps_function_concat(ps_interpreter *interpreter, const ps_value *values[], uint16_t n_args, ps_value *result)
{
    if (n_args == 0)
        return ps_function_return_error_with_message(interpreter, PS_ERROR_PARAMETER_COUNT_MISMATCH,
                                                     "Concat expects at least 1 argument");
    if (n_args > PS_PARAMETERS_MAX)
        return ps_function_return_error_with_message(interpreter, PS_ERROR_TOO_MANY_ARGUMENTS,
                                                     "Concat expects at most %u arguments", PS_PARAMETERS_MAX);

    for (uint16_t i = 0; i < n_args; i++)
    {
        if (!ps_value_is_char(values[i]) && !ps_value_is_string(values[i]))
        {
            return ps_function_return_error_with_message(interpreter, PS_ERROR_EXPECTED_CHAR_OR_STRING,
                                                         "Concat: Char or String expected for argument #%u, got %s",
                                                         i + 1,
                                                         ps_type_definition_get_name(values[i]->type->value->data.t));
        }
    }

    ps_string *string = ps_string_create("");
    if (string == NULL)
        return PS_ERROR_OUT_OF_MEMORY;

    for (uint16_t i = 0; i < n_args; i++)
    {
        ps_string *char_string = ps_value_is_char(values[i]) ? ps_string_create_char(values[i]->data.c) : NULL;
        if (ps_value_is_char(values[i]) && char_string == NULL)
        {
            ps_string_free(string);
            return PS_ERROR_OUT_OF_MEMORY;
        }

        ps_string *concat = ps_string_concat(string, ps_value_is_char(values[i]) ? char_string : values[i]->data.s);
        ps_string_free(string);
        ps_string_free(char_string);
        if (concat == NULL)
        {
            if (errno == EINVAL)
                return ps_function_return_error_with_message(interpreter, PS_ERROR_STRING_TOO_LONG,
                                                             "Concat: Result exceeds maximum string length");
            return PS_ERROR_OUT_OF_MEMORY;
        }
        string = concat;
    }

    result->data.s = ps_string_heap_add(interpreter->string_heap, string);
    if (result->data.s == NULL)
    {
        ps_string_free(string);
        return PS_ERROR_OUT_OF_MEMORY;
    }
    result->type = &ps_system_string;
    return PS_ERROR_NONE;
}

ps_error ps_function_length(ps_interpreter *interpreter, const ps_value *value, ps_value *result)
{
    ps_string_len len = 0;
    if (ps_value_is_char(value))
    {
        len = 1;
    }
    else if (ps_value_is_string(value))
    {
        len = value->data.s->len;
    }
    else
        return ps_function_return_error_with_message(interpreter, PS_ERROR_EXPECTED_STRING,
                                                     "Length: String or Char expected, got %s",
                                                     ps_type_definition_get_name(value->type->value->data.t));
    result->type = &ps_system_unsigned;
    result->data.u = len;
    return PS_ERROR_NONE;
}

ps_error ps_function_lowercase(ps_interpreter *interpreter, const ps_value *value, ps_value *result)
{
    if (ps_value_is_char(value))
    {
        result->type = &ps_system_char;
        result->data.c = ps_char_lowercase(value->data.c);
        return PS_ERROR_NONE;
    }
    else if (ps_value_is_string(value))
    {
        ps_string *s = ps_string_lowercase(value->data.s);
        if (s == NULL)
            return PS_ERROR_OUT_OF_MEMORY;
        result->data.s = ps_string_heap_add(interpreter->string_heap, s);
        if (result->data.s == NULL)
        {
            ps_string_free(s);
            return PS_ERROR_OUT_OF_MEMORY;
        }
        result->type = &ps_system_string;
        return PS_ERROR_NONE;
    }
    return ps_function_return_error_with_message(interpreter, PS_ERROR_EXPECTED_STRING,
                                                 "LowerCase: String or Char expected, got %s",
                                                 ps_type_definition_get_name(value->type->value->data.t));
}

ps_error ps_function_uppercase(ps_interpreter *interpreter, const ps_value *value, ps_value *result)
{
    if (ps_value_is_char(value))
    {
        result->type = &ps_system_char;
        result->data.c = ps_char_uppercase(value->data.c);
        return PS_ERROR_NONE;
    }
    else if (ps_value_is_string(value))
    {
        ps_string *s = ps_string_uppercase(value->data.s);
        if (s == NULL)
            return PS_ERROR_OUT_OF_MEMORY;
        result->data.s = ps_string_heap_add(interpreter->string_heap, s);
        if (result->data.s == NULL)
        {
            ps_string_free(s);
            return PS_ERROR_OUT_OF_MEMORY;
        }
        result->type = &ps_system_string;
        return PS_ERROR_NONE;
    }
    return ps_function_return_error_with_message(interpreter, PS_ERROR_EXPECTED_STRING,
                                                 "UpperCase: String or Char expected, got %s",
                                                 ps_type_definition_get_name(value->type->value->data.t));
}

ps_error ps_function_pos(ps_interpreter *interpreter, const ps_value *needle, const ps_value *haystack,
                         ps_value *result)
{
    bool needle_is_char = ps_value_is_char(needle);
    bool needle_is_string = ps_value_is_string(needle);
    if (!needle_is_char && !needle_is_string)
    {
        return ps_function_return_error_with_message(interpreter, PS_ERROR_EXPECTED_CHAR_OR_STRING,
                                                     "Pos: Char or String expected, got %s",
                                                     ps_type_definition_get_name(needle->type->value->data.t));
    }
    if (!ps_value_is_string(haystack))
    {
        return ps_function_return_error_with_message(interpreter, PS_ERROR_EXPECTED_STRING,
                                                     "Pos: String expected, got %s",
                                                     ps_type_definition_get_name(haystack->type->value->data.t));
    }
    ps_string *string_needle = ps_value_is_char(needle) ? ps_string_create_char(needle->data.c) : needle->data.s;
    ps_string_len position = ps_string_position(string_needle, haystack->data.s);
    result->type = &ps_system_unsigned;
    result->data.u = (ps_unsigned)position;
    if (ps_value_is_char(needle))
        (void)ps_string_free(string_needle);
    return PS_ERROR_NONE;
}

static bool ps_function_string_index(const ps_value *value, ps_string_len *result)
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

ps_error ps_function_copy(ps_interpreter *interpreter, const ps_value *source, const ps_value *index,
                          const ps_value *count, ps_value *result)
{
    if (!ps_value_is_string(source))
    {
        return ps_function_return_error_with_message(interpreter, PS_ERROR_EXPECTED_STRING,
                                                     "Copy: String expected, got %s",
                                                     ps_type_definition_get_name(source->type->value->data.t));
    }

    ps_string_len start = 0;
    ps_string_len length = 0;
    if (!ps_function_string_index(index, &start) || !ps_function_string_index(count, &length) || start < 1)
    {
        return ps_function_return_error_with_message(interpreter, PS_ERROR_OUT_OF_RANGE,
                                                     "Copy: Index and Count must be valid string lengths");
    }

    ps_string *string = NULL;
    if (length == 0)
        string = ps_string_create("");
    else
        string = ps_string_copy(source->data.s, start, length);
    if (string == NULL)
    {
        if (errno == EINVAL)
            return ps_function_return_error_with_message(interpreter, PS_ERROR_OUT_OF_RANGE,
                                                         "Copy: Index and Count are out of range");
        return PS_ERROR_OUT_OF_MEMORY;
    }

    result->data.s = ps_string_heap_add(interpreter->string_heap, string);
    if (result->data.s == NULL)
    {
        ps_string_free(string);
        return PS_ERROR_OUT_OF_MEMORY;
    }
    result->type = &ps_system_string;
    return PS_ERROR_NONE;
}
