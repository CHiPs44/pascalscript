/*
    This file is part of the PascalScript Pascal interpreter.
    SPDX-FileCopyrightText: 2026 Christophe "CHiPs" Petit <chips44@gmail.com>
    SPDX-License-Identifier: LGPL-3.0-or-later
*/

#include <assert.h>
#include <ctype.h>
#include <errno.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <strings.h>

#include "ps_error.h"
#include "ps_interpreter.h"
#include "ps_procedures.h"
#include "ps_string.h"
#include "ps_tools.h"
#include "ps_type_definition.h"
#include "ps_value.h"

static char *ps_procedure_readstr_copy_token(ps_interpreter *interpreter, const ps_string *s, ps_string_len pos,
                                             ps_string_len *token_length)
{
    ps_string_len end = pos;
    while (end < s->len && !isspace((unsigned char)s->str[end]))
        end += 1;

    size_t length = end - pos;
    if (token_length != NULL)
        *token_length = (ps_string_len)length;
    char *token = malloc(length + 1);
    if (token == NULL)
    {
        ps_interpreter_set_error_message(interpreter, PS_ERROR_OUT_OF_MEMORY, "Could not allocate ReadStr token");
        return NULL;
    }
    memcpy(token, &s->str[pos], length);
    token[length] = '\0';
    return token;
}

/**
 * Execute system procedure Read(F, Value)
 */
bool ps_procedure_read(ps_interpreter *interpreter, FILE *f, ps_value *value) // NOSONAR
{
    assert(interpreter != NULL);
    assert(value != NULL);

    FILE *input = f == NULL ? stdin : f;
    int c;

    do
    {
        c = fgetc(input);
    } while (c != EOF && isspace((unsigned char)c));
    if (c == EOF)
        return ps_interpreter_set_error_message(interpreter, feof(input) ? PS_ERROR_EOF : PS_ERROR_READING_FILE,
                                                "Failed to read value");

    ps_string *buffer = ps_string_alloc(0, NULL);
    if (buffer == NULL)
        return ps_interpreter_set_error_message(interpreter, PS_ERROR_OUT_OF_MEMORY, "Could not allocate read buffer");

    ps_string *appended = ps_string_append_char(buffer, (ps_char)c);
    if (appended == NULL)
    {
        ps_string_free(buffer);
        return ps_interpreter_set_error_message(interpreter,
                                                errno == EINVAL ? PS_ERROR_STRING_TOO_LONG : PS_ERROR_OUT_OF_MEMORY,
                                                "Could not append to read buffer");
    }
    buffer = appended;

    if (ps_value_get_base(value) != PS_TYPE_CHAR)
    {
        while (c != EOF && !isspace((unsigned char)c))
        {
            c = fgetc(input);
            if (c == EOF || isspace((unsigned char)c))
                break;

            appended = ps_string_append_char(buffer, (ps_char)c);
            if (appended == NULL)
            {
                ps_string_free(buffer);
                return ps_interpreter_set_error_message(
                        interpreter, errno == EINVAL ? PS_ERROR_STRING_TOO_LONG : PS_ERROR_OUT_OF_MEMORY,
                        "Could not append to read buffer");
            }
            buffer = appended;
        }
        if (c != EOF)
            (void)ungetc(c, input);
    }

    bool ok = ps_procedure_readstr(interpreter, buffer, value);
    ps_string_free(buffer);
    return ok;
}

/**
 * Execute system procedure ReadLn(F, Value)
 */
bool ps_procedure_readln(ps_interpreter *interpreter, FILE *f, ps_value *value) // NOSONAR
{
    if (!ps_procedure_read(interpreter, f, value))
        return false;

    FILE *input = f == NULL ? stdin : f;
    int c;
    do
    {
        c = fgetc(input);
    } while (c != EOF && c != '\n');
    return true;
}

static bool ps_procedure_readstr_integer(ps_interpreter *interpreter, ps_string *s, ps_value *value, ps_string_len pos,
                                         ps_string_len *consumed)
{
    char *token = ps_procedure_readstr_copy_token(interpreter, s, pos, NULL);
    if (token == NULL)
        return false;

    errno = 0;
    char *end = NULL;
    long long number = strtoll(token, &end, 10);
    if (errno == ERANGE || end == token || number < PS_INTEGER_MIN || number > PS_INTEGER_MAX)
    {
        free(token);
        return ps_interpreter_set_error_message(interpreter, PS_ERROR_TYPE_MISMATCH,
                                                "Cannot read integer from ReadStr string");
    }
    ps_value_set_integer(value, (ps_integer)number);
    *consumed = pos + (ps_string_len)(end - token);
    free(token);
    return true;
}

static bool ps_procedure_readstr_unsigned(ps_interpreter *interpreter, ps_string *s, ps_value *value, ps_string_len pos,
                                          ps_string_len *consumed)
{
    char *token = ps_procedure_readstr_copy_token(interpreter, s, pos, NULL);
    if (token == NULL)
        return false;

    errno = 0;
    char *end = NULL;
    unsigned long long number = strtoull(token, &end, 10);
    if (errno == ERANGE || end == token || number > PS_UNSIGNED_MAX)
    {
        free(token);
        return ps_interpreter_set_error_message(interpreter, PS_ERROR_TYPE_MISMATCH,
                                                "Cannot read unsigned integer from ReadStr string");
    }
    ps_value_set_unsigned(value, (ps_unsigned)number);
    *consumed = pos + (ps_string_len)(end - token);
    free(token);
    return true;
}

static bool ps_procedure_readstr_real(ps_interpreter *interpreter, ps_string *s, ps_value *value, ps_string_len pos,
                                      ps_string_len *consumed)
{
    char *token = ps_procedure_readstr_copy_token(interpreter, s, pos, NULL);
    if (token == NULL)
        return false;

    errno = 0;
    char *end = NULL;
    double d = strtod(token, &end);
    if (errno == ERANGE || end == token)
    {
        free(token);
        return ps_interpreter_set_error_message(interpreter, PS_ERROR_TYPE_MISMATCH,
                                                "Cannot read real from ReadStr string");
    }
    ps_real number = (ps_real)d;
    ps_value_set_real(value, number);
    *consumed = pos + (ps_string_len)(end - token);
    free(token);
    return true;
}

static bool ps_procedure_readstr_char(ps_value *value, const ps_string *s, ps_string_len pos, ps_string_len *consumed)
{
    ps_value_set_char(value, s->str[pos]);
    *consumed = pos + 1;
    return true;
}

static ps_string_len ps_procedure_readstr_token_end(const ps_string *s, ps_string_len pos)
{
    ps_string_len end = pos;
    while (end < s->len && !isspace((unsigned char)s->str[end]))
        end += 1;
    return end;
}

static bool ps_procedure_readstr_string(ps_interpreter *interpreter, ps_string *s, ps_value *value, ps_string_len pos,
                                        ps_string_len *consumed)
{
    ps_string_len end = ps_procedure_readstr_token_end(s, pos);
    ps_string_len length = end - pos;
    ps_string *string = ps_string_alloc(length, NULL);
    if (string == NULL)
        return ps_interpreter_set_error_message(interpreter, PS_ERROR_OUT_OF_MEMORY,
                                                "Could not allocate ReadStr string");
    if (!ps_string_set(string, length, (char *)&s->str[pos]))
    {
        ps_string_free(string);
        return ps_interpreter_set_error_message(interpreter, PS_ERROR_STRING_TOO_LONG,
                                                "ReadStr string value is too long");
    }
    ps_value_set_string(value, string);
    *consumed = end;
    return true;
}

static bool ps_procedure_readstr_boolean(ps_interpreter *interpreter, ps_string *s, ps_value *value, ps_string_len pos,
                                         ps_string_len *consumed)
{
    ps_string_len length = 0;
    char *token = ps_procedure_readstr_copy_token(interpreter, s, pos, &length);
    if (token == NULL)
        return false;
    if (length == 4 && !strncasecmp(token, "TRUE", length))
        ps_value_set_boolean(value, true);
    else if (length == 5 && !strncasecmp(token, "FALSE", length))
        ps_value_set_boolean(value, false);
    else
    {
        char *parsed_end = NULL;
        errno = 0;
        long long signed_number = strtoll(token, &parsed_end, 10);
        if (parsed_end == token + length && parsed_end != token && errno != ERANGE)
            ps_value_set_boolean(value, signed_number != 0);
        else if (token[0] != '-')
        {
            errno = 0;
            unsigned long long unsigned_number = strtoull(token, &parsed_end, 10);
            if (parsed_end == token + length && parsed_end != token && errno != ERANGE)
                ps_value_set_boolean(value, unsigned_number != 0);
            else
            {
                ps_interpreter_set_error_message(interpreter, PS_ERROR_TYPE_MISMATCH, "Cannot read boolean from '%.*s'",
                                                 (int)length, token);
                free(token);
                return false;
            }
        }
        else
        {
            ps_interpreter_set_error_message(interpreter, PS_ERROR_TYPE_MISMATCH, "Cannot read boolean from '%.*s'",
                                             (int)length, token);
            free(token);
            return false;
        }
    }
    *consumed = pos + length;
    free(token);
    return true;
}

static bool ps_procedure_readstr_enum(ps_interpreter *interpreter, ps_string *s, ps_value *value, ps_string_len pos,
                                      ps_string_len *consumed)
{
    ps_string_len end = ps_procedure_readstr_token_end(s, pos);
    ps_string_len length = end - pos;
    ps_symbol *enum_type = value->type;
    ps_type_definition *type_def = enum_type->value->data.t;
    if (ps_value_get_type(value) == PS_TYPE_SUBRANGE)
        type_def = type_def->def.g.e.symbol_enum->value->data.t;
    for (ps_unsigned i = 0; i < type_def->def.e.count; i += 1)
    {
        ps_char *name = type_def->def.e.values[i]->name;
        if ((ps_string_len)ps_strnlen((char *)name, PS_IDENTIFIER_SIZE + 1) == length &&
            !strncasecmp((char *)name, (char *)&s->str[pos], length))
        {
            value->data.u = i;
            *consumed = end;
            return true;
        }
    }
    return ps_interpreter_set_error_message(interpreter, PS_ERROR_TYPE_MISMATCH, "Cannot read enum value from ReadStr");
}

/**
 * Execute system procedure ReadStr(S, Value)
 */
bool ps_procedure_readstr(ps_interpreter *interpreter, ps_string *s, ps_value *value) // NOSONAR
{
    assert(interpreter != NULL);
    assert(s != NULL);
    assert(value != NULL);

    ps_string_len pos = 0;
    while (pos < s->len && isspace((unsigned char)s->str[pos]))
        pos += 1;
    if (pos >= s->len)
        return ps_interpreter_set_error_message(interpreter, PS_ERROR_EOF, "No value remaining in ReadStr string");

    ps_value_type type = ps_value_get_base(value);
    ps_value_type visible_type = ps_value_get_type(value);
    ps_string_len consumed = pos;
    bool ok = false;

    if (type == PS_TYPE_INTEGER)
        ok = ps_procedure_readstr_integer(interpreter, s, value, pos, &consumed);
    else if (type == PS_TYPE_UNSIGNED)
        ok = ps_procedure_readstr_unsigned(interpreter, s, value, pos, &consumed);
    else if (type == PS_TYPE_REAL)
        ok = ps_procedure_readstr_real(interpreter, s, value, pos, &consumed);
    else if (type == PS_TYPE_CHAR)
        ok = ps_procedure_readstr_char(value, s, pos, &consumed);
    else if (visible_type == PS_TYPE_STRING)
        ok = ps_procedure_readstr_string(interpreter, s, value, pos, &consumed);
    else if (visible_type == PS_TYPE_BOOLEAN)
        ok = ps_procedure_readstr_boolean(interpreter, s, value, pos, &consumed);
    else if (visible_type == PS_TYPE_ENUM || type == PS_TYPE_ENUM)
        ok = ps_procedure_readstr_enum(interpreter, s, value, pos, &consumed);
    else
        return ps_interpreter_set_error_message(interpreter, PS_ERROR_TYPE_MISMATCH,
                                                "Cannot read value of type '%s' from ReadStr",
                                                ps_value_get_type_name(value));
    if (!ok)
        return false;

    while (consumed < s->len && isspace((unsigned char)s->str[consumed]))
        consumed += 1;
    ps_string_len remaining = s->len - consumed;
    if (consumed > 0)
        memmove(s->str, &s->str[consumed], remaining);
    s->len = remaining;
    s->str[remaining] = '\0';
    return true;
}
