/*
    This file is part of the PascalScript Pascal interpreter.
    SPDX-FileCopyrightText: 2026 Christophe "CHiPs" Petit <chips44@gmail.com>
    SPDX-License-Identifier: LGPL-3.0-or-later
*/

#include <stdio.h>
#include <string.h>

#include "ps_error.h"
#include "ps_interpreter.h"
#include "ps_procedures.h"
#include "ps_string.h"
#include "ps_tools.h"
#include "ps_value.h"

bool ps_procedure_write_or_writeln(ps_interpreter *interpreter, FILE *f, const ps_value *value, int16_t width,
                                   int16_t precision)
{
    char *display_value = ps_value_get_display_string(value, width, precision);
    if (display_value == NULL)
        return ps_interpreter_return_false(interpreter, PS_ERROR_EXPECTED_STRING);
    if (interpreter->logger->debug_level >= PS_DEBUG_VERBOSE)
        fprintf(f, "WRITE('%s')\n", display_value);
    else
        fprintf(f, "%s", display_value);
    return true;
}

bool ps_procedure_write(ps_interpreter *interpreter, FILE *f, const ps_value *value, int16_t width, int16_t precision)
{
    return ps_procedure_write_or_writeln(interpreter, f, value, width, precision);
}

bool ps_procedure_writeln(ps_interpreter *interpreter, FILE *f, const ps_value *value, int16_t width, int16_t precision)
{
    return ps_procedure_write_or_writeln(interpreter, f, value, width, precision);
}

bool ps_procedure_writestr(ps_interpreter *interpreter, ps_string *s, const ps_value *value, int16_t width,
                           int16_t precision)
{
    static char buffer[PS_STRING_MAX_LEN + 1];
    memset(buffer, 0, sizeof(buffer));
    char *display_value = ps_value_get_display_string(value, width, precision);
    if (display_value == NULL)
        return ps_interpreter_return_false(interpreter, PS_ERROR_EXPECTED_STRING);
    snprintf(buffer, sizeof(buffer), "%s%s", s->str, display_value);
    (void)ps_strscpy((char *)s->str, buffer, s->max + 1);
    s->len = (ps_string_len)ps_strnlen((char *)s->str, s->max);
    return true;
}
