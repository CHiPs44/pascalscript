/*
    This file is part of the PascalScript Pascal interpreter.
    SPDX-FileCopyrightText: 2026 Christophe "CHiPs" Petit <chips44@gmail.com>
    SPDX-License-Identifier: LGPL-3.0-or-later
*/

#include <errno.h>
#include <math.h>

#include "ps_functions.h"
#include "ps_functions_internal.h"
#include "ps_system.h"
#include "ps_type_definition.h"

/******************************************************************************/
/* MATH                                                                       */
/******************************************************************************/

ps_error ps_function_abs(ps_interpreter *interpreter, const ps_value *value, ps_value *result)
{
    if (!ps_value_is_number(value))
        return ps_function_return_error_with_message(interpreter, PS_ERROR_UNEXPECTED_TYPE,
                                                     "Abs: Number expected, got %s",
                                                     ps_type_definition_get_name(value->type->value->data.t));
    switch (value->type->value->data.t->base)
    {
    case PS_TYPE_UNSIGNED:
        // |u| => u
        result->data.u = value->data.u;
        break;
    case PS_TYPE_INTEGER:
        // |i| => abs(i)
        result->data.i = (ps_integer)abs(value->data.i); // NOSONAR
        break;
    case PS_TYPE_REAL:
        // |r| => fabs(r)
        result->data.r = (ps_real)fabs(value->data.r);
        break;
    default:
        break;
    }
    result->type = value->type;
    return PS_ERROR_NONE;
}

ps_error ps_function_trunc(ps_interpreter *interpreter, const ps_value *value, ps_value *result)
{
    if (!ps_value_is_real(value))
        return ps_function_return_error_with_message(interpreter, PS_ERROR_UNEXPECTED_TYPE,
                                                     "Trunc: Real expected, got %s",
                                                     ps_type_definition_get_name(value->type->value->data.t));
    double r = trunc(value->data.r);
    if (interpreter->range_check && (r < (ps_real)PS_INTEGER_MIN || r > (ps_real)PS_INTEGER_MAX))
        return PS_ERROR_OUT_OF_RANGE;
    result->type = &ps_system_integer;
    result->data.i = (ps_integer)r;
    return PS_ERROR_NONE;
}

ps_error ps_function_round(ps_interpreter *interpreter, const ps_value *value, ps_value *result)
{
    if (!ps_value_is_real(value))
        return ps_function_return_error_with_message(interpreter, PS_ERROR_EXPECTED_REAL,
                                                     "Round: Real expected, got %s",
                                                     ps_type_definition_get_name(value->type->value->data.t));
    double r = round(value->data.r);
    if (interpreter->range_check && (r < PS_INTEGER_MIN || r > PS_INTEGER_MAX))
        return PS_ERROR_OUT_OF_RANGE;
    result->type = &ps_system_integer;
    result->data.i = (ps_integer)r;
    return PS_ERROR_NONE;
}

ps_error ps_function_int(ps_interpreter *interpreter, const ps_value *value, ps_value *result)
{
    if (!ps_value_is_real(value))
        return ps_function_return_error_with_message(interpreter, PS_ERROR_EXPECTED_REAL, "Int: Real expected, got %s",
                                                     ps_type_definition_get_name(value->type->value->data.t));
    result->type = &ps_system_real;
    double r;
    modf(value->data.r, &r);
    result->data.r = (ps_real)r;
    return PS_ERROR_NONE;
}

ps_error ps_function_frac(ps_interpreter *interpreter, const ps_value *value, ps_value *result)
{
    if (!ps_value_is_real(value))
        return ps_function_return_error_with_message(interpreter, PS_ERROR_EXPECTED_REAL, "Frac: Real expected, got %s",
                                                     ps_type_definition_get_name(value->type->value->data.t));
    double i;
    result->data.r = (ps_real)modf(value->data.r, &i);
    result->type = &ps_system_real;
    return PS_ERROR_NONE;
}

ps_error ps_function_sin(ps_interpreter *interpreter, const ps_value *value, ps_value *result)
{
    if (!ps_value_is_real(value))
        return ps_function_return_error_with_message(interpreter, PS_ERROR_EXPECTED_REAL, "Sin: Real expected, got %s",
                                                     ps_type_definition_get_name(value->type->value->data.t));
    result->type = &ps_system_real;
    result->data.r = (ps_real)sin(value->data.r);
    return PS_ERROR_NONE;
}

ps_error ps_function_cos(ps_interpreter *interpreter, const ps_value *value, ps_value *result)
{
    if (!ps_value_is_real(value))
        return ps_function_return_error_with_message(interpreter, PS_ERROR_EXPECTED_REAL, "Cos: Real expected, got %s",
                                                     ps_type_definition_get_name(value->type->value->data.t));
    result->type = &ps_system_real;
    result->data.r = (ps_real)cos(value->data.r);
    return PS_ERROR_NONE;
}

ps_error ps_function_tan(ps_interpreter *interpreter, const ps_value *value, ps_value *result)
{
    if (!ps_value_is_real(value))
        return ps_function_return_error_with_message(interpreter, PS_ERROR_EXPECTED_REAL, "Tan: Real expected, got %s",
                                                     ps_type_definition_get_name(value->type->value->data.t));
    double c = cos(value->data.r);
    if (c == 0.0)
        return PS_ERROR_DIVISION_BY_ZERO;
    double s = sin(value->data.r);
    double r = s / c;
    if (interpreter->range_check && (r < PS_REAL_MIN || r > PS_REAL_MAX))
        return PS_ERROR_OUT_OF_RANGE;
    result->data.r = (ps_real)r;
    result->type = &ps_system_real;
    return PS_ERROR_NONE;
}

ps_error ps_function_arctan(ps_interpreter *interpreter, const ps_value *value, ps_value *result)
{
    if (!ps_value_is_real(value))
        return ps_function_return_error_with_message(interpreter, PS_ERROR_EXPECTED_REAL,
                                                     "ArcTan: Real expected, got %s",
                                                     ps_type_definition_get_name(value->type->value->data.t));
    double r = atan(value->data.r);
    if (errno != 0 || isnan(r) || isinf(r))
        return PS_ERROR_MATH_NAN_INF;
    if (interpreter->range_check && (r < PS_REAL_MIN || r > PS_REAL_MAX))
        return PS_ERROR_OUT_OF_RANGE;
    result->type = &ps_system_real;
    result->data.r = (ps_real)r;
    return PS_ERROR_NONE;
}

ps_error ps_function_sqr(ps_interpreter *interpreter, const ps_value *value, ps_value *result)
{
    if (!ps_value_is_real(value))
        return ps_function_return_error_with_message(interpreter, PS_ERROR_EXPECTED_REAL, "Sqr: Real expected, got %s",
                                                     ps_type_definition_get_name(value->type->value->data.t));
    double r = value->data.r * value->data.r;
    if (interpreter->range_check && r > PS_REAL_MAX)
        return PS_ERROR_OUT_OF_RANGE;
    result->type = &ps_system_real;
    result->data.r = (ps_real)r;
    return PS_ERROR_NONE;
}

ps_error ps_function_sqrt(ps_interpreter *interpreter, const ps_value *value, ps_value *result)
{
    if (!ps_value_is_real(value))
        return ps_function_return_error_with_message(interpreter, PS_ERROR_EXPECTED_REAL, "Sqrt: Real expected, got %s",
                                                     ps_type_definition_get_name(value->type->value->data.t));
    if (value->data.r < 0.0)
        return PS_ERROR_OUT_OF_RANGE;
    result->type = &ps_system_real;
    result->data.r = (ps_real)sqrt(value->data.r);
    return PS_ERROR_NONE;
}

ps_error ps_function_exp(ps_interpreter *interpreter, const ps_value *value, ps_value *result)
{
    if (!ps_value_is_real(value))
        return ps_function_return_error_with_message(interpreter, PS_ERROR_EXPECTED_REAL, "Exp: Real expected, got %s",
                                                     ps_type_definition_get_name(value->type->value->data.t));
    result->type = &ps_system_real;
    double r = exp(value->data.r);
    if (interpreter->range_check && r > PS_REAL_MAX)
        return PS_ERROR_OUT_OF_RANGE;
    result->data.r = (ps_real)r;
    return PS_ERROR_NONE;
}

ps_error ps_function_ln(ps_interpreter *interpreter, const ps_value *value, ps_value *result)
{
    if (!ps_value_is_real(value))
        return ps_function_return_error_with_message(interpreter, PS_ERROR_EXPECTED_REAL, "Ln: Real expected, got %s",
                                                     ps_type_definition_get_name(value->type->value->data.t));
    if (value->data.r <= 0.0)
        return PS_ERROR_OUT_OF_RANGE;
    result->type = &ps_system_real;
    result->data.r = (ps_real)log(value->data.r);
    return PS_ERROR_NONE;
}

ps_error ps_function_power(ps_interpreter *interpreter, const ps_value *a, const ps_value *b, ps_value *result)
{
    if (!ps_value_is_real(a) || !ps_value_is_real(b))
        return ps_function_return_error_with_message(interpreter, PS_ERROR_EXPECTED_REAL,
                                                     "Power: Reals expected, got %s and %s",
                                                     ps_type_definition_get_name(a->type->value->data.t),
                                                     ps_type_definition_get_name(b->type->value->data.t));
    result->type = &ps_system_real;
    double r = pow(a->data.r, b->data.r);
    if (interpreter->range_check && (r < PS_REAL_MIN || r > PS_REAL_MAX))
        return PS_ERROR_OUT_OF_RANGE;
    result->data.r = (ps_real)r;
    return PS_ERROR_NONE;
}

ps_error ps_function_log10(ps_interpreter *interpreter, const ps_value *value, ps_value *result)
{
    if (!ps_value_is_real(value))
        return ps_function_return_error_with_message(interpreter, PS_ERROR_EXPECTED_REAL,
                                                     "Log10: Real expected, got %s",
                                                     ps_type_definition_get_name(value->type->value->data.t));
    if (value->data.r <= 0.0)
        return PS_ERROR_OUT_OF_RANGE;
    result->type = &ps_system_real;
    result->data.r = (ps_real)log10(value->data.r);
    return PS_ERROR_NONE;
}

ps_error ps_function_log2(ps_interpreter *interpreter, const ps_value *value, ps_value *result)
{
    if (!ps_value_is_real(value))
        return ps_function_return_error_with_message(interpreter, PS_ERROR_EXPECTED_REAL, "Log2: Real expected, got %s",
                                                     ps_type_definition_get_name(value->type->value->data.t));
    if (value->data.r <= 0.0)
        return PS_ERROR_OUT_OF_RANGE;
    result->type = &ps_system_real;
    result->data.r = (ps_real)(log(value->data.r) / log(2.0));
    return PS_ERROR_NONE;
}

ps_error ps_function_logn(ps_interpreter *interpreter, const ps_value *base, const ps_value *value, ps_value *result)
{
    if (!ps_value_is_real(base) || !ps_value_is_real(value))
        return ps_function_return_error_with_message(interpreter, PS_ERROR_EXPECTED_REAL,
                                                     "LogN: Reals expected, got %s and %s",
                                                     ps_type_definition_get_name(base->type->value->data.t),
                                                     ps_type_definition_get_name(value->type->value->data.t));
    if (base->data.r <= 0.0 || base->data.r == 1.0 || value->data.r <= 0.0)
        return PS_ERROR_OUT_OF_RANGE;
    result->type = &ps_system_real;
    result->data.r = (ps_real)(log(value->data.r) / log(base->data.r));
    return PS_ERROR_NONE;
}
