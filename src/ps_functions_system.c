/*
    This file is part of the PascalScript Pascal interpreter.
    SPDX-FileCopyrightText: 2026 Christophe "CHiPs" Petit <chips44@gmail.com>
    SPDX-License-Identifier: LGPL-3.0-or-later
*/

#include <assert.h>
#include <stdlib.h>
#include <time.h>

#include "ps_functions.h"
#include "ps_functions_internal.h"
#include "ps_system.h"
#include "ps_type_definition.h"

/******************************************************************************/
/* OTHER                                                                      */
/******************************************************************************/

ps_error ps_function_get_tick_count(ps_interpreter *interpreter, const ps_value *value, ps_value *result) // NOSONAR
{
    // NB: interpreter & value parameters are not used
    ((void)(interpreter));
    ((void)value);
    result->type = &ps_system_unsigned;
    clock_t c = clock();
    result->data.u = (ps_unsigned)((c * 1000) / CLOCKS_PER_SEC);
    return PS_ERROR_NONE;
}

// from https://www.cs.yale.edu/homes/aspnes/pinewiki/C(2f)Randomization.html
//   => correct "bias" introduced by modulus operator
static int rand_range_integer(int n)
{
    assert(n > 0);
    int r;
    int limit;

    limit = RAND_MAX - (RAND_MAX % n);
    while ((r = rand()) >= limit) // NOSONAR
        ;

    return r % n;
}

static unsigned int rand_range_unsigned(unsigned int n)
{
    // use rand_range_integer() for small values
    if (n <= RAND_MAX)
    {
        return (unsigned int)rand_range_integer((int)n);
    }
    // use double for larger values
    return (unsigned int)((double)rand() * (double)n / (double)RAND_MAX); // NOSONAR
}

ps_error ps_function_random(ps_interpreter *interpreter, const ps_value *value, ps_value *result)
{
    if (value == NULL)
    {
        // no argument, return random real between 0.0 included and 1.0 excluded
        result->type = &ps_system_real;
        do
        {
            double r = (double)rand() / (double)RAND_MAX; // NOSONAR
            result->data.r = (ps_real)r;
        } while (result->data.r >= 1.0);
    }
    else
    {
        // one argument, return random integer / unsigned
        if (!(ps_value_is_number(value) && !ps_value_is_real(value)))
            return ps_function_return_error_with_message(interpreter, PS_ERROR_EXPECTED_SCALAR,
                                                         "Random: Integer or Unsigned expected, got %s",
                                                         ps_type_definition_get_name(value->type->value->data.t));
        switch (ps_value_get_base(value))
        {
        case PS_TYPE_INTEGER:
            if (value->data.i >= -1 && value->data.i <= 1)
            {
                result->type = &ps_system_integer;
                result->data.i = 0;
            }
            else if (value->data.i < 0)
            {
                result->type = &ps_system_integer;
                result->data.i = (ps_integer)(-rand_range_integer(-value->data.i - 1)); // NOSONAR
            }
            else
            {
                result->type = &ps_system_integer;
                result->data.i = (ps_integer)rand_range_integer(value->data.i); // NOSONAR
            }
            break;
        case PS_TYPE_UNSIGNED:
            if (value->data.u <= 1)
            {
                result->type = &ps_system_unsigned;
                result->data.u = 0;
            }
            else
            {
                result->type = &ps_system_unsigned;
                result->data.u = (ps_unsigned)rand_range_unsigned(value->data.u); // NOSONAR
            }
            break;
        default:
            return PS_ERROR_UNEXPECTED_TYPE;
        }
    }
    return PS_ERROR_NONE;
}
