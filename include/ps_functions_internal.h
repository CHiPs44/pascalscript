/*
    This file is part of the PascalScript Pascal interpreter.
    SPDX-FileCopyrightText: 2026 Christophe "CHiPs" Petit <chips44@gmail.com>
    SPDX-License-Identifier: LGPL-3.0-or-later
*/

#ifndef _PS_FUNCTIONS_INTERNAL_H
#define _PS_FUNCTIONS_INTERNAL_H

#include "ps_error.h"
#include "ps_interpreter.h"

#ifdef __cplusplus
extern "C"
{
#endif

    ps_error ps_function_return_error_with_message(ps_interpreter *interpreter, ps_error error, const char *format,
                                                   ...);

#ifdef __cplusplus
}
#endif

#endif /* _PS_FUNCTIONS_INTERNAL_H */
