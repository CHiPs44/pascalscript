/*
    This file is part of the PascalScript Pascal interpreter.
    SPDX-FileCopyrightText: 2024 Christophe "CHiPs" Petit <chips44@gmail.com>
    SPDX-License-Identifier: LGPL-3.0-or-later
*/

#ifndef _PS_SYSTEM_TYPES_H
#define _PS_SYSTEM_TYPES_H

#include "ps_config.h"
#include "ps_system_types.h"

#ifdef __cplusplus
extern "C"
{
#endif

    typedef struct s_ps_type_definition ps_type_definition;
    typedef struct s_ps_file ps_file;

    /** @brief signed integer */
    typedef PS_INTEGER ps_integer;

    /** @brief unsigned integer */
    typedef PS_UNSIGNED ps_unsigned;

    /** @brief float/double */
    typedef PS_REAL ps_real;

    /** @brief false or true (not an enum) */
    typedef PS_BOOLEAN ps_boolean;

    /** @brief character */
    typedef PS_CHAR ps_char;

    /** @brief string ref type */
    typedef PS_STRING_REF_TYPE ps_string_ref;

    /** @brief string length type */
    typedef PS_STRING_LEN_TYPE ps_string_len;

    /** @brief string: refernce count + length + string itself, *NOT* zero terminated */
    /** @note allocated as sizeof(ref) + sizeof(len) + len * sizeof(ps_char) */
    typedef struct s_ps_string
    {
        ps_string_ref ref; /** @brief reference count */
        ps_string_len max; /** @brief max length */
        ps_string_len len; /** @brief length */
        ps_char str[];     /** @brief string itself, *NOT* zero terminated */
    } ps_string;

    /** @brief index in stack frame for variables */
    typedef PS_HANDLE ps_handle;

    /** @brief *FUTURE* Set of 32 * 8 = 256 bits */
    typedef uint32_t ps_set[8];

    /** @brief *FUTURE* pointer */
    typedef void *ps_pointer;

    // clang-format off

    #define PS_INTEGER_SIZE  sizeof(ps_integer )
    #define PS_UNSIGNED_SIZE sizeof(ps_unsigned)
    #define PS_REAL_SIZE     sizeof(ps_real    )
    #define PS_BOOLEAN_SIZE  sizeof(ps_boolean )
    #define PS_CHAR_SIZE     sizeof(ps_char    )
    #define PS_STRING_SIZE   sizeof(ps_string  )
    #define PS_POINTER_SIZE  sizeof(ps_pointer )
    #define PS_HANDLE_SIZE   sizeof(ps_handle  )

    // clang-format on

#ifdef __cplusplus
}
#endif

#endif /* _PS_SYSTEM_TYPES_H */
