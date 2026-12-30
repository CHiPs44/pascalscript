/*
    This file is part of the PascalScript Pascal interpreter.
    SPDX-FileCopyrightText: 2024 Christophe "CHiPs" Petit <chips44@gmail.com>
    SPDX-License-Identifier: LGPL-3.0-or-later
*/

#ifndef _PS_VALUE_H
#define _PS_VALUE_H

#include <stdlib.h>

#include "ps_error.h"
#include "ps_value_data.h"
#include "ps_value_type.h"

/* forward declaration to avoid including ps_symbol.h here */
typedef struct s_ps_symbol ps_symbol;

#ifdef __cplusplus
extern "C"
{
#endif

    /* forward declaration to avoid including ps_symbol.h here */
    typedef struct s_ps_symbol ps_symbol;

    /** @brief Value: type + data + allocated flag + padding */
    typedef struct s_ps_value
    {
        ps_symbol *type;       /** @brief Symbol with type definition                     */
        ps_value_data data;    /** @brief Current value or handle for variables           */
        bool allocated : 1;    /** @brief True if value was allocated (and must be freed) */
        uint16_t padding : 15; /** @brief Padding                                         */
    } ps_value;

#define PS_VALUE_SIZE sizeof(ps_value)

    /** @brief Allocate a new value */
    ps_value *ps_value_alloc(ps_symbol *type, ps_value_data data);
    /** @brief Free allocated value */
    ps_value *ps_value_free(ps_value *value);

    /** @brief Check if value is valid */
    bool ps_value_is_valid(const ps_value *value);

    /** @brief Ordinal is: Integer, Unsigned, Integer or Unsigned subrange, Boolean, Char or Enum */
    bool ps_value_is_ordinal(const ps_value *value);

    /** @brief Scalar is: Ordinal, Real, *FUTURE* Pointer */
    bool ps_value_is_scalar(const ps_value *value);

    /** @brief Number is: Real, Integer, Unsigned, Integer or Unsigned subrange */
    bool ps_value_is_number(const ps_value *value);

    /** @brief Is Integer or Integer subrange? */
    bool ps_value_is_integer(const ps_value *value);

    /** @brief Is Unsigned or Unsigned subrange? */
    bool ps_value_is_unsigned(const ps_value *value);

    /** @brief Is Boolean? */
    bool ps_value_is_boolean(const ps_value *value);

    /** @brief Is Real? */
    bool ps_value_is_real(const ps_value *value);

    /** @brief Is Char or Char subrange? */
    bool ps_value_is_char(const ps_value *value);

    /** @brief Is String? */
    bool ps_value_is_string(const ps_value *value);

    /** @brief Is Array? */
    bool ps_value_is_array(const ps_value *value);

    /** @brief Is Enum? */
    bool ps_value_is_enum(const ps_value *value);

    /** @brief Is Subrange? */
    bool ps_value_is_subrange(const ps_value *value);

    /** @brief Get type */
    /** @returns PS_TYPE_UNKNOWN if value is invalid */
    ps_value_type ps_value_get_type(const ps_value *value);

    /** @brief Get base type */
    /** @returns PS_TYPE_UNKNOWN if value is invalid */
    ps_value_type ps_value_get_base(const ps_value *value);

    /** @brief Copy value from "from" to "to"
     *  @returns PS_ERROR_NONE if successful */
    ps_error ps_value_copy(const ps_value *from, ps_value *to, bool range_check);

    /** @brief Set boolean value */
    ps_value *ps_value_set_boolean(ps_value *value, ps_boolean b);

    /** @brief Set char value */
    ps_value *ps_value_set_char(ps_value *value, ps_char c);

    /** @brief Set integer value */
    ps_value *ps_value_set_integer(ps_value *value, ps_integer i);

    /** @brief Set real value */
    ps_value *ps_value_set_real(ps_value *value, ps_real r);

    /** @brief Set string value */
    ps_value *ps_value_set_string(ps_value *value, ps_string *s);

    /** @brief Set unsigned value */
    ps_value *ps_value_set_unsigned(ps_value *value, ps_unsigned u);

    /** @brief Get the name of a value's type
     *  @param value Value to inspect
     *  @returns Type name, or NULL if unavailable */
    char *ps_value_get_type_name(const ps_value *value);

    /** @brief Get a formatted display string for a value
     *  @param value Value to format
     *  @param width Minimum display width
     *  @param precision Display precision
     *  @returns Formatted string, or NULL if unavailable */
    char *ps_value_get_display_string(const ps_value *value, int16_t width, int16_t precision);

    /** @brief Get a debug string describing a value
     *  @param value Value to describe
     *  @returns Debug string, or NULL if unavailable */
    char *ps_value_get_debug_string(const ps_value *value);

    /** @brief Write a debug representation of a value
     *  @param output Stream to write to
     *  @param message Optional message to include
     *  @param value Value to describe */
    void ps_value_debug(FILE *output, const char *message, const ps_value *value);

#ifdef __cplusplus
}
#endif

#endif /* _PS_VALUE_H */
