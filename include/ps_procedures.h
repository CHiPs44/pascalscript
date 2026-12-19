/*
    This file is part of the PascalScript Pascal interpreter.
    SPDX-FileCopyrightText: 2025 Christophe "CHiPs" Petit <chips44@gmail.com>
    SPDX-License-Identifier: LGPL-3.0-or-later
*/

#ifndef _PS_PROCEDURES_H
#define _PS_PROCEDURES_H

#include <stdio.h>

#include "ps_ast.h"
#include "ps_interpreter.h"
#include "ps_symbol_table.h"
#include "ps_value.h"

#ifdef __cplusplus
extern "C"
{
#endif

    bool ps_procedures_init(ps_ast_block *system);

    extern ps_symbol ps_system_procedure_dec;
    extern ps_symbol ps_system_procedure_delete;
    extern ps_symbol ps_system_procedure_inc;
    extern ps_symbol ps_system_procedure_insert;
    extern ps_symbol ps_system_procedure_randomize;
    extern ps_symbol ps_system_procedure_read;
    extern ps_symbol ps_system_procedure_readln;
    extern ps_symbol ps_system_procedure_readstr;
    extern ps_symbol ps_system_procedure_write;
    extern ps_symbol ps_system_procedure_writeln;
    extern ps_symbol ps_system_procedure_writestr;

    /* clang-format off */

    /** @brief Execute system procedure Dec(Variable) */
    bool ps_procedure_dec      (ps_interpreter *interpreter, const ps_ast_variable *variable                                      );
    /** @brief Execute system procedure Inc(Variable) */
    bool ps_procedure_inc      (ps_interpreter *interpreter, const ps_ast_variable *variable                                      );

    /** @brief Execute system procedure Delete(Var String, Index, Count) */
    bool ps_procedure_delete   (ps_interpreter *interpreter, const ps_ast_variable *variable, const ps_value *index,
                                const ps_value *count);
    /** @brief Execute system procedure Insert(Source, Var String, Index) */
    bool ps_procedure_insert   (ps_interpreter *interpreter, const ps_value *source,
                                const ps_ast_variable *variable, const ps_value *index);

    /** @brief Execute system procedure Randomize */
    bool ps_procedure_randomize(ps_interpreter *interpreter, const ps_value *value                                                );

    /** @brief Execute system procedure Read   (F, Value) */
    bool ps_procedure_read     (ps_interpreter *interpreter, FILE *f     , ps_value *value                                        );
    /** @brief Execute system procedure ReadLn (F, Value) */
    bool ps_procedure_readln   (ps_interpreter *interpreter, FILE *f     , ps_value *value                                        );
    /** @brief Execute system procedure ReadStr(S, Value) */
    bool ps_procedure_readstr  (ps_interpreter *interpreter, ps_string *s, ps_value *value                                        );

    /** @brief Execute system procedure Write   (F, Value [: Width [: Precision]]]) */
    bool ps_procedure_write    (ps_interpreter *interpreter, FILE *f     , const ps_value *value, int16_t width, int16_t precision);
    /** @brief Execute system procedure WriteLn (F, Value [: Width [: Precision]]]) */
    bool ps_procedure_writeln  (ps_interpreter *interpreter, FILE *f     , const ps_value *value, int16_t width, int16_t precision);
    /** @brief Execute system procedure WriteStr(S, Value [: Width [: Precision]]]) */
    bool ps_procedure_writestr (ps_interpreter *interpreter, ps_string *s, const ps_value *value, int16_t width, int16_t precision);

    /* clang-format on */

#ifdef __cplusplus
}
#endif

#endif /* _PS_PROCEDURES_H */
