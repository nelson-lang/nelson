/*
 * Copyright (c) 2016-present Allan CORNET (Nelson)
 * This file is part of Nelson.
 * SPDX-License-Identifier: LGPL-3.0-or-later
 */
#ifdef F2C_EMBEDDED
void f2ct_register_cds(void);
void f2ct_register_data(void);
void f2ct_register_equiv(void);
void f2ct_register_error(void);
void f2ct_register_exec(void);
void f2ct_register_expr(void);
void f2ct_register_format(void);
void f2ct_register_formatdata(void);
void f2ct_register_gram(void);
void f2ct_register_init(void);
void f2ct_register_intr(void);
void f2ct_register_io(void);
void f2ct_register_lex(void);
void f2ct_register_main(void);
void f2ct_register_mem(void);
void f2ct_register_misc(void);
void f2ct_register_names(void);
void f2ct_register_niceprintf(void);
void f2ct_register_output(void);
void f2ct_register_p1output(void);
void f2ct_register_parse_args(void);
void f2ct_register_pread(void);
void f2ct_register_proc(void);
void f2ct_register_put(void);
void f2ct_register_putpcc(void);
void f2ct_register_sysdep(void);
void f2ct_register_vax(void);
void f2ct_register_version(void);

void
f2ct_register_all(void)
{
    f2ct_register_cds();
    f2ct_register_data();
    f2ct_register_equiv();
    f2ct_register_error();
    f2ct_register_exec();
    f2ct_register_expr();
    f2ct_register_format();
    f2ct_register_formatdata();
    f2ct_register_gram();
    f2ct_register_init();
    f2ct_register_intr();
    f2ct_register_io();
    f2ct_register_lex();
    f2ct_register_main();
    f2ct_register_mem();
    f2ct_register_misc();
    f2ct_register_names();
    f2ct_register_niceprintf();
    f2ct_register_output();
    f2ct_register_p1output();
    f2ct_register_parse_args();
    f2ct_register_pread();
    f2ct_register_proc();
    f2ct_register_put();
    f2ct_register_putpcc();
    f2ct_register_sysdep();
    f2ct_register_vax();
    f2ct_register_version();
}
#endif /* F2C_EMBEDDED */
