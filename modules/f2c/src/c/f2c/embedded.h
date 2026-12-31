/*
 * Copyright (c) 2016-present Allan CORNET (Nelson)
 * This file is part of Nelson.
 * SPDX-License-Identifier: LGPL-3.0-or-later
 */
/* Lets the f2c translator run many times inside the Nelson process. */
#ifndef F2C_EMBEDDED_H
#define F2C_EMBEDDED_H

#ifndef F2C_EMBEDDED
/* standalone nelson_f2c executable: nothing to do */
#define F2C_STATE(var)
#else

/* system headers must come before the macros below */
#include <ctype.h>
#include <signal.h>
#include <stdarg.h>
#include <stddef.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#ifdef _MSC_VER
#include <io.h>
#include <process.h>
#else
#include <unistd.h>
#endif

#include "embedded_names.h"

/* save the first value of a variable, to restore it before each run */
void f2ct_state(void* address, size_t size);
#define F2C_STATE(var) f2ct_state((void*)&(var), sizeof(var))

void* f2ct_malloc(size_t size);
void* f2ct_calloc(size_t count, size_t size);
void* f2ct_realloc(void* ptr, size_t size);
void f2ct_free(void* ptr);
char* f2ct_strdup(const char* str);
FILE* f2ct_fopen(const char* name, const char* mode);
int f2ct_fclose(FILE* file);
int f2ct_unlink(const char* name);
int f2ct_printf(const char* format, ...);
void f2ct_exit(int code);
void (*f2ct_signal(int sig, void (*handler)(int)))(int);
FILE* f2ct_stderr(void);
FILE* f2ct_stdout(void);

#define main f2ct_main
#define malloc f2ct_malloc
#define calloc f2ct_calloc
#define realloc f2ct_realloc
#define free f2ct_free
#define strdup f2ct_strdup
#define fopen f2ct_fopen
#define fclose f2ct_fclose
#define unlink f2ct_unlink
#define printf f2ct_printf
#define exit f2ct_exit
#define signal f2ct_signal
#undef stderr
#define stderr f2ct_stderr()
#undef stdout
#define stdout f2ct_stdout()

#endif /* F2C_EMBEDDED */
#endif /* F2C_EMBEDDED_H */
