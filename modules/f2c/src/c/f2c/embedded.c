/*
 * Copyright (c) 2016-present Allan CORNET (Nelson)
 * This file is part of Nelson.
 * SPDX-License-Identifier: LGPL-3.0-or-later
 */
/* Runs the f2c translator as a function call (not reentrant). */
#ifdef F2C_EMBEDDED
/* sigaction and sigaltstack are hidden by _POSIX_SOURCE alone */
#ifndef _GNU_SOURCE
#define _GNU_SOURCE
#endif
#ifdef __APPLE__
#define _DARWIN_C_SOURCE
#endif
#include <setjmp.h>
#include <stdarg.h>
#include <stddef.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#ifdef _WIN32
#include <malloc.h>
#include <windows.h>
#else
#include <unistd.h>
#ifndef __EMSCRIPTEN__
#include <pthread.h>
#include <signal.h>
#endif
#endif
#include "embedded_api.h"

int f2ct_main(int argc, char** argv);
void f2ct_register_all(void);
void f2ct_Un_link_all(int cdelete);

/* ---- global variables of the translator ---- */
typedef struct State
{
    void* address;
    size_t size;
    void* initial;
    struct State* next;
} State;
static State* states = NULL;

void
f2ct_state(void* address, size_t size)
{
    State* s;
    for (s = states; s; s = s->next) {
        if (s->address == address) {
            return;
        }
    }
    s = (State*)malloc(sizeof(State));
    if (!s) {
        return;
    }
    s->initial = malloc(size);
    if (!s->initial) {
        free(s);
        return;
    }
    memcpy(s->initial, address, size);
    s->address = address;
    s->size = size;
    s->next = states;
    states = s;
}

static void
restoreStates(void)
{
    State* s;
    for (s = states; s; s = s->next) {
        memcpy(s->address, s->initial, s->size);
    }
}

/* ---- memory of the translator, all freed after a run ---- */
typedef union Block
{
    struct
    {
        union Block* previous;
        union Block* next;
    } link;
    double alignment[2];
} Block;
static Block* blocks = NULL;

static void
addBlock(Block* b)
{
    b->link.previous = NULL;
    b->link.next = blocks;
    if (blocks) {
        blocks->link.previous = b;
    }
    blocks = b;
}

static void
removeBlock(Block* b)
{
    if (b->link.previous) {
        b->link.previous->link.next = b->link.next;
    } else {
        blocks = b->link.next;
    }
    if (b->link.next) {
        b->link.next->link.previous = b->link.previous;
    }
}

void*
f2ct_malloc(size_t size)
{
    Block* b = (Block*)malloc(sizeof(Block) + size);
    if (!b) {
        return NULL;
    }
    addBlock(b);
    return b + 1;
}

void*
f2ct_calloc(size_t count, size_t size)
{
    void* p = f2ct_malloc(count * size);
    if (p) {
        memset(p, 0, count * size);
    }
    return p;
}

void*
f2ct_realloc(void* ptr, size_t size)
{
    Block* b;
    Block* moved;
    if (!ptr) {
        return f2ct_malloc(size);
    }
    b = (Block*)ptr - 1;
    removeBlock(b);
    moved = (Block*)realloc(b, sizeof(Block) + size);
    addBlock(moved ? moved : b);
    return moved ? moved + 1 : NULL;
}

void
f2ct_free(void* ptr)
{
    if (ptr) {
        Block* b = (Block*)ptr - 1;
        removeBlock(b);
        free(b);
    }
}

char*
f2ct_strdup(const char* str)
{
    char* copy = (char*)f2ct_malloc(strlen(str) + 1);
    if (copy) {
        strcpy(copy, str);
    }
    return copy;
}

static void
freeBlocks(void)
{
    while (blocks) {
        Block* next = blocks->link.next;
        free(blocks);
        blocks = next;
    }
}

/* ---- files of the translator, all closed after a run ---- */
#define MAX_FILES 64
static FILE* files[MAX_FILES];

#ifdef _WIN32
/* file names are UTF-8 */
static wchar_t*
toWide(const char* str)
{
    int n = MultiByteToWideChar(CP_UTF8, 0, str, -1, NULL, 0);
    wchar_t* wide = (wchar_t*)malloc(sizeof(wchar_t) * (n > 0 ? n : 1));
    if (wide && MultiByteToWideChar(CP_UTF8, 0, str, -1, wide, n) == 0) {
        wide[0] = L'\0';
    }
    return wide;
}
#endif

static FILE*
openFile(const char* name, const char* mode)
{
#ifdef _WIN32
    wchar_t* wname = toWide(name);
    wchar_t* wmode = toWide(mode);
    FILE* f = (wname && wmode) ? _wfopen(wname, wmode) : NULL;
    free(wname);
    free(wmode);
    return f;
#else
    return fopen(name, mode);
#endif
}

FILE*
f2ct_fopen(const char* name, const char* mode)
{
    int i;
    for (i = 0; i < MAX_FILES; i++) {
        if (!files[i]) {
            files[i] = openFile(name, mode);
            return files[i];
        }
    }
    return NULL;
}

int
f2ct_fclose(FILE* file)
{
    int i;
    for (i = 0; i < MAX_FILES; i++) {
        if (files[i] == file) {
            files[i] = NULL;
            return fclose(file);
        }
    }
    /* unknown or already closed */
    return EOF;
}

int
f2ct_unlink(const char* name)
{
#ifdef _WIN32
    wchar_t* wname = toWide(name);
    int res = wname ? _wremove(wname) : -1;
    free(wname);
    return res;
#else
    return unlink(name);
#endif
}

static void
closeFiles(void)
{
    int i;
    for (i = 0; i < MAX_FILES; i++) {
        if (files[i]) {
            fclose(files[i]);
            files[i] = NULL;
        }
    }
}

/* ---- messages, exit and signals ---- */
static FILE* messages = NULL;
static jmp_buf exitPoint;
static int exitCode = 0;

FILE*
f2ct_stderr(void)
{
    return messages;
}

FILE*
f2ct_stdout(void)
{
    return messages;
}

int
f2ct_printf(const char* format, ...)
{
    int res;
    va_list args;
    va_start(args, format);
    res = vfprintf(messages, format, args);
    va_end(args);
    return res;
}

void
f2ct_exit(int code)
{
    exitCode = code;
    longjmp(exitPoint, 1);
}

/* Nelson keeps its own signal handlers */
void (*f2ct_signal(int sig, void (*handler)(int)))(int)
{
    (void)sig;
    return handler;
}

/* ---- crashes: a fault ends the translation, not Nelson ---- */
typedef void (*Step)(void*);

#if defined(_WIN32)

static int
isFault(DWORD code)
{
    switch (code) {
    case EXCEPTION_ACCESS_VIOLATION:
    case EXCEPTION_ARRAY_BOUNDS_EXCEEDED:
    case EXCEPTION_DATATYPE_MISALIGNMENT:
    case EXCEPTION_FLT_DIVIDE_BY_ZERO:
    case EXCEPTION_FLT_INVALID_OPERATION:
    case EXCEPTION_FLT_OVERFLOW:
    case EXCEPTION_ILLEGAL_INSTRUCTION:
    case EXCEPTION_IN_PAGE_ERROR:
    case EXCEPTION_INT_DIVIDE_BY_ZERO:
    case EXCEPTION_INT_OVERFLOW:
    case EXCEPTION_PRIV_INSTRUCTION:
    case EXCEPTION_STACK_OVERFLOW:
        return 1;
    default:
        return 0;
    }
}

/* returns 0, or the code of the fault */
static unsigned long
runGuarded(Step step, void* data)
{
    unsigned long fault = 0;
    __try {
        step(data);
    } __except (isFault(GetExceptionCode()) ? EXCEPTION_EXECUTE_HANDLER
                                             : EXCEPTION_CONTINUE_SEARCH) {
        fault = GetExceptionCode();
    }
    if (fault == EXCEPTION_STACK_OVERFLOW) {
        /* put the guard page of the stack back */
        _resetstkoflw();
    }
    return fault;
}

#elif !defined(__EMSCRIPTEN__)

static const int faultSignals[] = { SIGSEGV, SIGBUS, SIGFPE, SIGILL };
#define NB_SIGNALS (sizeof(faultSignals) / sizeof(faultSignals[0]))
static struct sigaction previousActions[NB_SIGNALS];
static sigjmp_buf faultPoint;
static pthread_t translatorThread;

static void
onFault(int sig)
{
    size_t i;
    if (pthread_equal(pthread_self(), translatorThread)) {
        siglongjmp(faultPoint, sig);
    }
    /* fault of another thread: give it back to the previous handler */
    for (i = 0; i < NB_SIGNALS; i++) {
        if (faultSignals[i] == sig) {
            sigaction(sig, &previousActions[i], NULL);
        }
    }
}

/* returns 0, or the signal of the fault */
static unsigned long
runGuarded(Step step, void* data)
{
    static char alternateStack[64 * 1024];
    stack_t stack;
    stack_t previousStack;
    struct sigaction action;
    size_t i;
    int fault;
    translatorThread = pthread_self();
    /* a separate stack is needed to handle a stack overflow */
    memset(&stack, 0, sizeof(stack));
    stack.ss_sp = alternateStack;
    stack.ss_size = sizeof(alternateStack);
    sigaltstack(&stack, &previousStack);
    memset(&action, 0, sizeof(action));
    action.sa_handler = onFault;
    action.sa_flags = SA_ONSTACK;
    sigemptyset(&action.sa_mask);
    for (i = 0; i < NB_SIGNALS; i++) {
        sigaction(faultSignals[i], &action, &previousActions[i]);
    }
    fault = sigsetjmp(faultPoint, 1);
    if (fault == 0) {
        step(data);
    }
    for (i = 0; i < NB_SIGNALS; i++) {
        sigaction(faultSignals[i], &previousActions[i], NULL);
    }
    sigaltstack(&previousStack, NULL);
    return (unsigned long)fault;
}

#else

/* WebAssembly traps cannot be caught from inside */
static unsigned long
runGuarded(Step step, void* data)
{
    step(data);
    return 0;
}

#endif

/* ---- translation ---- */
typedef struct Run
{
    int argc;
    char** args;
} Run;

static void
translate(void* data)
{
    Run* run = (Run*)data;
    if (setjmp(exitPoint) == 0) {
        exitCode = f2ct_main(run->argc, run->args);
    }
}

/* removes the temporary files and the incomplete C file */
static void
removeOutputs(void* data)
{
    (void)data;
    f2ct_Un_link_all(1);
}

static void
releaseMemory(void* data)
{
    (void)data;
    freeBlocks();
}

int
f2cTranslate(int argc, char** argv, const char* messagesFile)
{
    static int registered = 0;
    unsigned long fault;
    Run run;
    char** args;
    int i;
    if (!registered) {
        f2ct_register_all();
        registered = 1;
    }
    restoreStates();
    messages = openFile(messagesFile, "w");
    if (!messages) {
        return -1;
    }
    /* the translator may change its arguments */
    args = (char**)f2ct_calloc((size_t)argc + 1, sizeof(char*));
    for (i = 0; args && i < argc; i++) {
        args[i] = f2ct_strdup(argv[i]);
    }
    exitCode = -1;
    if (args) {
        run.argc = argc;
        run.args = args;
        fault = runGuarded(translate, &run);
        closeFiles();
        if (fault) {
            fprintf(messages,
                "f2c internal error (0x%lx): the translator crashed on this file.\n", fault);
            exitCode = -1;
            runGuarded(removeOutputs, NULL);
            closeFiles();
        }
    }
    fclose(messages);
    messages = NULL;
    /* a crash may have damaged the list of blocks */
    runGuarded(releaseMemory, NULL);
    restoreStates();
    return exitCode;
}
#endif /* F2C_EMBEDDED */
