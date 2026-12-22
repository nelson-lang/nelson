// A Bison parser, made by GNU Bison 3.8.2.

// Skeleton implementation for Bison LALR(1) parsers in C++

// Copyright (C) 2002-2015, 2018-2021 Free Software Foundation, Inc.

// This program is free software: you can redistribute it and/or modify
// it under the terms of the GNU General Public License as published by
// the Free Software Foundation, either version 3 of the License, or
// (at your option) any later version.

// This program is distributed in the hope that it will be useful,
// but WITHOUT ANY WARRANTY; without even the implied warranty of
// MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
// GNU General Public License for more details.

// You should have received a copy of the GNU General Public License
// along with this program.  If not, see <https://www.gnu.org/licenses/>.

// As a special NelsonException, you may create a larger work that contains
// part or all of the Bison parser skeleton and distribute that work
// under terms of your choice, so long as that work isn't itself a
// parser generator using the skeleton or a modified version thereof
// as a parser skeleton.  Alternatively, if you modify or redistribute
// the parser skeleton itself, you may (at your option) remove this
// special NelsonException, which will cause the skeleton and the resulting
// Bison output files to be licensed under the GNU General Public
// License without this special NelsonException.

// This special NelsonException was added by the Free Software Foundation in
// version 2.2 of Bison.

// DO NOT RELY ON FEATURES THAT ARE NOT DOCUMENTED in the manual,
// especially those whose name start with YY_ or yy_.  They are
// private implementation details that can be changed or removed.



// First part of user prologue.
#line 14 "modules/interpreter/src/grammar/NelSonParserCpp.yxx"

// clang-format off
//=============================================================================
// Copyright (c) 2016-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
// clang-format off
// Generated C++ parser output is committed as NelSonParserCpp.cpp/.hpp.
//=============================================================================
#include <cstdio>
#include <cstdlib>
#include <cstring>
#include "NelsonParserHelpers.hpp"
#include "AbstractSyntaxTree.hpp"
#include "i18n.hpp"
#include "ErrorID.hpp"
#include "LexerContext.hpp"
#include "ParserInterface.hpp"
#include "AnonymousFunctionText.hpp"
//=============================================================================
#if defined(__GNUC__)
#pragma GCC diagnostic ignored "-Wfree-nonheap-object"
#endif

//=============================================================================
extern int yylex(Nelson::LexerContext& lexerContext);
extern thread_local Nelson::ParseRHS yylval;
namespace Nelson {
  static int yylex(ParserValue* semanticValue, LexerContext& lexerContext);
}
extern int yydebug;
//=============================================================================
namespace Nelson {
  void yyerror(Nelson::LexerContext& lexerContext, Nelson::ParserContext& parserContext, const char* s) {
    return;
  }
}
//=============================================================================
using namespace Nelson;
//=============================================================================

#line 88 "modules/interpreter/src/grammar/NelSonParserCpp.cpp"


#include "NelSonParserCpp.hpp"




#ifndef YY_
# if defined YYENABLE_NLS && YYENABLE_NLS
#  if ENABLE_NLS
#   include <libintl.h> // FIXME: INFRINGES ON USER NAME SPACE.
#   define YY_(msgid) dgettext ("bison-runtime", msgid)
#  endif
# endif
# ifndef YY_
#  define YY_(msgid) msgid
# endif
#endif


// Whether we are compiled with NelsonException support.
#ifndef YY_EXCEPTIONS
# if defined __GNUC__ && !defined __EXCEPTIONS
#  define YY_EXCEPTIONS 0
# else
#  define YY_EXCEPTIONS 1
# endif
#endif



// Enable debugging if requested.
#if YYDEBUG

// A pseudo ostream that takes yydebug_ into account.
# define YYCDEBUG if (yydebug_) (*yycdebug_)

# define YY_SYMBOL_PRINT(Title, Symbol)         \
  do {                                          \
    if (yydebug_)                               \
    {                                           \
      *yycdebug_ << Title << ' ';               \
      yy_print_ (*yycdebug_, Symbol);           \
      *yycdebug_ << '\n';                       \
    }                                           \
  } while (false)

# define YY_REDUCE_PRINT(Rule)          \
  do {                                  \
    if (yydebug_)                       \
      yy_reduce_print_ (Rule);          \
  } while (false)

# define YY_STACK_PRINT()               \
  do {                                  \
    if (yydebug_)                       \
      yy_stack_print_ ();                \
  } while (false)

#else // !YYDEBUG

# define YYCDEBUG if (false) std::cerr
# define YY_SYMBOL_PRINT(Title, Symbol)  YY_USE (Symbol)
# define YY_REDUCE_PRINT(Rule)           static_cast<void> (0)
# define YY_STACK_PRINT()                static_cast<void> (0)

#endif // !YYDEBUG

#define yyerrok         (yyerrstatus_ = 0)
#define yyclearin       (yyla.clear ())

#define YYACCEPT        goto yyacceptlab
#define YYABORT         goto yyabortlab
#define YYERROR         goto yyerrorlab
#define YYRECOVERING()  (!!yyerrstatus_)

#line 5 "modules/interpreter/src/grammar/NelSonParserCpp.yxx"
namespace Nelson {
#line 167 "modules/interpreter/src/grammar/NelSonParserCpp.cpp"

  /// Build a parser object.
  NelSonParser::NelSonParser (LexerContext &lexerContext_yyarg, ParserContext &parserContext_yyarg)
#if YYDEBUG
    : yydebug_ (false),
      yycdebug_ (&std::cerr),
#else
    :
#endif
      lexerContext (lexerContext_yyarg),
      parserContext (parserContext_yyarg)
  {}

  NelSonParser::~NelSonParser ()
  {}

  NelSonParser::syntax_error::~syntax_error () YY_NOEXCEPT YY_NOTHROW
  {}

  /*---------.
  | symbol.  |
  `---------*/

  // basic_symbol.
  template <typename Base>
  NelSonParser::basic_symbol<Base>::basic_symbol (const basic_symbol& that)
    : Base (that)
    , value (that.value)
  {}


  /// Constructor for valueless symbols.
  template <typename Base>
  NelSonParser::basic_symbol<Base>::basic_symbol (typename Base::kind_type t)
    : Base (t)
    , value ()
  {}

  template <typename Base>
  NelSonParser::basic_symbol<Base>::basic_symbol (typename Base::kind_type t, YY_RVREF (value_type) v)
    : Base (t)
    , value (YY_MOVE (v))
  {}


  template <typename Base>
  NelSonParser::symbol_kind_type
  NelSonParser::basic_symbol<Base>::type_get () const YY_NOEXCEPT
  {
    return this->kind ();
  }


  template <typename Base>
  bool
  NelSonParser::basic_symbol<Base>::empty () const YY_NOEXCEPT
  {
    return this->kind () == symbol_kind::S_YYEMPTY;
  }

  template <typename Base>
  void
  NelSonParser::basic_symbol<Base>::move (basic_symbol& s)
  {
    super_type::move (s);
    value = YY_MOVE (s.value);
  }

  // by_kind.
  NelSonParser::by_kind::by_kind () YY_NOEXCEPT
    : kind_ (symbol_kind::S_YYEMPTY)
  {}

#if 201103L <= YY_CPLUSPLUS
  NelSonParser::by_kind::by_kind (by_kind&& that) YY_NOEXCEPT
    : kind_ (that.kind_)
  {
    that.clear ();
  }
#endif

  NelSonParser::by_kind::by_kind (const by_kind& that) YY_NOEXCEPT
    : kind_ (that.kind_)
  {}

  NelSonParser::by_kind::by_kind (token_kind_type t) YY_NOEXCEPT
    : kind_ (yytranslate_ (t))
  {}



  void
  NelSonParser::by_kind::clear () YY_NOEXCEPT
  {
    kind_ = symbol_kind::S_YYEMPTY;
  }

  void
  NelSonParser::by_kind::move (by_kind& that)
  {
    kind_ = that.kind_;
    that.clear ();
  }

  NelSonParser::symbol_kind_type
  NelSonParser::by_kind::kind () const YY_NOEXCEPT
  {
    return kind_;
  }


  NelSonParser::symbol_kind_type
  NelSonParser::by_kind::type_get () const YY_NOEXCEPT
  {
    return this->kind ();
  }



  // by_state.
  NelSonParser::by_state::by_state () YY_NOEXCEPT
    : state (empty_state)
  {}

  NelSonParser::by_state::by_state (const by_state& that) YY_NOEXCEPT
    : state (that.state)
  {}

  void
  NelSonParser::by_state::clear () YY_NOEXCEPT
  {
    state = empty_state;
  }

  void
  NelSonParser::by_state::move (by_state& that)
  {
    state = that.state;
    that.clear ();
  }

  NelSonParser::by_state::by_state (state_type s) YY_NOEXCEPT
    : state (s)
  {}

  NelSonParser::symbol_kind_type
  NelSonParser::by_state::kind () const YY_NOEXCEPT
  {
    if (state == empty_state)
      return symbol_kind::S_YYEMPTY;
    else
      return YY_CAST (symbol_kind_type, yystos_[+state]);
  }

  NelSonParser::stack_symbol_type::stack_symbol_type ()
  {}

  NelSonParser::stack_symbol_type::stack_symbol_type (YY_RVREF (stack_symbol_type) that)
    : super_type (YY_MOVE (that.state), YY_MOVE (that.value))
  {
#if 201103L <= YY_CPLUSPLUS
    // that is emptied.
    that.state = empty_state;
#endif
  }

  NelSonParser::stack_symbol_type::stack_symbol_type (state_type s, YY_MOVE_REF (symbol_type) that)
    : super_type (s, YY_MOVE (that.value))
  {
    // that is emptied.
    that.kind_ = symbol_kind::S_YYEMPTY;
  }

#if YY_CPLUSPLUS < 201103L
  NelSonParser::stack_symbol_type&
  NelSonParser::stack_symbol_type::operator= (const stack_symbol_type& that)
  {
    state = that.state;
    value = that.value;
    return *this;
  }

  NelSonParser::stack_symbol_type&
  NelSonParser::stack_symbol_type::operator= (stack_symbol_type& that)
  {
    state = that.state;
    value = that.value;
    // that is emptied.
    that.state = empty_state;
    return *this;
  }
#endif

  template <typename Base>
  void
  NelSonParser::yy_destroy_ (const char* yymsg, basic_symbol<Base>& yysym) const
  {
    if (yymsg)
      YY_SYMBOL_PRINT (yymsg, yysym);

    // User destructor.
    YY_USE (yysym.kind ());
  }

#if YYDEBUG
  template <typename Base>
  void
  NelSonParser::yy_print_ (std::ostream& yyo, const basic_symbol<Base>& yysym) const
  {
    std::ostream& yyoutput = yyo;
    YY_USE (yyoutput);
    if (yysym.empty ())
      yyo << "empty symbol";
    else
      {
        symbol_kind_type yykind = yysym.kind ();
        yyo << (yykind < YYNTOKENS ? "token" : "nterm")
            << ' ' << yysym.name () << " (";
        YY_USE (yykind);
        yyo << ')';
      }
  }
#endif

  void
  NelSonParser::yypush_ (const char* m, YY_MOVE_REF (stack_symbol_type) sym)
  {
    if (m)
      YY_SYMBOL_PRINT (m, sym);
    yystack_.push (YY_MOVE (sym));
  }

  void
  NelSonParser::yypush_ (const char* m, state_type s, YY_MOVE_REF (symbol_type) sym)
  {
#if 201103L <= YY_CPLUSPLUS
    yypush_ (m, stack_symbol_type (s, std::move (sym)));
#else
    stack_symbol_type ss (s, sym);
    yypush_ (m, ss);
#endif
  }

  void
  NelSonParser::yypop_ (int n) YY_NOEXCEPT
  {
    yystack_.pop (n);
  }

#if YYDEBUG
  std::ostream&
  NelSonParser::debug_stream () const
  {
    return *yycdebug_;
  }

  void
  NelSonParser::set_debug_stream (std::ostream& o)
  {
    yycdebug_ = &o;
  }


  NelSonParser::debug_level_type
  NelSonParser::debug_level () const
  {
    return yydebug_;
  }

  void
  NelSonParser::set_debug_level (debug_level_type l)
  {
    yydebug_ = l;
  }
#endif // YYDEBUG

  NelSonParser::state_type
  NelSonParser::yy_lr_goto_state_ (state_type yystate, int yysym)
  {
    int yyr = yypgoto_[yysym - YYNTOKENS] + yystate;
    if (0 <= yyr && yyr <= yylast_ && yycheck_[yyr] == yystate)
      return yytable_[yyr];
    else
      return yydefgoto_[yysym - YYNTOKENS];
  }

  bool
  NelSonParser::yy_pact_value_is_default_ (int yyvalue) YY_NOEXCEPT
  {
    return yyvalue == yypact_ninf_;
  }

  bool
  NelSonParser::yy_table_value_is_error_ (int yyvalue) YY_NOEXCEPT
  {
    return yyvalue == yytable_ninf_;
  }

  int
  NelSonParser::operator() ()
  {
    return parse ();
  }

  int
  NelSonParser::parse ()
  {
    int yyn;
    /// Length of the RHS of the rule being reduced.
    int yylen = 0;

    // Error handling.
    int yynerrs_ = 0;
    int yyerrstatus_ = 0;

    /// The lookahead symbol.
    symbol_type yyla;

    /// The return value of parse ().
    int yyresult;

#if YY_EXCEPTIONS
    try
#endif // YY_EXCEPTIONS
      {
    YYCDEBUG << "Starting parse\n";


    /* Initialize the stack.  The initial state will be set in
       yynewstate, since the latter expects the semantical and the
       location values to have been already stored, initialize these
       stacks with a primary value.  */
    yystack_.clear ();
    yypush_ (YY_NULLPTR, 0, YY_MOVE (yyla));

  /*-----------------------------------------------.
  | yynewstate -- push a new symbol on the stack.  |
  `-----------------------------------------------*/
  yynewstate:
    YYCDEBUG << "Entering state " << int (yystack_[0].state) << '\n';
    YY_STACK_PRINT ();

    // Accept?
    if (yystack_[0].state == yyfinal_)
      YYACCEPT;

    goto yybackup;


  /*-----------.
  | yybackup.  |
  `-----------*/
  yybackup:
    // Try to take a decision without lookahead.
    yyn = yypact_[+yystack_[0].state];
    if (yy_pact_value_is_default_ (yyn))
      goto yydefault;

    // Read a lookahead token.
    if (yyla.empty ())
      {
        YYCDEBUG << "Reading a token\n";
#if YY_EXCEPTIONS
        try
#endif // YY_EXCEPTIONS
          {
            yyla.kind_ = yytranslate_ (yylex (&yyla.value, lexerContext));
          }
#if YY_EXCEPTIONS
        catch (const syntax_error& yyexc)
          {
            YYCDEBUG << "Caught NelsonException: " << yyexc.what() << '\n';
            error (yyexc);
            goto yyerrlab1;
          }
#endif // YY_EXCEPTIONS
      }
    YY_SYMBOL_PRINT ("Next token is", yyla);

    if (yyla.kind () == symbol_kind::S_YYerror)
    {
      // The scanner already issued an error message, process directly
      // to error recovery.  But do not keep the error token as
      // lookahead, it is too special and may lead us to an endless
      // loop in error recovery. */
      yyla.kind_ = symbol_kind::S_YYUNDEF;
      goto yyerrlab1;
    }

    /* If the proper action on seeing token YYLA.TYPE is to reduce or
       to detect an error, take that action.  */
    yyn += yyla.kind ();
    if (yyn < 0 || yylast_ < yyn || yycheck_[yyn] != yyla.kind ())
      {
        goto yydefault;
      }

    // Reduce or error.
    yyn = yytable_[yyn];
    if (yyn <= 0)
      {
        if (yy_table_value_is_error_ (yyn))
          goto yyerrlab;
        yyn = -yyn;
        goto yyreduce;
      }

    // Count tokens shifted since error; after three, turn off error status.
    if (yyerrstatus_)
      --yyerrstatus_;

    // Shift the lookahead token.
    yypush_ ("Shifting", state_type (yyn), YY_MOVE (yyla));
    goto yynewstate;


  /*-----------------------------------------------------------.
  | yydefault -- do the default action for the current state.  |
  `-----------------------------------------------------------*/
  yydefault:
    yyn = yydefact_[+yystack_[0].state];
    if (yyn == 0)
      goto yyerrlab;
    goto yyreduce;


  /*-----------------------------.
  | yyreduce -- do a reduction.  |
  `-----------------------------*/
  yyreduce:
    yylen = yyr2_[yyn];
    {
      stack_symbol_type yylhs;
      yylhs.state = yy_lr_goto_state_ (yystack_[yylen].state, yyr1_[yyn]);
      /* If YYLEN is nonzero, implement the default value of the
         action: '$$ = $1'.  Otherwise, use the top of the stack.

         Otherwise, the following line sets YYLHS.VALUE to garbage.
         This behavior is undocumented and Bison users should not rely
         upon it.  */
      if (yylen)
        yylhs.value = yystack_[yylen - 1].value;
      else
        yylhs.value = yystack_[0].value;


      // Perform the reduction.
      YY_REDUCE_PRINT (yyn);
#if YY_EXCEPTIONS
      try
#endif // YY_EXCEPTIONS
        {
          switch (yyn)
            {
  case 2: // program: statementList
#line 93 "modules/interpreter/src/grammar/NelSonParserCpp.yxx"
                { setParsedScriptBlock(yystack_[0].value.v.p);}
#line 625 "modules/interpreter/src/grammar/NelSonParserCpp.cpp"
    break;

  case 5: // program: error
#line 95 "modules/interpreter/src/grammar/NelSonParserCpp.yxx"
          {yyxpt(Nelson::resolveMessageTemplate("Nelson:interpreter:statementListFunctionDefinition", "statement list or function definition"));}
#line 631 "modules/interpreter/src/grammar/NelSonParserCpp.cpp"
    break;

  case 6: // functionDef: FUNCTION returnDeclaration IDENT '(' inputArgumentList ')' functionSignatureTerminator statementList
#line 99 "modules/interpreter/src/grammar/NelSonParserCpp.yxx"
                                                                                                         {
   ParseRHS lhsRhs = yystack_[6].value;
   ParseRHS nameRhs = yystack_[5].value;
   ParseRHS rhsRhs = yystack_[3].value;
   ParseRHS codeRhs = yystack_[0].value;
   functionBody(lhsRhs, nameRhs, rhsRhs, codeRhs);
  }
#line 643 "modules/interpreter/src/grammar/NelSonParserCpp.cpp"
    break;

  case 7: // functionDef: FUNCTION IDENT '(' inputArgumentList ')' functionSignatureTerminator statementList
#line 106 "modules/interpreter/src/grammar/NelSonParserCpp.yxx"
                                                                                        {
   ParseRHS lhsRhs;
   lhsRhs.v.p = nullptr;
   ParseRHS nameRhs = yystack_[5].value;
   ParseRHS rhsRhs = yystack_[3].value;
   ParseRHS codeRhs = yystack_[0].value;
   functionBody(lhsRhs, nameRhs, rhsRhs, codeRhs);
   }
#line 656 "modules/interpreter/src/grammar/NelSonParserCpp.cpp"
    break;

  case 8: // functionDef: FUNCTION returnDeclaration IDENT functionSignatureTerminator statementList
#line 114 "modules/interpreter/src/grammar/NelSonParserCpp.yxx"
                                                                                 {
    ParseRHS lhsRhs = yystack_[3].value;
    ParseRHS nameRhs = yystack_[2].value;
    ParseRHS rhsRhs;
    rhsRhs.v.p = nullptr;
    ParseRHS codeRhs = yystack_[0].value;
   functionBody(lhsRhs, nameRhs, rhsRhs, codeRhs);
   }
#line 669 "modules/interpreter/src/grammar/NelSonParserCpp.cpp"
    break;

  case 9: // functionDef: FUNCTION IDENT functionSignatureTerminator statementList
#line 122 "modules/interpreter/src/grammar/NelSonParserCpp.yxx"
                                                               {
    ParseRHS lhsRhs;
    lhsRhs.v.p = nullptr;
    ParseRHS nameRhs = yystack_[2].value;
    ParseRHS rhsRhs;
    rhsRhs.v.p = nullptr;
    ParseRHS codeRhs = yystack_[0].value;
   functionBody(lhsRhs, nameRhs, rhsRhs, codeRhs);
   }
#line 683 "modules/interpreter/src/grammar/NelSonParserCpp.cpp"
    break;

  case 10: // functionDef: FUNCTION returnDeclaration IDENT '(' ')' functionSignatureTerminator statementList
#line 131 "modules/interpreter/src/grammar/NelSonParserCpp.yxx"
                                                                                         {
    ParseRHS lhsRhs = yystack_[5].value;
    ParseRHS nameRhs = yystack_[4].value;
    ParseRHS rhsRhs;
    rhsRhs.v.p = nullptr;
    ParseRHS codeRhs = yystack_[0].value;
   functionBody(lhsRhs, nameRhs, rhsRhs, codeRhs);
   }
#line 696 "modules/interpreter/src/grammar/NelSonParserCpp.cpp"
    break;

  case 11: // functionDef: FUNCTION IDENT '(' ')' functionSignatureTerminator statementList
#line 139 "modules/interpreter/src/grammar/NelSonParserCpp.yxx"
                                                                       {
    ParseRHS lhsRhs;
    lhsRhs.v.p = nullptr;
    ParseRHS nameRhs = yystack_[4].value;
    ParseRHS rhsRhs;
    rhsRhs.v.p = nullptr;
   ParseRHS codeRhs = yystack_[0].value;
   functionBody(lhsRhs, nameRhs, rhsRhs, codeRhs);
   }
#line 710 "modules/interpreter/src/grammar/NelSonParserCpp.cpp"
    break;

  case 12: // functionDef: FUNCTION returnDeclaration IDENT '(' inputArgumentList ')' functionSignatureTerminator emptyFunctionBody
#line 148 "modules/interpreter/src/grammar/NelSonParserCpp.yxx"
                                                                                                               {
   ParseRHS lhsRhs = yystack_[6].value;
   ParseRHS nameRhs = yystack_[5].value;
   ParseRHS rhsRhs = yystack_[3].value;
   ParseRHS codeRhs = yystack_[0].value;
   functionBody(lhsRhs, nameRhs, rhsRhs, codeRhs);
   YYACCEPT;
  }
#line 723 "modules/interpreter/src/grammar/NelSonParserCpp.cpp"
    break;

  case 13: // functionDef: FUNCTION IDENT '(' inputArgumentList ')' functionSignatureTerminator emptyFunctionBody
#line 156 "modules/interpreter/src/grammar/NelSonParserCpp.yxx"
                                                                                            {
   ParseRHS lhsRhs;
   lhsRhs.v.p = nullptr;
   ParseRHS nameRhs = yystack_[5].value;
   ParseRHS rhsRhs = yystack_[3].value;
   ParseRHS codeRhs = yystack_[0].value;
   functionBody(lhsRhs, nameRhs, rhsRhs, codeRhs);
   YYACCEPT;
   }
#line 737 "modules/interpreter/src/grammar/NelSonParserCpp.cpp"
    break;

  case 14: // functionDef: FUNCTION returnDeclaration IDENT '(' inputArgumentList ')' emptyFunctionBody
#line 165 "modules/interpreter/src/grammar/NelSonParserCpp.yxx"
                                                                                   {
   ParseRHS lhsRhs = yystack_[5].value;
   ParseRHS nameRhs = yystack_[4].value;
   ParseRHS rhsRhs = yystack_[2].value;
   ParseRHS codeRhs = yystack_[0].value;
   functionBody(lhsRhs, nameRhs, rhsRhs, codeRhs);
   YYACCEPT;
  }
#line 750 "modules/interpreter/src/grammar/NelSonParserCpp.cpp"
    break;

  case 15: // functionDef: FUNCTION IDENT '(' inputArgumentList ')' emptyFunctionBody
#line 173 "modules/interpreter/src/grammar/NelSonParserCpp.yxx"
                                                                {
   ParseRHS lhsRhs;
   lhsRhs.v.p = nullptr;
   ParseRHS nameRhs = yystack_[4].value;
   ParseRHS rhsRhs = yystack_[2].value;
   ParseRHS codeRhs = yystack_[0].value;
   functionBody(lhsRhs, nameRhs, rhsRhs, codeRhs);
   YYACCEPT;
   }
#line 764 "modules/interpreter/src/grammar/NelSonParserCpp.cpp"
    break;

  case 16: // functionDef: FUNCTION error
#line 182 "modules/interpreter/src/grammar/NelSonParserCpp.yxx"
                     {yyxpt(Nelson::resolveMessageTemplate("Nelson:interpreter:legalFunctionNameReturn", "legal function name or return declaration after 'function'"), yystack_[1].value);}
#line 770 "modules/interpreter/src/grammar/NelSonParserCpp.cpp"
    break;

  case 17: // functionDef: FUNCTION IDENT error
#line 183 "modules/interpreter/src/grammar/NelSonParserCpp.yxx"
                           {yyxpt(Nelson::resolveMessageTemplate("Nelson:interpreter:listStatementListAfter", "argument list or statement list after identifier '") + yystack_[1].value.v.p->text.c_str() + "'",yystack_[1].value);}
#line 776 "modules/interpreter/src/grammar/NelSonParserCpp.cpp"
    break;

  case 18: // functionDef: FUNCTION IDENT '(' error
#line 184 "modules/interpreter/src/grammar/NelSonParserCpp.yxx"
                                {yyxpt(Nelson::resolveMessageTemplate("Nelson:interpreter:possiblyEmptyListAfter", "(possibly empty) argument list after '('"),yystack_[1].value);}
#line 782 "modules/interpreter/src/grammar/NelSonParserCpp.cpp"
    break;

  case 19: // functionDef: FUNCTION IDENT '(' inputArgumentList ')' error
#line 185 "modules/interpreter/src/grammar/NelSonParserCpp.yxx"
                                                     {yyxpt(Nelson::resolveMessageTemplate("Nelson:interpreter:statementListAfter", "statement list after ')'"),yystack_[1].value);}
#line 788 "modules/interpreter/src/grammar/NelSonParserCpp.cpp"
    break;

  case 20: // functionDef: FUNCTION returnDeclaration error
#line 186 "modules/interpreter/src/grammar/NelSonParserCpp.yxx"
                                        {yyxpt(Nelson::resolveMessageTemplate("Nelson:interpreter:functionNameFunctionDeclared", "function name for function declared"),yystack_[2].value);}
#line 794 "modules/interpreter/src/grammar/NelSonParserCpp.cpp"
    break;

  case 21: // functionDef: FUNCTION returnDeclaration IDENT error
#line 187 "modules/interpreter/src/grammar/NelSonParserCpp.yxx"
                                             {yyxpt(Nelson::resolveMessageTemplate("Nelson:interpreter:listStatementListFollowing", "argument list or statement list following function name :") + yystack_[1].value.v.p->text.c_str(), yystack_[1].value);}
#line 800 "modules/interpreter/src/grammar/NelSonParserCpp.cpp"
    break;

  case 22: // functionDef: FUNCTION returnDeclaration IDENT '(' error
#line 188 "modules/interpreter/src/grammar/NelSonParserCpp.yxx"
                                                  {yyxpt(Nelson::resolveMessageTemplate("Nelson:interpreter:possiblyEmptyListAfter", "(possibly empty) argument list after '('"),yystack_[1].value);}
#line 806 "modules/interpreter/src/grammar/NelSonParserCpp.cpp"
    break;

  case 23: // functionDef: FUNCTION returnDeclaration IDENT '(' inputArgumentList ')' error
#line 189 "modules/interpreter/src/grammar/NelSonParserCpp.yxx"
                                                                       {yyxpt(Nelson::resolveMessageTemplate("Nelson:interpreter:statementListAfter", "statement list after ')'"),yystack_[1].value);}
#line 812 "modules/interpreter/src/grammar/NelSonParserCpp.cpp"
    break;

  case 28: // emptyFunctionBody: $end
#line 206 "modules/interpreter/src/grammar/NelSonParserCpp.yxx"
        {
    AbstractSyntaxTreePtr emptyStatement = AbstractSyntaxTree::createNode(null_node, "", -1);
    yylhs.value.v.p = AbstractSyntaxTree::createNode(OP_BLOCK, emptyStatement, -1);
  }
#line 821 "modules/interpreter/src/grammar/NelSonParserCpp.cpp"
    break;

  case 29: // returnDeclaration: VARARGOUT '='
#line 213 "modules/interpreter/src/grammar/NelSonParserCpp.yxx"
                {yylhs.value.v.p = yystack_[1].value.v.p;}
#line 827 "modules/interpreter/src/grammar/NelSonParserCpp.cpp"
    break;

  case 30: // returnDeclaration: IDENT '='
#line 214 "modules/interpreter/src/grammar/NelSonParserCpp.yxx"
              {yylhs.value.v.p = yystack_[1].value.v.p;}
#line 833 "modules/interpreter/src/grammar/NelSonParserCpp.cpp"
    break;

  case 31: // returnDeclaration: '[' argumentList ']' '='
#line 215 "modules/interpreter/src/grammar/NelSonParserCpp.yxx"
                             {yylhs.value.v.p = yystack_[2].value.v.p;}
#line 839 "modules/interpreter/src/grammar/NelSonParserCpp.cpp"
    break;

  case 32: // returnDeclaration: '[' ']' '='
#line 216 "modules/interpreter/src/grammar/NelSonParserCpp.yxx"
                {yylhs.value.v.p = nullptr;}
#line 845 "modules/interpreter/src/grammar/NelSonParserCpp.cpp"
    break;

  case 33: // returnDeclaration: IDENT error
#line 217 "modules/interpreter/src/grammar/NelSonParserCpp.yxx"
                {yyxpt(Nelson::resolveMessageTemplate("Nelson:interpreter:symbolAfterIdentifierReturn", "an '=' symbol after identifier in return declaration"),yystack_[1].value);}
#line 851 "modules/interpreter/src/grammar/NelSonParserCpp.cpp"
    break;

  case 34: // returnDeclaration: '[' error
#line 218 "modules/interpreter/src/grammar/NelSonParserCpp.yxx"
              {yyxpt(Nelson::resolveMessageTemplate("Nelson:interpreter:validListReturnReturn", "a valid list of return arguments in return declaration"),yystack_[1].value);}
#line 857 "modules/interpreter/src/grammar/NelSonParserCpp.cpp"
    break;

  case 35: // returnDeclaration: '[' argumentList error
#line 219 "modules/interpreter/src/grammar/NelSonParserCpp.yxx"
                           {yyxpt(Nelson::resolveMessageTemplate("Nelson:interpreter:matchingReturnDeclaration", "matching ']' in return declaration for '['"),yystack_[2].value);}
#line 863 "modules/interpreter/src/grammar/NelSonParserCpp.cpp"
    break;

  case 36: // returnDeclaration: '[' argumentList ']' error
#line 220 "modules/interpreter/src/grammar/NelSonParserCpp.yxx"
                               {yyxpt(Nelson::resolveMessageTemplate("Nelson:interpreter:symbolAfterReturnDeclaration", "an '=' symbol after return declaration"),yystack_[1].value);}
#line 869 "modules/interpreter/src/grammar/NelSonParserCpp.cpp"
    break;

  case 37: // argumentList: argument
#line 224 "modules/interpreter/src/grammar/NelSonParserCpp.yxx"
           {yylhs.value = yystack_[0].value; yylhs.value.last = nullptr;}
#line 875 "modules/interpreter/src/grammar/NelSonParserCpp.cpp"
    break;

  case 38: // argumentList: argumentList columnSep argument
#line 225 "modules/interpreter/src/grammar/NelSonParserCpp.yxx"
                                    {yylhs.value = yystack_[2].value; appendChild(yylhs.value, yystack_[0].value.v.p);}
#line 881 "modules/interpreter/src/grammar/NelSonParserCpp.cpp"
    break;

  case 40: // inputArgumentList: inputArgument
#line 233 "modules/interpreter/src/grammar/NelSonParserCpp.yxx"
                {yylhs.value = yystack_[0].value; yylhs.value.last = nullptr;}
#line 887 "modules/interpreter/src/grammar/NelSonParserCpp.cpp"
    break;

  case 41: // inputArgumentList: inputArgumentList columnSep inputArgument
#line 234 "modules/interpreter/src/grammar/NelSonParserCpp.yxx"
                                              {yylhs.value = yystack_[2].value; appendChild(yylhs.value, yystack_[0].value.v.p);}
#line 893 "modules/interpreter/src/grammar/NelSonParserCpp.cpp"
    break;

  case 43: // inputArgument: '~'
#line 239 "modules/interpreter/src/grammar/NelSonParserCpp.yxx"
        {yylhs.value.v.p = AbstractSyntaxTree::createNode(id_node, "~", yystack_[0].value.v.i);}
#line 899 "modules/interpreter/src/grammar/NelSonParserCpp.cpp"
    break;

  case 44: // statementList: statement
#line 243 "modules/interpreter/src/grammar/NelSonParserCpp.yxx"
            {yylhs.value.v.p = AbstractSyntaxTree::createNode(OP_BLOCK,yystack_[0].value.v.p,yystack_[0].value.v.p->getContext()); yylhs.value.last = yystack_[0].value.v.p;}
#line 905 "modules/interpreter/src/grammar/NelSonParserCpp.cpp"
    break;

  case 45: // statementList: statementList statement
#line 244 "modules/interpreter/src/grammar/NelSonParserCpp.yxx"
                          {yylhs.value = yystack_[1].value; appendChild(yylhs.value, yystack_[0].value.v.p);}
#line 911 "modules/interpreter/src/grammar/NelSonParserCpp.cpp"
    break;

  case 46: // statement: statementType ENDQSTMNT
#line 248 "modules/interpreter/src/grammar/NelSonParserCpp.yxx"
                          {
      yylhs.value.v.p = AbstractSyntaxTree::createNode(OP_QSTATEMENT,NULL,yystack_[0].value.v.i);
      yylhs.value.v.p->down = yystack_[1].value.v.p;
  }
#line 920 "modules/interpreter/src/grammar/NelSonParserCpp.cpp"
    break;

  case 47: // statement: statementType ENDSTMNT
#line 252 "modules/interpreter/src/grammar/NelSonParserCpp.yxx"
                           {
     yylhs.value.v.p = AbstractSyntaxTree::createNode(OP_RSTATEMENT,NULL,yystack_[0].value.v.i);
     yylhs.value.v.p->down = yystack_[1].value.v.p;
  }
#line 929 "modules/interpreter/src/grammar/NelSonParserCpp.cpp"
    break;

  case 48: // statement: statementType columnSep
#line 256 "modules/interpreter/src/grammar/NelSonParserCpp.yxx"
                            {
    yylhs.value.v.p = AbstractSyntaxTree::createNode(OP_RSTATEMENT,NULL,yystack_[0].value.v.i);
    yylhs.value.v.p->down = yystack_[1].value.v.p;
  }
#line 938 "modules/interpreter/src/grammar/NelSonParserCpp.cpp"
    break;

  case 51: // statementType: %empty
#line 265 "modules/interpreter/src/grammar/NelSonParserCpp.yxx"
    {yylhs.value.v.p = AbstractSyntaxTree::createNode(null_node,"",-1);}
#line 944 "modules/interpreter/src/grammar/NelSonParserCpp.cpp"
    break;

  case 66: // argumentsStatement: ARGUMENTS
#line 283 "modules/interpreter/src/grammar/NelSonParserCpp.yxx"
            {yylhs.value.v.p = AbstractSyntaxTree::createNode(OP_ARGUMENTS, yystack_[0].value.v.p, yystack_[0].value.v.p->getContext());}
#line 950 "modules/interpreter/src/grammar/NelSonParserCpp.cpp"
    break;

  case 67: // functionTerminatorStatement: ENDFUNCTION
#line 287 "modules/interpreter/src/grammar/NelSonParserCpp.yxx"
              {yylhs.value.v.p = AbstractSyntaxTree::createNode(reserved_node, NLS_KEYWORD_RETURN, yystack_[0].value.v.p->getContext());}
#line 956 "modules/interpreter/src/grammar/NelSonParserCpp.cpp"
    break;

  case 68: // specialSyntaxStatement: SPECIALCALL
#line 290 "modules/interpreter/src/grammar/NelSonParserCpp.yxx"
              {yylhs.value.v.p = AbstractSyntaxTree::createNode(OP_SCALL,yystack_[0].value.v.p,yystack_[0].value.v.p->getContext());}
#line 962 "modules/interpreter/src/grammar/NelSonParserCpp.cpp"
    break;

  case 69: // specialSyntaxStatement: IDENT NUMERIC
#line 291 "modules/interpreter/src/grammar/NelSonParserCpp.yxx"
                  {yylhs.value.v.p = AbstractSyntaxTree::createNode(OP_SCALL,yystack_[1].value.v.p,yystack_[0].value.v.p,yystack_[1].value.v.p->getContext());}
#line 968 "modules/interpreter/src/grammar/NelSonParserCpp.cpp"
    break;

  case 70: // specialSyntaxStatement: STRING STRING
#line 292 "modules/interpreter/src/grammar/NelSonParserCpp.yxx"
                  {yylhs.value.v.p = AbstractSyntaxTree::createNode(OP_SCALL,yystack_[1].value.v.p,yystack_[0].value.v.p,yystack_[1].value.v.p->getContext());}
#line 974 "modules/interpreter/src/grammar/NelSonParserCpp.cpp"
    break;

  case 71: // specialSyntaxStatement: CHARACTER CHARACTER
#line 293 "modules/interpreter/src/grammar/NelSonParserCpp.yxx"
                        {yylhs.value.v.p = AbstractSyntaxTree::createNode(OP_SCALL,yystack_[1].value.v.p,yystack_[0].value.v.p,yystack_[1].value.v.p->getContext());}
#line 980 "modules/interpreter/src/grammar/NelSonParserCpp.cpp"
    break;

  case 72: // specialSyntaxStatement: IDENT STRING
#line 294 "modules/interpreter/src/grammar/NelSonParserCpp.yxx"
                 {yylhs.value.v.p = AbstractSyntaxTree::createNode(OP_SCALL,yystack_[1].value.v.p,yystack_[0].value.v.p,yystack_[1].value.v.p->getContext());}
#line 986 "modules/interpreter/src/grammar/NelSonParserCpp.cpp"
    break;

  case 73: // specialSyntaxStatement: IDENT CHARACTER
#line 295 "modules/interpreter/src/grammar/NelSonParserCpp.yxx"
                    {yylhs.value.v.p = AbstractSyntaxTree::createNode(OP_SCALL,yystack_[1].value.v.p,yystack_[0].value.v.p,yystack_[1].value.v.p->getContext());}
#line 992 "modules/interpreter/src/grammar/NelSonParserCpp.cpp"
    break;

  case 74: // specialSyntaxStatement: IDENT IDENT
#line 296 "modules/interpreter/src/grammar/NelSonParserCpp.yxx"
                {yylhs.value.v.p = AbstractSyntaxTree::createNode(OP_SCALL,yystack_[1].value.v.p,yystack_[0].value.v.p,yystack_[1].value.v.p->getContext()); }
#line 998 "modules/interpreter/src/grammar/NelSonParserCpp.cpp"
    break;

  case 75: // specialSyntaxStatement: specialSyntaxStatement STRING
#line 297 "modules/interpreter/src/grammar/NelSonParserCpp.yxx"
                                  {yylhs.value = yystack_[1].value; appendChild(yylhs.value, yystack_[0].value.v.p);}
#line 1004 "modules/interpreter/src/grammar/NelSonParserCpp.cpp"
    break;

  case 76: // specialSyntaxStatement: specialSyntaxStatement CHARACTER
#line 298 "modules/interpreter/src/grammar/NelSonParserCpp.yxx"
                                     {yylhs.value = yystack_[1].value; appendChild(yylhs.value, yystack_[0].value.v.p);}
#line 1010 "modules/interpreter/src/grammar/NelSonParserCpp.cpp"
    break;

  case 77: // specialSyntaxStatement: specialSyntaxStatement IDENT
#line 299 "modules/interpreter/src/grammar/NelSonParserCpp.yxx"
                                 {yylhs.value = yystack_[1].value; appendChild(yylhs.value, yystack_[0].value.v.p);}
#line 1016 "modules/interpreter/src/grammar/NelSonParserCpp.cpp"
    break;

  case 78: // specialSyntaxStatement: specialSyntaxStatement NUMERIC
#line 300 "modules/interpreter/src/grammar/NelSonParserCpp.yxx"
                                   {yylhs.value = yystack_[1].value; appendChild(yylhs.value, yystack_[0].value.v.p);}
#line 1022 "modules/interpreter/src/grammar/NelSonParserCpp.cpp"
    break;

  case 83: // tryStatement: TRY statementList optionalCatch END
#line 319 "modules/interpreter/src/grammar/NelSonParserCpp.yxx"
  {
    yylhs.value.v.p = yystack_[3].value.v.p;
    yylhs.value.v.p->addChild(yystack_[2].value.v.p);
    if (yystack_[1].value.v.p != nullptr) yylhs.value.v.p->addChild(yystack_[1].value.v.p);
  }
#line 1032 "modules/interpreter/src/grammar/NelSonParserCpp.cpp"
    break;

  case 84: // tryStatement: TRY statementList optionalCatch error
#line 325 "modules/interpreter/src/grammar/NelSonParserCpp.yxx"
  {yyxpt(formatI18nMessage(Nelson::resolveMessageTemplate("Nelson:interpreter:matchingEndClauseFrom", "matching 'end' to '%s' clause from line %s"), "try", decodeline(yystack_[3].value)),yystack_[0].value);}
#line 1038 "modules/interpreter/src/grammar/NelSonParserCpp.cpp"
    break;

  case 85: // optionalCatch: CATCH IDENT newLine statementList
#line 329 "modules/interpreter/src/grammar/NelSonParserCpp.yxx"
                                    {
    yylhs.value.v.p = yystack_[2].value.v.p;
    yylhs.value.v.p->addChild(yystack_[0].value.v.p);
  }
#line 1047 "modules/interpreter/src/grammar/NelSonParserCpp.cpp"
    break;

  case 86: // optionalCatch: CATCH IDENT newLine
#line 333 "modules/interpreter/src/grammar/NelSonParserCpp.yxx"
                        {
    // empty catch body: give the identifier node the same block-shaped child as usual
    yylhs.value.v.p = yystack_[1].value.v.p;
    AbstractSyntaxTreePtr emptyStatement = AbstractSyntaxTree::createNode(OP_QSTATEMENT, NULL, yystack_[0].value.v.i);
    emptyStatement->down = AbstractSyntaxTree::createNode(null_node, "", -1);
    yylhs.value.v.p->addChild(AbstractSyntaxTree::createNode(OP_BLOCK, emptyStatement, emptyStatement->getContext()));
  }
#line 1059 "modules/interpreter/src/grammar/NelSonParserCpp.cpp"
    break;

  case 87: // optionalCatch: CATCH statementList
#line 340 "modules/interpreter/src/grammar/NelSonParserCpp.yxx"
                        {yylhs.value.v.p = yystack_[0].value.v.p;}
#line 1065 "modules/interpreter/src/grammar/NelSonParserCpp.cpp"
    break;

  case 88: // optionalCatch: %empty
#line 341 "modules/interpreter/src/grammar/NelSonParserCpp.yxx"
    {yylhs.value.v.p = nullptr;}
#line 1071 "modules/interpreter/src/grammar/NelSonParserCpp.cpp"
    break;

  case 89: // switchStatement: SWITCH expr switchExprTerminator caseBlock otherwiseClause END
#line 345 "modules/interpreter/src/grammar/NelSonParserCpp.yxx"
                                                                  {
    yylhs.value.v.p = yystack_[5].value.v.p;
    yylhs.value.v.p->addChild(yystack_[4].value.v.p);
    if (yystack_[2].value.v.p != nullptr) yylhs.value.v.p->addChild(yystack_[2].value.v.p);
    if (yystack_[1].value.v.p != nullptr) yylhs.value.v.p->addChild(yystack_[1].value.v.p);
  }
#line 1082 "modules/interpreter/src/grammar/NelSonParserCpp.cpp"
    break;

  case 90: // switchStatement: SWITCH expr switchExprTerminator caseBlock otherwiseClause error
#line 351 "modules/interpreter/src/grammar/NelSonParserCpp.yxx"
                                                                      {
    yyxpt(formatI18nMessage(Nelson::resolveMessageTemplate("Nelson:interpreter:matchingEndClauseFrom", "matching 'end' to '%s' clause from line %s"), "switch", decodeline(yystack_[5].value)),yystack_[0].value);
  }
#line 1090 "modules/interpreter/src/grammar/NelSonParserCpp.cpp"
    break;

  case 99: // caseBlock: %empty
#line 380 "modules/interpreter/src/grammar/NelSonParserCpp.yxx"
  {yylhs.value.v.p = nullptr;}
#line 1096 "modules/interpreter/src/grammar/NelSonParserCpp.cpp"
    break;

  case 101: // caseList: caseStatement
#line 385 "modules/interpreter/src/grammar/NelSonParserCpp.yxx"
                {
    yylhs.value.v.p = AbstractSyntaxTree::createNode(OP_CASEBLOCK,yystack_[0].value.v.p,yystack_[0].value.v.p->getContext());
    yylhs.value.last = yystack_[0].value.v.p;
  }
#line 1105 "modules/interpreter/src/grammar/NelSonParserCpp.cpp"
    break;

  case 102: // caseList: caseList caseStatement
#line 389 "modules/interpreter/src/grammar/NelSonParserCpp.yxx"
                           {
    yylhs.value = yystack_[1].value; appendChild(yylhs.value, yystack_[0].value.v.p);
  }
#line 1113 "modules/interpreter/src/grammar/NelSonParserCpp.cpp"
    break;

  case 103: // caseStatement: CASE expr optionalEndStatement statementList
#line 395 "modules/interpreter/src/grammar/NelSonParserCpp.yxx"
                                               {
    yylhs.value.v.p = yystack_[3].value.v.p; yylhs.value.v.p->addChild(yystack_[2].value.v.p); yylhs.value.v.p->addChild(yystack_[0].value.v.p);
  }
#line 1121 "modules/interpreter/src/grammar/NelSonParserCpp.cpp"
    break;

  case 104: // caseStatement: CASE expr optionalEndStatement
#line 398 "modules/interpreter/src/grammar/NelSonParserCpp.yxx"
                                   {
    yylhs.value.v.p = yystack_[2].value.v.p; yylhs.value.v.p->addChild(yystack_[1].value.v.p);
  }
#line 1129 "modules/interpreter/src/grammar/NelSonParserCpp.cpp"
    break;

  case 105: // otherwiseClause: OTHERWISE statementList
#line 404 "modules/interpreter/src/grammar/NelSonParserCpp.yxx"
                          {
    yylhs.value.v.p = yystack_[0].value.v.p;
  }
#line 1137 "modules/interpreter/src/grammar/NelSonParserCpp.cpp"
    break;

  case 106: // otherwiseClause: OTHERWISE
#line 407 "modules/interpreter/src/grammar/NelSonParserCpp.yxx"
              {
    yylhs.value.v.p = nullptr;
  }
#line 1145 "modules/interpreter/src/grammar/NelSonParserCpp.cpp"
    break;

  case 107: // otherwiseClause: %empty
#line 410 "modules/interpreter/src/grammar/NelSonParserCpp.yxx"
    {
    yylhs.value.v.p = nullptr;
  }
#line 1153 "modules/interpreter/src/grammar/NelSonParserCpp.cpp"
    break;

  case 108: // forStatement: FOR forIndexExpression optionalEndStatement END
#line 416 "modules/interpreter/src/grammar/NelSonParserCpp.yxx"
                                                  {
   yylhs.value.v.p = yystack_[3].value.v.p;
   yylhs.value.v.p->addChild(yystack_[2].value.v.p);
  }
#line 1162 "modules/interpreter/src/grammar/NelSonParserCpp.cpp"
    break;

  case 109: // forStatement: FOR forIndexExpression optionalEndStatement statementList END
#line 420 "modules/interpreter/src/grammar/NelSonParserCpp.yxx"
                                                                  {
    yylhs.value.v.p = yystack_[4].value.v.p;
    yylhs.value.v.p->addChild(yystack_[3].value.v.p);
    yylhs.value.v.p->addChild(yystack_[1].value.v.p);
  }
#line 1172 "modules/interpreter/src/grammar/NelSonParserCpp.cpp"
    break;

  case 110: // forStatement: FOR forIndexExpression optionalEndStatement statementList error
#line 426 "modules/interpreter/src/grammar/NelSonParserCpp.yxx"
           {yyxpt(formatI18nMessage(Nelson::resolveMessageTemplate("Nelson:interpreter:endMatchStatementFrom", "'end' to match '%s' statement from line %s"), "for", decodeline(yystack_[4].value)),yystack_[0].value);}
#line 1178 "modules/interpreter/src/grammar/NelSonParserCpp.cpp"
    break;

  case 111: // forIndexExpression: '(' IDENT '=' expr ')'
#line 430 "modules/interpreter/src/grammar/NelSonParserCpp.yxx"
                         {yylhs.value.v.p = yystack_[3].value.v.p; yylhs.value.v.p->addChild(yystack_[1].value.v.p);}
#line 1184 "modules/interpreter/src/grammar/NelSonParserCpp.cpp"
    break;

  case 112: // forIndexExpression: IDENT '=' expr
#line 431 "modules/interpreter/src/grammar/NelSonParserCpp.yxx"
                   {yylhs.value.v.p = yystack_[2].value.v.p; yylhs.value.v.p->addChild(yystack_[0].value.v.p);}
#line 1190 "modules/interpreter/src/grammar/NelSonParserCpp.cpp"
    break;

  case 113: // forIndexExpression: IDENT
#line 432 "modules/interpreter/src/grammar/NelSonParserCpp.yxx"
          {yylhs.value.v.p = yystack_[0].value.v.p;
        yylhs.value.v.p->addChild(AbstractSyntaxTree::createNode(OP_RHS, AbstractSyntaxTree::createNode(id_node,yystack_[0].value.v.p->text.c_str(), yystack_[0].value.v.p->getContext()),yystack_[0].value.v.p->getContext())); }
#line 1197 "modules/interpreter/src/grammar/NelSonParserCpp.cpp"
    break;

  case 114: // forIndexExpression: '(' IDENT '=' expr error
#line 434 "modules/interpreter/src/grammar/NelSonParserCpp.yxx"
                             {yyxpt(Nelson::resolveMessageTemplate("Nelson:interpreter:matchingRightParenthesis", "matching right parenthesis"),yystack_[4].value);}
#line 1203 "modules/interpreter/src/grammar/NelSonParserCpp.cpp"
    break;

  case 115: // forIndexExpression: '(' IDENT '=' error
#line 435 "modules/interpreter/src/grammar/NelSonParserCpp.yxx"
                        {yyxpt(Nelson::resolveMessageTemplate("Nelson:interpreter:indexingExpression", "indexing expression"),yystack_[1].value);}
#line 1209 "modules/interpreter/src/grammar/NelSonParserCpp.cpp"
    break;

  case 116: // forIndexExpression: '(' IDENT error
#line 436 "modules/interpreter/src/grammar/NelSonParserCpp.yxx"
                    {yyxpt(Nelson::resolveMessageTemplate("Nelson:interpreter:equalsOperatorAfterLoop", "equals operator after loop index"),yystack_[1].value);}
#line 1215 "modules/interpreter/src/grammar/NelSonParserCpp.cpp"
    break;

  case 117: // forIndexExpression: '(' error
#line 437 "modules/interpreter/src/grammar/NelSonParserCpp.yxx"
              {yyxpt(Nelson::resolveMessageTemplate("Nelson:interpreter:identifierThatLoopVariable", "identifier that is the loop variable"),yystack_[1].value);}
#line 1221 "modules/interpreter/src/grammar/NelSonParserCpp.cpp"
    break;

  case 118: // forIndexExpression: IDENT '=' error
#line 438 "modules/interpreter/src/grammar/NelSonParserCpp.yxx"
                    {yyxpt(Nelson::resolveMessageTemplate("Nelson:interpreter:indexingExpression", "indexing expression"),yystack_[1].value);}
#line 1227 "modules/interpreter/src/grammar/NelSonParserCpp.cpp"
    break;

  case 119: // forIndexExpression: error
#line 439 "modules/interpreter/src/grammar/NelSonParserCpp.yxx"
          {yyxpt(Nelson::resolveMessageTemplate("Nelson:interpreter:identifierAssignmentIdExpr", "identifier or assignment (id = expr) after 'for' "));}
#line 1233 "modules/interpreter/src/grammar/NelSonParserCpp.cpp"
    break;

  case 120: // whileStatement: WHILE expr optionalEndStatement END
#line 443 "modules/interpreter/src/grammar/NelSonParserCpp.yxx"
                                      {
    yylhs.value.v.p = yystack_[3].value.v.p;
    yylhs.value.v.p->addChild(yystack_[2].value.v.p);
  }
#line 1242 "modules/interpreter/src/grammar/NelSonParserCpp.cpp"
    break;

  case 121: // whileStatement: WHILE expr optionalEndStatement statementList END
#line 447 "modules/interpreter/src/grammar/NelSonParserCpp.yxx"
                                                      {
    yylhs.value.v.p = yystack_[4].value.v.p;
    yylhs.value.v.p->addChild(yystack_[3].value.v.p);
    yylhs.value.v.p->addChild(yystack_[1].value.v.p);
  }
#line 1252 "modules/interpreter/src/grammar/NelSonParserCpp.cpp"
    break;

  case 122: // whileStatement: WHILE error
#line 452 "modules/interpreter/src/grammar/NelSonParserCpp.yxx"
                {yyxpt(Nelson::resolveMessageTemplate("Nelson:interpreter:testExpressionAfterWhile", "test expression after 'while'"),yystack_[1].value);}
#line 1258 "modules/interpreter/src/grammar/NelSonParserCpp.cpp"
    break;

  case 123: // whileStatement: WHILE expr optionalEndStatement statementList error
#line 453 "modules/interpreter/src/grammar/NelSonParserCpp.yxx"
                                                        {yyxpt(formatI18nMessage(Nelson::resolveMessageTemplate("Nelson:interpreter:endMatchStatementFrom", "'end' to match '%s' statement from line %s"), "while", decodeline(yystack_[4].value)),yystack_[0].value);}
#line 1264 "modules/interpreter/src/grammar/NelSonParserCpp.cpp"
    break;

  case 124: // ifStatement: IF conditionedStatement elseIfBlock elseStatement END
#line 457 "modules/interpreter/src/grammar/NelSonParserCpp.yxx"
                                                        {
    yylhs.value.v.p = yystack_[4].value.v.p;
    yylhs.value.v.p->addChild(yystack_[3].value.v.p);
    if (yystack_[2].value.v.p != nullptr) yylhs.value.v.p->addChild(yystack_[2].value.v.p);
    if (yystack_[1].value.v.p != nullptr) yylhs.value.v.p->addChild(yystack_[1].value.v.p);
  }
#line 1275 "modules/interpreter/src/grammar/NelSonParserCpp.cpp"
    break;

  case 125: // ifStatement: IF error
#line 463 "modules/interpreter/src/grammar/NelSonParserCpp.yxx"
             {yyxpt(Nelson::resolveMessageTemplate("Nelson:interpreter:conditionExpressionIf", "condition expression for 'if'"),yystack_[1].value);}
#line 1281 "modules/interpreter/src/grammar/NelSonParserCpp.cpp"
    break;

  case 126: // ifStatement: IF conditionedStatement elseIfBlock elseStatement error
#line 464 "modules/interpreter/src/grammar/NelSonParserCpp.yxx"
                                                            {yyxpt(formatI18nMessage(Nelson::resolveMessageTemplate("Nelson:interpreter:endMatchStatementFrom", "'end' to match '%s' statement from line %s"), "if", decodeline(yystack_[4].value)),yystack_[0].value);}
#line 1287 "modules/interpreter/src/grammar/NelSonParserCpp.cpp"
    break;

  case 127: // conditionedStatement: expr optionalEndStatement statementList
#line 468 "modules/interpreter/src/grammar/NelSonParserCpp.yxx"
                                          {
    yylhs.value.v.p = AbstractSyntaxTree::createNode(OP_CSTAT,yystack_[2].value.v.p,yystack_[0].value.v.p,yystack_[2].value.v.p->getContext());
  }
#line 1295 "modules/interpreter/src/grammar/NelSonParserCpp.cpp"
    break;

  case 128: // conditionedStatement: expr optionalEndStatement
#line 471 "modules/interpreter/src/grammar/NelSonParserCpp.yxx"
                              {
	  yylhs.value.v.p = AbstractSyntaxTree::createNode(OP_CSTAT,yystack_[1].value.v.p,yystack_[1].value.v.p->getContext());
	}
#line 1303 "modules/interpreter/src/grammar/NelSonParserCpp.cpp"
    break;

  case 129: // conditionedStatement: expr error
#line 474 "modules/interpreter/src/grammar/NelSonParserCpp.yxx"
               {yyxpt("valid list of statements after condition",yystack_[0].value);}
#line 1309 "modules/interpreter/src/grammar/NelSonParserCpp.cpp"
    break;

  case 130: // elseIfBlock: %empty
#line 478 "modules/interpreter/src/grammar/NelSonParserCpp.yxx"
              {yylhs.value.v.p = nullptr;}
#line 1315 "modules/interpreter/src/grammar/NelSonParserCpp.cpp"
    break;

  case 132: // elseIfStatementList: elseIfStatement
#line 483 "modules/interpreter/src/grammar/NelSonParserCpp.yxx"
                  {
    yylhs.value.v.p = AbstractSyntaxTree::createNode(OP_ELSEIFBLOCK,yystack_[0].value.v.p,yystack_[0].value.v.p->getContext());
    yylhs.value.last = yystack_[0].value.v.p;
  }
#line 1324 "modules/interpreter/src/grammar/NelSonParserCpp.cpp"
    break;

  case 133: // elseIfStatementList: elseIfStatementList elseIfStatement
#line 487 "modules/interpreter/src/grammar/NelSonParserCpp.yxx"
                                        {
    yylhs.value = yystack_[1].value; appendChild(yylhs.value, yystack_[0].value.v.p);
  }
#line 1332 "modules/interpreter/src/grammar/NelSonParserCpp.cpp"
    break;

  case 134: // elseIfStatement: ELSEIF conditionedStatement
#line 493 "modules/interpreter/src/grammar/NelSonParserCpp.yxx"
                              {
    yylhs.value.v.p = yystack_[0].value.v.p;
  }
#line 1340 "modules/interpreter/src/grammar/NelSonParserCpp.cpp"
    break;

  case 135: // elseIfStatement: ELSEIF error
#line 496 "modules/interpreter/src/grammar/NelSonParserCpp.yxx"
                 {yyxpt(Nelson::resolveMessageTemplate("Nelson:interpreter:testConditionElseifClause", "test condition for 'elseif' clause"),yystack_[1].value);}
#line 1346 "modules/interpreter/src/grammar/NelSonParserCpp.cpp"
    break;

  case 136: // elseStatement: ELSE statementList
#line 500 "modules/interpreter/src/grammar/NelSonParserCpp.yxx"
                     {
    yylhs.value.v.p = yystack_[0].value.v.p;
  }
#line 1354 "modules/interpreter/src/grammar/NelSonParserCpp.cpp"
    break;

  case 137: // elseStatement: %empty
#line 503 "modules/interpreter/src/grammar/NelSonParserCpp.yxx"
               {yylhs.value.v.p = nullptr;}
#line 1360 "modules/interpreter/src/grammar/NelSonParserCpp.cpp"
    break;

  case 138: // elseStatement: ELSE error
#line 504 "modules/interpreter/src/grammar/NelSonParserCpp.yxx"
               {yyxpt(Nelson::resolveMessageTemplate("Nelson:interpreter:statementListElseClause", "statement list for 'else' clause"),yystack_[1].value);}
#line 1366 "modules/interpreter/src/grammar/NelSonParserCpp.cpp"
    break;

  case 139: // assignmentStatement: symbRefList '=' expr
#line 508 "modules/interpreter/src/grammar/NelSonParserCpp.yxx"
                       {yylhs.value.v.p = AbstractSyntaxTree::createNode(OP_ASSIGN,yystack_[2].value.v.p,yystack_[0].value.v.p,yystack_[1].value.v.i);}
#line 1372 "modules/interpreter/src/grammar/NelSonParserCpp.cpp"
    break;

  case 140: // assignmentStatement: symbRefList '=' error
#line 509 "modules/interpreter/src/grammar/NelSonParserCpp.yxx"
                          {yyxpt(Nelson::resolveMessageTemplate("Nelson:interpreter:expressionAssignment", "expression in assignment"),yystack_[1].value);}
#line 1378 "modules/interpreter/src/grammar/NelSonParserCpp.cpp"
    break;

  case 141: // multiFunctionCall: '[' matrixDef ']' '=' expr
#line 513 "modules/interpreter/src/grammar/NelSonParserCpp.yxx"
                             {
    yylhs.value.v.p = assignOrMultiFunctionCall(yystack_[3].value.v.p,yystack_[0].value.v.p,yystack_[4].value.v.i,yystack_[1].value.v.i);
  }
#line 1386 "modules/interpreter/src/grammar/NelSonParserCpp.cpp"
    break;

  case 142: // multiFunctionCall: '[' matrixDef ']' '=' error
#line 516 "modules/interpreter/src/grammar/NelSonParserCpp.yxx"
                                {yyxpt(Nelson::resolveMessageTemplate("Nelson:interpreter:expressionRightHandSide", "expression on the right hand side of assignment"),yystack_[1].value);}
#line 1392 "modules/interpreter/src/grammar/NelSonParserCpp.cpp"
    break;

  case 143: // expr: expr ':' expr
#line 520 "modules/interpreter/src/grammar/NelSonParserCpp.yxx"
                {yylhs.value.v.p = AbstractSyntaxTree::createNode(OP_COLON,yystack_[2].value.v.p,yystack_[0].value.v.p,yystack_[1].value.v.i);}
#line 1398 "modules/interpreter/src/grammar/NelSonParserCpp.cpp"
    break;

  case 144: // expr: expr ':' error
#line 521 "modules/interpreter/src/grammar/NelSonParserCpp.yxx"
                   {yyxpt(formatI18nMessage(Nelson::resolveMessageTemplate("Nelson:interpreter:expressionAfter", "an expression after '%s'"), ":"), yystack_[1].value);}
#line 1404 "modules/interpreter/src/grammar/NelSonParserCpp.cpp"
    break;

  case 146: // expr: expr '+' expr
#line 523 "modules/interpreter/src/grammar/NelSonParserCpp.yxx"
                  {yylhs.value.v.p = AbstractSyntaxTree::createNode(OP_PLUS,yystack_[2].value.v.p,yystack_[0].value.v.p,yystack_[1].value.v.i);}
#line 1410 "modules/interpreter/src/grammar/NelSonParserCpp.cpp"
    break;

  case 147: // expr: expr '+' error
#line 524 "modules/interpreter/src/grammar/NelSonParserCpp.yxx"
                   {yyxpt(formatI18nMessage(Nelson::resolveMessageTemplate("Nelson:interpreter:expressionAfter", "an expression after '%s'"), "+"), yystack_[1].value);}
#line 1416 "modules/interpreter/src/grammar/NelSonParserCpp.cpp"
    break;

  case 148: // expr: expr '-' expr
#line 525 "modules/interpreter/src/grammar/NelSonParserCpp.yxx"
                  {yylhs.value.v.p = AbstractSyntaxTree::createNode(OP_SUBTRACT,yystack_[2].value.v.p,yystack_[0].value.v.p,yystack_[1].value.v.i);}
#line 1422 "modules/interpreter/src/grammar/NelSonParserCpp.cpp"
    break;

  case 149: // expr: expr '-' error
#line 526 "modules/interpreter/src/grammar/NelSonParserCpp.yxx"
                   {yyxpt(formatI18nMessage(Nelson::resolveMessageTemplate("Nelson:interpreter:expressionAfter", "an expression after '%s'"), "-"), yystack_[1].value);}
#line 1428 "modules/interpreter/src/grammar/NelSonParserCpp.cpp"
    break;

  case 150: // expr: expr '*' expr
#line 527 "modules/interpreter/src/grammar/NelSonParserCpp.yxx"
                  {yylhs.value.v.p = AbstractSyntaxTree::createNode(OP_TIMES,yystack_[2].value.v.p,yystack_[0].value.v.p,yystack_[1].value.v.i);}
#line 1434 "modules/interpreter/src/grammar/NelSonParserCpp.cpp"
    break;

  case 151: // expr: expr '*' error
#line 528 "modules/interpreter/src/grammar/NelSonParserCpp.yxx"
                   {yyxpt(formatI18nMessage(Nelson::resolveMessageTemplate("Nelson:interpreter:expressionAfter", "an expression after '%s'"), "*"),yystack_[1].value);}
#line 1440 "modules/interpreter/src/grammar/NelSonParserCpp.cpp"
    break;

  case 152: // expr: expr '/' expr
#line 529 "modules/interpreter/src/grammar/NelSonParserCpp.yxx"
                  {yylhs.value.v.p = AbstractSyntaxTree::createNode(OP_RDIV,yystack_[2].value.v.p,yystack_[0].value.v.p,yystack_[1].value.v.i);}
#line 1446 "modules/interpreter/src/grammar/NelSonParserCpp.cpp"
    break;

  case 153: // expr: expr '/' error
#line 530 "modules/interpreter/src/grammar/NelSonParserCpp.yxx"
                   {yyxpt(formatI18nMessage(Nelson::resolveMessageTemplate("Nelson:interpreter:expressionAfter", "an expression after '%s'"), "/"),yystack_[1].value);}
#line 1452 "modules/interpreter/src/grammar/NelSonParserCpp.cpp"
    break;

  case 154: // expr: expr '\\' expr
#line 531 "modules/interpreter/src/grammar/NelSonParserCpp.yxx"
                   {yylhs.value.v.p = AbstractSyntaxTree::createNode(OP_LDIV,yystack_[2].value.v.p,yystack_[0].value.v.p,yystack_[1].value.v.i);}
#line 1458 "modules/interpreter/src/grammar/NelSonParserCpp.cpp"
    break;

  case 155: // expr: expr '\\' error
#line 532 "modules/interpreter/src/grammar/NelSonParserCpp.yxx"
                    {yyxpt(formatI18nMessage(Nelson::resolveMessageTemplate("Nelson:interpreter:expressionAfter", "an expression after '%s'"), "\\"),yystack_[1].value);}
#line 1464 "modules/interpreter/src/grammar/NelSonParserCpp.cpp"
    break;

  case 156: // expr: expr '|' expr
#line 533 "modules/interpreter/src/grammar/NelSonParserCpp.yxx"
                  {yylhs.value.v.p = AbstractSyntaxTree::createNode(OP_OR,yystack_[2].value.v.p,yystack_[0].value.v.p,yystack_[1].value.v.i);}
#line 1470 "modules/interpreter/src/grammar/NelSonParserCpp.cpp"
    break;

  case 157: // expr: expr '|' error
#line 534 "modules/interpreter/src/grammar/NelSonParserCpp.yxx"
                   {yyxpt(formatI18nMessage(Nelson::resolveMessageTemplate("Nelson:interpreter:expressionAfter", "an expression after '%s'"), "|"),yystack_[1].value);}
#line 1476 "modules/interpreter/src/grammar/NelSonParserCpp.cpp"
    break;

  case 158: // expr: expr '&' expr
#line 535 "modules/interpreter/src/grammar/NelSonParserCpp.yxx"
                  {yylhs.value.v.p = AbstractSyntaxTree::createNode(OP_AND,yystack_[2].value.v.p,yystack_[0].value.v.p,yystack_[1].value.v.i);}
#line 1482 "modules/interpreter/src/grammar/NelSonParserCpp.cpp"
    break;

  case 159: // expr: expr '&' error
#line 536 "modules/interpreter/src/grammar/NelSonParserCpp.yxx"
                   {yyxpt(formatI18nMessage(Nelson::resolveMessageTemplate("Nelson:interpreter:expressionAfter", "an expression after '%s'"), "&"),yystack_[1].value);}
#line 1488 "modules/interpreter/src/grammar/NelSonParserCpp.cpp"
    break;

  case 160: // expr: expr SOR expr
#line 537 "modules/interpreter/src/grammar/NelSonParserCpp.yxx"
                  {yylhs.value.v.p = AbstractSyntaxTree::createNode(OP_SOR,yystack_[2].value.v.p,yystack_[0].value.v.p,yystack_[1].value.v.i);}
#line 1494 "modules/interpreter/src/grammar/NelSonParserCpp.cpp"
    break;

  case 161: // expr: expr SOR error
#line 538 "modules/interpreter/src/grammar/NelSonParserCpp.yxx"
                   {yyxpt(formatI18nMessage(Nelson::resolveMessageTemplate("Nelson:interpreter:expressionAfter", "an expression after '%s'"), "||"),yystack_[1].value);}
#line 1500 "modules/interpreter/src/grammar/NelSonParserCpp.cpp"
    break;

  case 162: // expr: expr SAND expr
#line 539 "modules/interpreter/src/grammar/NelSonParserCpp.yxx"
                   {yylhs.value.v.p = AbstractSyntaxTree::createNode(OP_SAND,yystack_[2].value.v.p,yystack_[0].value.v.p,yystack_[1].value.v.i);}
#line 1506 "modules/interpreter/src/grammar/NelSonParserCpp.cpp"
    break;

  case 163: // expr: expr SAND error
#line 540 "modules/interpreter/src/grammar/NelSonParserCpp.yxx"
                    {yyxpt(formatI18nMessage(Nelson::resolveMessageTemplate("Nelson:interpreter:expressionAfter", "an expression after '%s'"), "&&"),yystack_[1].value);}
#line 1512 "modules/interpreter/src/grammar/NelSonParserCpp.cpp"
    break;

  case 164: // expr: expr '<' expr
#line 541 "modules/interpreter/src/grammar/NelSonParserCpp.yxx"
                  {yylhs.value.v.p = AbstractSyntaxTree::createNode(OP_LT,yystack_[2].value.v.p,yystack_[0].value.v.p,yystack_[1].value.v.i);}
#line 1518 "modules/interpreter/src/grammar/NelSonParserCpp.cpp"
    break;

  case 165: // expr: expr '<' error
#line 542 "modules/interpreter/src/grammar/NelSonParserCpp.yxx"
                   {yyxpt(formatI18nMessage(Nelson::resolveMessageTemplate("Nelson:interpreter:expressionAfter", "an expression after '%s'"), "<"),yystack_[1].value);}
#line 1524 "modules/interpreter/src/grammar/NelSonParserCpp.cpp"
    break;

  case 166: // expr: expr LE expr
#line 543 "modules/interpreter/src/grammar/NelSonParserCpp.yxx"
                  {yylhs.value.v.p = AbstractSyntaxTree::createNode(OP_LEQ,yystack_[2].value.v.p,yystack_[0].value.v.p,yystack_[1].value.v.i);}
#line 1530 "modules/interpreter/src/grammar/NelSonParserCpp.cpp"
    break;

  case 167: // expr: expr LE error
#line 544 "modules/interpreter/src/grammar/NelSonParserCpp.yxx"
                   {yyxpt(formatI18nMessage(Nelson::resolveMessageTemplate("Nelson:interpreter:expressionAfter", "an expression after '%s'"), "<="),yystack_[1].value);}
#line 1536 "modules/interpreter/src/grammar/NelSonParserCpp.cpp"
    break;

  case 168: // expr: expr '>' expr
#line 545 "modules/interpreter/src/grammar/NelSonParserCpp.yxx"
                  {yylhs.value.v.p = AbstractSyntaxTree::createNode(OP_GT,yystack_[2].value.v.p,yystack_[0].value.v.p,yystack_[1].value.v.i);}
#line 1542 "modules/interpreter/src/grammar/NelSonParserCpp.cpp"
    break;

  case 169: // expr: expr '>' error
#line 546 "modules/interpreter/src/grammar/NelSonParserCpp.yxx"
                   {yyxpt(formatI18nMessage(Nelson::resolveMessageTemplate("Nelson:interpreter:expressionAfter", "an expression after '%s'"), ">"),yystack_[1].value);}
#line 1548 "modules/interpreter/src/grammar/NelSonParserCpp.cpp"
    break;

  case 170: // expr: expr GE expr
#line 547 "modules/interpreter/src/grammar/NelSonParserCpp.yxx"
                  {yylhs.value.v.p = AbstractSyntaxTree::createNode(OP_GEQ,yystack_[2].value.v.p,yystack_[0].value.v.p,yystack_[1].value.v.i);}
#line 1554 "modules/interpreter/src/grammar/NelSonParserCpp.cpp"
    break;

  case 171: // expr: expr GE error
#line 548 "modules/interpreter/src/grammar/NelSonParserCpp.yxx"
                   {yyxpt(formatI18nMessage(Nelson::resolveMessageTemplate("Nelson:interpreter:expressionAfter", "an expression after '%s'"), ">="),yystack_[1].value);}
#line 1560 "modules/interpreter/src/grammar/NelSonParserCpp.cpp"
    break;

  case 172: // expr: expr EQ expr
#line 549 "modules/interpreter/src/grammar/NelSonParserCpp.yxx"
                  {yylhs.value.v.p = AbstractSyntaxTree::createNode(OP_EQ,yystack_[2].value.v.p,yystack_[0].value.v.p,yystack_[1].value.v.i);}
#line 1566 "modules/interpreter/src/grammar/NelSonParserCpp.cpp"
    break;

  case 173: // expr: expr EQ error
#line 550 "modules/interpreter/src/grammar/NelSonParserCpp.yxx"
                   {yyxpt(formatI18nMessage(Nelson::resolveMessageTemplate("Nelson:interpreter:expressionAfter", "an expression after '%s'"), "=="),yystack_[1].value);}
#line 1572 "modules/interpreter/src/grammar/NelSonParserCpp.cpp"
    break;

  case 174: // expr: expr NE expr
#line 551 "modules/interpreter/src/grammar/NelSonParserCpp.yxx"
                  {yylhs.value.v.p = AbstractSyntaxTree::createNode(OP_NEQ,yystack_[2].value.v.p,yystack_[0].value.v.p,yystack_[1].value.v.i);}
#line 1578 "modules/interpreter/src/grammar/NelSonParserCpp.cpp"
    break;

  case 175: // expr: expr NE error
#line 552 "modules/interpreter/src/grammar/NelSonParserCpp.yxx"
                   {yyxpt(formatI18nMessage(Nelson::resolveMessageTemplate("Nelson:interpreter:expressionAfter", "an expression after '%s'"), "~="),yystack_[1].value);}
#line 1584 "modules/interpreter/src/grammar/NelSonParserCpp.cpp"
    break;

  case 176: // expr: expr DOTTIMES expr
#line 553 "modules/interpreter/src/grammar/NelSonParserCpp.yxx"
                       {yylhs.value.v.p = AbstractSyntaxTree::createNode(OP_DOT_TIMES,yystack_[2].value.v.p,yystack_[0].value.v.p,yystack_[1].value.v.i);}
#line 1590 "modules/interpreter/src/grammar/NelSonParserCpp.cpp"
    break;

  case 177: // expr: expr DOTTIMES error
#line 554 "modules/interpreter/src/grammar/NelSonParserCpp.yxx"
                        {yyxpt(formatI18nMessage(Nelson::resolveMessageTemplate("Nelson:interpreter:expressionAfter", "an expression after '%s'"), ".*"), yystack_[1].value);}
#line 1596 "modules/interpreter/src/grammar/NelSonParserCpp.cpp"
    break;

  case 178: // expr: expr DOTRDIV expr
#line 555 "modules/interpreter/src/grammar/NelSonParserCpp.yxx"
                       {yylhs.value.v.p = AbstractSyntaxTree::createNode(OP_DOT_RDIV,yystack_[2].value.v.p,yystack_[0].value.v.p,yystack_[1].value.v.i);}
#line 1602 "modules/interpreter/src/grammar/NelSonParserCpp.cpp"
    break;

  case 179: // expr: expr DOTRDIV error
#line 556 "modules/interpreter/src/grammar/NelSonParserCpp.yxx"
                        {yyxpt(formatI18nMessage(Nelson::resolveMessageTemplate("Nelson:interpreter:expressionAfter", "an expression after '%s'"), "./"),yystack_[1].value);}
#line 1608 "modules/interpreter/src/grammar/NelSonParserCpp.cpp"
    break;

  case 180: // expr: expr DOTLDIV expr
#line 557 "modules/interpreter/src/grammar/NelSonParserCpp.yxx"
                      {yylhs.value.v.p = AbstractSyntaxTree::createNode(OP_DOT_LDIV,yystack_[2].value.v.p,yystack_[0].value.v.p,yystack_[1].value.v.i);}
#line 1614 "modules/interpreter/src/grammar/NelSonParserCpp.cpp"
    break;

  case 181: // expr: expr DOTLDIV error
#line 558 "modules/interpreter/src/grammar/NelSonParserCpp.yxx"
                       {yyxpt(formatI18nMessage(Nelson::resolveMessageTemplate("Nelson:interpreter:expressionAfter", "an expression after '%s'"), ".\\"),yystack_[1].value);}
#line 1620 "modules/interpreter/src/grammar/NelSonParserCpp.cpp"
    break;

  case 182: // expr: '-' expr
#line 559 "modules/interpreter/src/grammar/NelSonParserCpp.yxx"
                       {yylhs.value.v.p = AbstractSyntaxTree::createNode(OP_UMINUS,yystack_[0].value.v.p,yystack_[1].value.v.i);}
#line 1626 "modules/interpreter/src/grammar/NelSonParserCpp.cpp"
    break;

  case 183: // expr: '+' expr
#line 560 "modules/interpreter/src/grammar/NelSonParserCpp.yxx"
                       {yylhs.value.v.p = AbstractSyntaxTree::createNode(OP_UPLUS, yystack_[0].value.v.p, yystack_[1].value.v.i);}
#line 1632 "modules/interpreter/src/grammar/NelSonParserCpp.cpp"
    break;

  case 184: // expr: '~' expr
#line 561 "modules/interpreter/src/grammar/NelSonParserCpp.yxx"
                       {yylhs.value.v.p = AbstractSyntaxTree::createNode(OP_NOT,yystack_[0].value.v.p,yystack_[1].value.v.i);}
#line 1638 "modules/interpreter/src/grammar/NelSonParserCpp.cpp"
    break;

  case 185: // expr: '~' error
#line 562 "modules/interpreter/src/grammar/NelSonParserCpp.yxx"
                        {yyxpt(Nelson::resolveMessageTemplate("Nelson:interpreter:expressionAfterLogical", "an expression after logical not"),yystack_[1].value);}
#line 1644 "modules/interpreter/src/grammar/NelSonParserCpp.cpp"
    break;

  case 186: // expr: expr '^' expr
#line 563 "modules/interpreter/src/grammar/NelSonParserCpp.yxx"
                   {yylhs.value.v.p = AbstractSyntaxTree::createNode(OP_MPOWER,yystack_[2].value.v.p,yystack_[0].value.v.p,yystack_[1].value.v.i);}
#line 1650 "modules/interpreter/src/grammar/NelSonParserCpp.cpp"
    break;

  case 187: // expr: expr '^' error
#line 564 "modules/interpreter/src/grammar/NelSonParserCpp.yxx"
                    {yyxpt(formatI18nMessage(Nelson::resolveMessageTemplate("Nelson:interpreter:expressionAfter", "an expression after '%s'"), "^"),yystack_[1].value);}
#line 1656 "modules/interpreter/src/grammar/NelSonParserCpp.cpp"
    break;

  case 188: // expr: expr DOTPOWER expr
#line 565 "modules/interpreter/src/grammar/NelSonParserCpp.yxx"
                       {yylhs.value.v.p = AbstractSyntaxTree::createNode(OP_POWER,yystack_[2].value.v.p,yystack_[0].value.v.p,yystack_[1].value.v.i);}
#line 1662 "modules/interpreter/src/grammar/NelSonParserCpp.cpp"
    break;

  case 189: // expr: expr DOTPOWER error
#line 566 "modules/interpreter/src/grammar/NelSonParserCpp.yxx"
                        {yyxpt(formatI18nMessage(Nelson::resolveMessageTemplate("Nelson:interpreter:expressionAfter", "an expression after '%s'"), ".^"),yystack_[1].value);}
#line 1668 "modules/interpreter/src/grammar/NelSonParserCpp.cpp"
    break;

  case 190: // expr: expr '\''
#line 567 "modules/interpreter/src/grammar/NelSonParserCpp.yxx"
                       {yylhs.value.v.p = AbstractSyntaxTree::createNode(OP_TRANSPOSE,yystack_[1].value.v.p,yystack_[0].value.v.i);}
#line 1674 "modules/interpreter/src/grammar/NelSonParserCpp.cpp"
    break;

  case 191: // expr: expr DOTTRANSPOSE
#line 568 "modules/interpreter/src/grammar/NelSonParserCpp.yxx"
                       {yylhs.value.v.p = AbstractSyntaxTree::createNode(OP_DOT_TRANSPOSE,yystack_[1].value.v.p,yystack_[0].value.v.i);}
#line 1680 "modules/interpreter/src/grammar/NelSonParserCpp.cpp"
    break;

  case 192: // expr: parenExpr postfixRefList
#line 569 "modules/interpreter/src/grammar/NelSonParserCpp.yxx"
                             {yylhs.value.v.p = AbstractSyntaxTree::createNode(OP_POSTFIX,yystack_[1].value.v.p,yystack_[0].value.v.p,yystack_[1].value.v.p->getContext());}
#line 1686 "modules/interpreter/src/grammar/NelSonParserCpp.cpp"
    break;

  case 193: // expr: postfixableLiteral postfixRefList
#line 570 "modules/interpreter/src/grammar/NelSonParserCpp.yxx"
                                      {yylhs.value.v.p = AbstractSyntaxTree::createNode(OP_POSTFIX,yystack_[1].value.v.p,yystack_[0].value.v.p,yystack_[1].value.v.p->getContext());}
#line 1692 "modules/interpreter/src/grammar/NelSonParserCpp.cpp"
    break;

  case 195: // namedHandleTarget: IDENT
#line 575 "modules/interpreter/src/grammar/NelSonParserCpp.yxx"
        {yylhs.value = yystack_[0].value;}
#line 1698 "modules/interpreter/src/grammar/NelSonParserCpp.cpp"
    break;

  case 196: // namedHandleTarget: namedHandleTarget '.' IDENT
#line 576 "modules/interpreter/src/grammar/NelSonParserCpp.yxx"
                                {yylhs.value.isToken = false; yylhs.value.v.p = AbstractSyntaxTree::createNode(id_node, yystack_[2].value.v.p->text + "." + yystack_[0].value.v.p->text, yystack_[2].value.v.p->getContext());}
#line 1704 "modules/interpreter/src/grammar/NelSonParserCpp.cpp"
    break;

  case 197: // anonymousFunction: '@' namedHandleTarget
#line 580 "modules/interpreter/src/grammar/NelSonParserCpp.yxx"
                        {yylhs.value.v.p =  AbstractSyntaxTree::createNode(OP_FUNCTION_HANDLE_NAMED, yystack_[0].value.v.p, yystack_[0].value.v.p->getContext());}
#line 1710 "modules/interpreter/src/grammar/NelSonParserCpp.cpp"
    break;

  case 198: // anonymousFunction: '@' '(' inputArgumentList ')' expr
#line 581 "modules/interpreter/src/grammar/NelSonParserCpp.yxx"
                                       {yylhs.value.v.p = AbstractSyntaxTree::createNode(OP_FUNCTION_HANDLE_ANONYMOUS,yystack_[2].value.v.p,yystack_[0].value.v.p, yystack_[2].value.v.p->getContext()); yylhs.value.v.p->text = takeAnonymousFunctionText(lexerContext);}
#line 1716 "modules/interpreter/src/grammar/NelSonParserCpp.cpp"
    break;

  case 199: // anonymousFunction: '@' '(' ')' expr
#line 582 "modules/interpreter/src/grammar/NelSonParserCpp.yxx"
                     {yylhs.value.v.p = AbstractSyntaxTree::createNode(OP_FUNCTION_HANDLE_ANONYMOUS,yystack_[0].value.v.p, yystack_[0].value.v.p->getContext()); yylhs.value.v.p->text = takeAnonymousFunctionText(lexerContext);}
#line 1722 "modules/interpreter/src/grammar/NelSonParserCpp.cpp"
    break;

  case 200: // anonymousFunction: '@' error
#line 583 "modules/interpreter/src/grammar/NelSonParserCpp.yxx"
              {yyxpt(Nelson::resolveMessageTemplate("Nelson:interpreter:functionNameParameterList", "function name or parameter list after '@'"), yystack_[1].value);}
#line 1728 "modules/interpreter/src/grammar/NelSonParserCpp.cpp"
    break;

  case 201: // anonymousFunction: '@' '(' error
#line 584 "modules/interpreter/src/grammar/NelSonParserCpp.yxx"
                  {yyxpt(Nelson::resolveMessageTemplate("Nelson:interpreter:listClosingParenthesisAfter", "argument list or closing parenthesis after '('"), yystack_[1].value);}
#line 1734 "modules/interpreter/src/grammar/NelSonParserCpp.cpp"
    break;

  case 202: // anonymousFunction: '@' '(' inputArgumentList ')' error
#line 585 "modules/interpreter/src/grammar/NelSonParserCpp.yxx"
                                        {yyxpt(Nelson::resolveMessageTemplate("Nelson:interpreter:expressionAnonymousFunctionBody", "expression for anonymous function body after ')'"), yystack_[1].value);}
#line 1740 "modules/interpreter/src/grammar/NelSonParserCpp.cpp"
    break;

  case 203: // anonymousFunction: '@' '(' ')' error
#line 586 "modules/interpreter/src/grammar/NelSonParserCpp.yxx"
                      {yyxpt(Nelson::resolveMessageTemplate("Nelson:interpreter:expressionAnonymousFunctionBody", "expression for anonymous function body after ')'"), yystack_[1].value);}
#line 1746 "modules/interpreter/src/grammar/NelSonParserCpp.cpp"
    break;

  case 207: // terminal: MAGICEND
#line 592 "modules/interpreter/src/grammar/NelSonParserCpp.yxx"
             {yylhs.value.v.p = AbstractSyntaxTree::createNode(reserved_node, NLS_KEYWORD_END, yystack_[0].value.v.p->getContext());}
#line 1752 "modules/interpreter/src/grammar/NelSonParserCpp.cpp"
    break;

  case 209: // terminal: symbRefList
#line 594 "modules/interpreter/src/grammar/NelSonParserCpp.yxx"
                {yylhs.value.v.p = AbstractSyntaxTree::createNode(OP_RHS,yystack_[0].value.v.p,yystack_[0].value.v.p->getContext());}
#line 1758 "modules/interpreter/src/grammar/NelSonParserCpp.cpp"
    break;

  case 210: // terminal: IDENT '@' symbRefList
#line 595 "modules/interpreter/src/grammar/NelSonParserCpp.yxx"
                          {yylhs.value.v.p = AbstractSyntaxTree::createNode(OP_SUPERCLASS_CALL,yystack_[2].value.v.p,yystack_[0].value.v.p,yystack_[1].value.v.i);}
#line 1764 "modules/interpreter/src/grammar/NelSonParserCpp.cpp"
    break;

  case 211: // terminal: '[' matrixDef ']'
#line 596 "modules/interpreter/src/grammar/NelSonParserCpp.yxx"
                      {yylhs.value.v.p = yystack_[1].value.v.p;}
#line 1770 "modules/interpreter/src/grammar/NelSonParserCpp.cpp"
    break;

  case 212: // terminal: '[' error
#line 597 "modules/interpreter/src/grammar/NelSonParserCpp.yxx"
              {yyxpt(Nelson::resolveMessageTemplate("Nelson:interpreter:matrixDefinitionFollowedBy", "a matrix definition followed by a right bracket"),yystack_[1].value);}
#line 1776 "modules/interpreter/src/grammar/NelSonParserCpp.cpp"
    break;

  case 213: // terminal: '[' rowSeparator matrixDef ']'
#line 598 "modules/interpreter/src/grammar/NelSonParserCpp.yxx"
                                   {yylhs.value.v.p = yystack_[1].value.v.p;}
#line 1782 "modules/interpreter/src/grammar/NelSonParserCpp.cpp"
    break;

  case 214: // terminal: '[' matrixDef rowSeparator ']'
#line 599 "modules/interpreter/src/grammar/NelSonParserCpp.yxx"
                                   {yylhs.value.v.p = yystack_[2].value.v.p;}
#line 1788 "modules/interpreter/src/grammar/NelSonParserCpp.cpp"
    break;

  case 215: // terminal: '[' rowSeparator matrixDef rowSeparator ']'
#line 600 "modules/interpreter/src/grammar/NelSonParserCpp.yxx"
                                                {yylhs.value.v.p = yystack_[2].value.v.p;}
#line 1794 "modules/interpreter/src/grammar/NelSonParserCpp.cpp"
    break;

  case 216: // terminal: '[' ']'
#line 601 "modules/interpreter/src/grammar/NelSonParserCpp.yxx"
                  {yylhs.value.v.p = AbstractSyntaxTree::createNode(OP_EMPTY,NULL,yystack_[1].value.v.i);}
#line 1800 "modules/interpreter/src/grammar/NelSonParserCpp.cpp"
    break;

  case 217: // terminal: '[' rowSeparator ']'
#line 602 "modules/interpreter/src/grammar/NelSonParserCpp.yxx"
                         {yylhs.value.v.p = AbstractSyntaxTree::createNode(OP_EMPTY,NULL,yystack_[2].value.v.i);}
#line 1806 "modules/interpreter/src/grammar/NelSonParserCpp.cpp"
    break;

  case 218: // terminal: '{' cellDef '}'
#line 603 "modules/interpreter/src/grammar/NelSonParserCpp.yxx"
                    {yylhs.value.v.p = yystack_[1].value.v.p;}
#line 1812 "modules/interpreter/src/grammar/NelSonParserCpp.cpp"
    break;

  case 219: // terminal: '{' rowSeparator cellDef '}'
#line 604 "modules/interpreter/src/grammar/NelSonParserCpp.yxx"
                                 {yylhs.value.v.p = yystack_[1].value.v.p;}
#line 1818 "modules/interpreter/src/grammar/NelSonParserCpp.cpp"
    break;

  case 220: // terminal: '{' cellDef rowSeparator '}'
#line 605 "modules/interpreter/src/grammar/NelSonParserCpp.yxx"
                                 {yylhs.value.v.p = yystack_[2].value.v.p;}
#line 1824 "modules/interpreter/src/grammar/NelSonParserCpp.cpp"
    break;

  case 221: // terminal: '{' rowSeparator cellDef rowSeparator '}'
#line 606 "modules/interpreter/src/grammar/NelSonParserCpp.yxx"
                                              {yylhs.value.v.p = yystack_[2].value.v.p;}
#line 1830 "modules/interpreter/src/grammar/NelSonParserCpp.cpp"
    break;

  case 222: // terminal: '{' '}'
#line 607 "modules/interpreter/src/grammar/NelSonParserCpp.yxx"
                  {yylhs.value.v.p = AbstractSyntaxTree::createNode(OP_EMPTY_CELL,NULL,yystack_[1].value.v.i);}
#line 1836 "modules/interpreter/src/grammar/NelSonParserCpp.cpp"
    break;

  case 223: // terminal: '{' rowSeparator '}'
#line 608 "modules/interpreter/src/grammar/NelSonParserCpp.yxx"
                         {yylhs.value.v.p = AbstractSyntaxTree::createNode(OP_EMPTY_CELL,NULL,yystack_[2].value.v.i);}
#line 1842 "modules/interpreter/src/grammar/NelSonParserCpp.cpp"
    break;

  case 224: // terminal: '{' error
#line 609 "modules/interpreter/src/grammar/NelSonParserCpp.yxx"
                    {yyxpt(Nelson::resolveMessageTemplate("Nelson:interpreter:cellArrayDefinitionFollowed", "a cell-array definition followed by a right brace"),yystack_[1].value);}
#line 1848 "modules/interpreter/src/grammar/NelSonParserCpp.cpp"
    break;

  case 227: // postfixableLiteral: '[' matrixDef ']'
#line 615 "modules/interpreter/src/grammar/NelSonParserCpp.yxx"
                      {yylhs.value.v.p = yystack_[1].value.v.p;}
#line 1854 "modules/interpreter/src/grammar/NelSonParserCpp.cpp"
    break;

  case 228: // postfixableLiteral: '[' rowSeparator matrixDef ']'
#line 616 "modules/interpreter/src/grammar/NelSonParserCpp.yxx"
                                   {yylhs.value.v.p = yystack_[1].value.v.p;}
#line 1860 "modules/interpreter/src/grammar/NelSonParserCpp.cpp"
    break;

  case 229: // postfixableLiteral: '[' matrixDef rowSeparator ']'
#line 617 "modules/interpreter/src/grammar/NelSonParserCpp.yxx"
                                   {yylhs.value.v.p = yystack_[2].value.v.p;}
#line 1866 "modules/interpreter/src/grammar/NelSonParserCpp.cpp"
    break;

  case 230: // postfixableLiteral: '[' rowSeparator matrixDef rowSeparator ']'
#line 618 "modules/interpreter/src/grammar/NelSonParserCpp.yxx"
                                                {yylhs.value.v.p = yystack_[2].value.v.p;}
#line 1872 "modules/interpreter/src/grammar/NelSonParserCpp.cpp"
    break;

  case 231: // postfixableLiteral: '[' ']'
#line 619 "modules/interpreter/src/grammar/NelSonParserCpp.yxx"
                  {yylhs.value.v.p = AbstractSyntaxTree::createNode(OP_EMPTY,NULL,yystack_[1].value.v.i);}
#line 1878 "modules/interpreter/src/grammar/NelSonParserCpp.cpp"
    break;

  case 232: // postfixableLiteral: '[' rowSeparator ']'
#line 620 "modules/interpreter/src/grammar/NelSonParserCpp.yxx"
                         {yylhs.value.v.p = AbstractSyntaxTree::createNode(OP_EMPTY,NULL,yystack_[2].value.v.i);}
#line 1884 "modules/interpreter/src/grammar/NelSonParserCpp.cpp"
    break;

  case 233: // postfixableLiteral: '{' cellDef '}'
#line 621 "modules/interpreter/src/grammar/NelSonParserCpp.yxx"
                    {yylhs.value.v.p = yystack_[1].value.v.p;}
#line 1890 "modules/interpreter/src/grammar/NelSonParserCpp.cpp"
    break;

  case 234: // postfixableLiteral: '{' rowSeparator cellDef '}'
#line 622 "modules/interpreter/src/grammar/NelSonParserCpp.yxx"
                                 {yylhs.value.v.p = yystack_[1].value.v.p;}
#line 1896 "modules/interpreter/src/grammar/NelSonParserCpp.cpp"
    break;

  case 235: // postfixableLiteral: '{' cellDef rowSeparator '}'
#line 623 "modules/interpreter/src/grammar/NelSonParserCpp.yxx"
                                 {yylhs.value.v.p = yystack_[2].value.v.p;}
#line 1902 "modules/interpreter/src/grammar/NelSonParserCpp.cpp"
    break;

  case 236: // postfixableLiteral: '{' rowSeparator cellDef rowSeparator '}'
#line 624 "modules/interpreter/src/grammar/NelSonParserCpp.yxx"
                                              {yylhs.value.v.p = yystack_[2].value.v.p;}
#line 1908 "modules/interpreter/src/grammar/NelSonParserCpp.cpp"
    break;

  case 237: // postfixableLiteral: '{' '}'
#line 625 "modules/interpreter/src/grammar/NelSonParserCpp.yxx"
                  {yylhs.value.v.p = AbstractSyntaxTree::createNode(OP_EMPTY_CELL,NULL,yystack_[1].value.v.i);}
#line 1914 "modules/interpreter/src/grammar/NelSonParserCpp.cpp"
    break;

  case 238: // postfixableLiteral: '{' rowSeparator '}'
#line 626 "modules/interpreter/src/grammar/NelSonParserCpp.yxx"
                         {yylhs.value.v.p = AbstractSyntaxTree::createNode(OP_EMPTY_CELL,NULL,yystack_[2].value.v.i);}
#line 1920 "modules/interpreter/src/grammar/NelSonParserCpp.cpp"
    break;

  case 240: // symbRefList: symbRefList symbRef
#line 631 "modules/interpreter/src/grammar/NelSonParserCpp.yxx"
                        {yylhs.value.v.p = yystack_[1].value.v.p; yylhs.value.v.p->addChild(yystack_[0].value.v.p);}
#line 1926 "modules/interpreter/src/grammar/NelSonParserCpp.cpp"
    break;

  case 242: // postfixRefList: postfixRefList symbRef
#line 636 "modules/interpreter/src/grammar/NelSonParserCpp.yxx"
                           {yylhs.value.v.p = yystack_[1].value.v.p; yylhs.value.v.p->addPeer(yystack_[0].value.v.p);}
#line 1932 "modules/interpreter/src/grammar/NelSonParserCpp.cpp"
    break;

  case 243: // symbRef: '(' indexList ')'
#line 640 "modules/interpreter/src/grammar/NelSonParserCpp.yxx"
                    {yylhs.value.v.p = AbstractSyntaxTree::createNode(OP_PARENS,yystack_[1].value.v.p,yystack_[2].value.v.i); }
#line 1938 "modules/interpreter/src/grammar/NelSonParserCpp.cpp"
    break;

  case 244: // symbRef: '(' ')'
#line 641 "modules/interpreter/src/grammar/NelSonParserCpp.yxx"
            {yylhs.value.v.p = AbstractSyntaxTree::createNode(OP_PARENS,NULL,yystack_[1].value.v.i); }
#line 1944 "modules/interpreter/src/grammar/NelSonParserCpp.cpp"
    break;

  case 245: // symbRef: '(' indexList error
#line 642 "modules/interpreter/src/grammar/NelSonParserCpp.yxx"
                              {yyxpt(Nelson::resolveMessageTemplate("Nelson:interpreter:matchingRightParenthesis", "matching right parenthesis"),yystack_[2].value);}
#line 1950 "modules/interpreter/src/grammar/NelSonParserCpp.cpp"
    break;

  case 246: // symbRef: '{' indexList '}'
#line 643 "modules/interpreter/src/grammar/NelSonParserCpp.yxx"
                      {yylhs.value.v.p = AbstractSyntaxTree::createNode(OP_BRACES,yystack_[1].value.v.p,yystack_[2].value.v.i); }
#line 1956 "modules/interpreter/src/grammar/NelSonParserCpp.cpp"
    break;

  case 247: // symbRef: '{' indexList error
#line 644 "modules/interpreter/src/grammar/NelSonParserCpp.yxx"
                              {yyxpt(Nelson::resolveMessageTemplate("Nelson:interpreter:matchingRightBrace", "matching right brace"),yystack_[2].value);}
#line 1962 "modules/interpreter/src/grammar/NelSonParserCpp.cpp"
    break;

  case 248: // symbRef: '.' IDENT
#line 645 "modules/interpreter/src/grammar/NelSonParserCpp.yxx"
              {yylhs.value.v.p = AbstractSyntaxTree::createNode(OP_DOT,yystack_[0].value.v.p,yystack_[1].value.v.i); }
#line 1968 "modules/interpreter/src/grammar/NelSonParserCpp.cpp"
    break;

  case 249: // symbRef: '.' '(' expr ')'
#line 646 "modules/interpreter/src/grammar/NelSonParserCpp.yxx"
                           {yylhs.value.v.p = AbstractSyntaxTree::createNode(OP_DOTDYN,yystack_[1].value.v.p,yystack_[3].value.v.i);}
#line 1974 "modules/interpreter/src/grammar/NelSonParserCpp.cpp"
    break;

  case 251: // indexElement: ':'
#line 651 "modules/interpreter/src/grammar/NelSonParserCpp.yxx"
        {yylhs.value.v.p = AbstractSyntaxTree::createNode(OP_ALL,NULL,yystack_[0].value.v.i);}
#line 1980 "modules/interpreter/src/grammar/NelSonParserCpp.cpp"
    break;

  case 252: // indexElement: '/' IDENT '=' expr
#line 652 "modules/interpreter/src/grammar/NelSonParserCpp.yxx"
                       {yyxpt(Nelson::resolveMessageTemplate("Nelson:interpreter:slashKeywordSupported", "slash keyword arguments are not supported"),yystack_[3].value);}
#line 1986 "modules/interpreter/src/grammar/NelSonParserCpp.cpp"
    break;

  case 253: // indexElement: '/' IDENT '=' error
#line 653 "modules/interpreter/src/grammar/NelSonParserCpp.yxx"
                        {yyxpt(Nelson::resolveMessageTemplate("Nelson:interpreter:slashKeywordSupported", "slash keyword arguments are not supported"),yystack_[3].value);}
#line 1992 "modules/interpreter/src/grammar/NelSonParserCpp.cpp"
    break;

  case 254: // indexElement: '/' IDENT
#line 654 "modules/interpreter/src/grammar/NelSonParserCpp.yxx"
              {yyxpt(Nelson::resolveMessageTemplate("Nelson:interpreter:slashKeywordSupported", "slash keyword arguments are not supported"),yystack_[1].value);}
#line 1998 "modules/interpreter/src/grammar/NelSonParserCpp.cpp"
    break;

  case 255: // indexElement: '/' error
#line 655 "modules/interpreter/src/grammar/NelSonParserCpp.yxx"
              {yyxpt(Nelson::resolveMessageTemplate("Nelson:interpreter:slashKeywordSupported", "slash keyword arguments are not supported"),yystack_[1].value);}
#line 2004 "modules/interpreter/src/grammar/NelSonParserCpp.cpp"
    break;

  case 256: // indexList: indexElement
#line 659 "modules/interpreter/src/grammar/NelSonParserCpp.yxx"
               {yylhs.value = yystack_[0].value; yylhs.value.last = nullptr;}
#line 2010 "modules/interpreter/src/grammar/NelSonParserCpp.cpp"
    break;

  case 257: // indexList: indexList columnSep indexElement
#line 660 "modules/interpreter/src/grammar/NelSonParserCpp.yxx"
                                     {yylhs.value = yystack_[2].value; appendPeer(yylhs.value, yystack_[0].value.v.p);}
#line 2016 "modules/interpreter/src/grammar/NelSonParserCpp.cpp"
    break;

  case 258: // cellDef: rowDef
#line 664 "modules/interpreter/src/grammar/NelSonParserCpp.yxx"
         {yylhs.value.v.p = AbstractSyntaxTree::createNode(OP_BRACES,yystack_[0].value.v.p,yystack_[0].value.v.p->getContext()); yylhs.value.last = yystack_[0].value.v.p;}
#line 2022 "modules/interpreter/src/grammar/NelSonParserCpp.cpp"
    break;

  case 259: // cellDef: cellDef rowSeparator rowDef
#line 665 "modules/interpreter/src/grammar/NelSonParserCpp.yxx"
                                {yylhs.value = yystack_[2].value; appendChild(yylhs.value, yystack_[0].value.v.p);}
#line 2028 "modules/interpreter/src/grammar/NelSonParserCpp.cpp"
    break;

  case 260: // matrixDef: rowDef
#line 669 "modules/interpreter/src/grammar/NelSonParserCpp.yxx"
         {yylhs.value.v.p = AbstractSyntaxTree::createNode(OP_BRACKETS,yystack_[0].value.v.p,yystack_[0].value.v.p->getContext()); yylhs.value.last = yystack_[0].value.v.p;}
#line 2034 "modules/interpreter/src/grammar/NelSonParserCpp.cpp"
    break;

  case 261: // matrixDef: matrixDef rowSeparator rowDef
#line 670 "modules/interpreter/src/grammar/NelSonParserCpp.yxx"
                                  {yylhs.value = yystack_[2].value; appendChild(yylhs.value, yystack_[0].value.v.p);}
#line 2040 "modules/interpreter/src/grammar/NelSonParserCpp.cpp"
    break;

  case 265: // rowDef: rowElements
#line 683 "modules/interpreter/src/grammar/NelSonParserCpp.yxx"
              {yylhs.value.v.p = yystack_[0].value.v.p;}
#line 2046 "modules/interpreter/src/grammar/NelSonParserCpp.cpp"
    break;

  case 266: // rowDef: columnSep rowElements
#line 684 "modules/interpreter/src/grammar/NelSonParserCpp.yxx"
                          {yylhs.value.v.p = yystack_[0].value.v.p;}
#line 2052 "modules/interpreter/src/grammar/NelSonParserCpp.cpp"
    break;

  case 267: // rowDef: rowElements columnSep
#line 685 "modules/interpreter/src/grammar/NelSonParserCpp.yxx"
                          {yylhs.value.v.p = yystack_[1].value.v.p;}
#line 2058 "modules/interpreter/src/grammar/NelSonParserCpp.cpp"
    break;

  case 268: // rowDef: columnSep rowElements columnSep
#line 686 "modules/interpreter/src/grammar/NelSonParserCpp.yxx"
                                    {yylhs.value.v.p = yystack_[1].value.v.p;}
#line 2064 "modules/interpreter/src/grammar/NelSonParserCpp.cpp"
    break;

  case 269: // rowElements: expr
#line 690 "modules/interpreter/src/grammar/NelSonParserCpp.yxx"
       {yylhs.value.v.p = AbstractSyntaxTree::createNode(OP_SEMICOLON,yystack_[0].value.v.p,yystack_[0].value.v.p->getContext()); yylhs.value.last = yystack_[0].value.v.p;}
#line 2070 "modules/interpreter/src/grammar/NelSonParserCpp.cpp"
    break;

  case 270: // rowElements: rowElements columnSep expr
#line 691 "modules/interpreter/src/grammar/NelSonParserCpp.yxx"
                               {yylhs.value = yystack_[2].value; appendChild(yylhs.value, yystack_[0].value.v.p);}
#line 2076 "modules/interpreter/src/grammar/NelSonParserCpp.cpp"
    break;

  case 271: // parenExpr: '(' expr ')'
#line 696 "modules/interpreter/src/grammar/NelSonParserCpp.yxx"
               {yylhs.value.v.p = yystack_[1].value.v.p;}
#line 2082 "modules/interpreter/src/grammar/NelSonParserCpp.cpp"
    break;

  case 272: // parenExpr: '(' expr error
#line 697 "modules/interpreter/src/grammar/NelSonParserCpp.yxx"
                    {yyxpt(Nelson::resolveMessageTemplate("Nelson:interpreter:rightParenthesisAfterExpression", "a right parenthesis after expression to match this one"),yystack_[2].value);}
#line 2088 "modules/interpreter/src/grammar/NelSonParserCpp.cpp"
    break;

  case 273: // parenExpr: '(' error
#line 698 "modules/interpreter/src/grammar/NelSonParserCpp.yxx"
               {yyxpt(Nelson::resolveMessageTemplate("Nelson:interpreter:expressionAfterLeftParenthesis", "an expression after left parenthesis"),yystack_[1].value);}
#line 2094 "modules/interpreter/src/grammar/NelSonParserCpp.cpp"
    break;


#line 2098 "modules/interpreter/src/grammar/NelSonParserCpp.cpp"

            default:
              break;
            }
        }
#if YY_EXCEPTIONS
      catch (const syntax_error& yyexc)
        {
          YYCDEBUG << "Caught NelsonException: " << yyexc.what() << '\n';
          error (yyexc);
          YYERROR;
        }
#endif // YY_EXCEPTIONS
      YY_SYMBOL_PRINT ("-> $$ =", yylhs);
      yypop_ (yylen);
      yylen = 0;

      // Shift the result of the reduction.
      yypush_ (YY_NULLPTR, YY_MOVE (yylhs));
    }
    goto yynewstate;


  /*--------------------------------------.
  | yyerrlab -- here on detecting error.  |
  `--------------------------------------*/
  yyerrlab:
    // If not already recovering from an error, report this error.
    if (!yyerrstatus_)
      {
        ++yynerrs_;
        std::string msg = YY_("syntax error");
        error (YY_MOVE (msg));
      }


    if (yyerrstatus_ == 3)
      {
        /* If just tried and failed to reuse lookahead token after an
           error, discard it.  */

        // Return failure if at end of input.
        if (yyla.kind () == symbol_kind::S_YYEOF)
          YYABORT;
        else if (!yyla.empty ())
          {
            yy_destroy_ ("Error: discarding", yyla);
            yyla.clear ();
          }
      }

    // Else will try to reuse lookahead token after shifting the error token.
    goto yyerrlab1;


  /*---------------------------------------------------.
  | yyerrorlab -- error raised explicitly by YYERROR.  |
  `---------------------------------------------------*/
  yyerrorlab:
    /* Pacify compilers when the user code never invokes YYERROR and
       the label yyerrorlab therefore never appears in user code.  */
    if (false)
      YYERROR;

    /* Do not reclaim the symbols of the rule whose action triggered
       this YYERROR.  */
    yypop_ (yylen);
    yylen = 0;
    YY_STACK_PRINT ();
    goto yyerrlab1;


  /*-------------------------------------------------------------.
  | yyerrlab1 -- common code for both syntax error and YYERROR.  |
  `-------------------------------------------------------------*/
  yyerrlab1:
    yyerrstatus_ = 3;   // Each real token shifted decrements this.
    // Pop stack until we find a state that shifts the error token.
    for (;;)
      {
        yyn = yypact_[+yystack_[0].state];
        if (!yy_pact_value_is_default_ (yyn))
          {
            yyn += symbol_kind::S_YYerror;
            if (0 <= yyn && yyn <= yylast_
                && yycheck_[yyn] == symbol_kind::S_YYerror)
              {
                yyn = yytable_[yyn];
                if (0 < yyn)
                  break;
              }
          }

        // Pop the current state because it cannot handle the error token.
        if (yystack_.size () == 1)
          YYABORT;

        yy_destroy_ ("Error: popping", yystack_[0]);
        yypop_ ();
        YY_STACK_PRINT ();
      }
    {
      stack_symbol_type error_token;


      // Shift the error token.
      error_token.state = state_type (yyn);
      yypush_ ("Shifting", YY_MOVE (error_token));
    }
    goto yynewstate;


  /*-------------------------------------.
  | yyacceptlab -- YYACCEPT comes here.  |
  `-------------------------------------*/
  yyacceptlab:
    yyresult = 0;
    goto yyreturn;


  /*-----------------------------------.
  | yyabortlab -- YYABORT comes here.  |
  `-----------------------------------*/
  yyabortlab:
    yyresult = 1;
    goto yyreturn;


  /*-----------------------------------------------------.
  | yyreturn -- parsing is finished, return the result.  |
  `-----------------------------------------------------*/
  yyreturn:
    if (!yyla.empty ())
      yy_destroy_ ("Cleanup: discarding lookahead", yyla);

    /* Do not reclaim the symbols of the rule whose action triggered
       this YYABORT or YYACCEPT.  */
    yypop_ (yylen);
    YY_STACK_PRINT ();
    while (1 < yystack_.size ())
      {
        yy_destroy_ ("Cleanup: popping", yystack_[0]);
        yypop_ ();
      }

    return yyresult;
  }
#if YY_EXCEPTIONS
    catch (...)
      {
        YYCDEBUG << "NelsonException caught: cleaning lookahead and stack\n";
        // Do not try to display the values of the reclaimed symbols,
        // as their printers might throw an NelsonException.
        if (!yyla.empty ())
          yy_destroy_ (YY_NULLPTR, yyla);

        while (1 < yystack_.size ())
          {
            yy_destroy_ (YY_NULLPTR, yystack_[0]);
            yypop_ ();
          }
        throw;
      }
#endif // YY_EXCEPTIONS
  }

  void
  NelSonParser::error (const syntax_error& yyexc)
  {
    error (yyexc.what ());
  }

#if YYDEBUG || 0
  const char *
  NelSonParser::symbol_name (symbol_kind_type yysymbol)
  {
    return yytname_[yysymbol];
  }
#endif // #if YYDEBUG || 0









  const short NelSonParser::yypact_ninf_ = -258;

  const short NelSonParser::yytable_ninf_ = -239;

  const short
  NelSonParser::yypact_[] =
  {
      13,  -258,   140,  -258,   227,   246,  -258,  1789,   158,   105,
    -258,  -258,  1813,  2755,  -258,  2625,  -258,  -258,  -258,  -258,
    -258,  2755,  2755,  1829,   661,  1845,   195,   731,    11,  -258,
       4,  1126,  -258,    55,  -258,  -258,   265,  -258,  -258,  -258,
    -258,  -258,  -258,  -258,  -258,  -258,  -258,  -258,  2915,  -258,
    -258,   251,   241,   251,  -258,  -258,  -258,  -258,    39,  -258,
    -258,  -258,    -6,   267,   280,   661,    46,   647,   251,  -258,
      65,    82,    88,   209,  -258,    83,   210,    33,  -258,  2455,
    2455,  1238,   186,   186,  -258,  2819,  -258,  -258,  -258,   304,
    -258,  2915,   174,   617,  2755,  -258,    86,  -258,   186,  -258,
    -258,   112,    95,  -258,   320,   130,   700,  -258,  -258,  -258,
    -258,  -258,  -258,  -258,  -258,  -258,  -258,  -258,  1869,  1885,
    1901,  1925,  1941,  1957,  1981,  -258,  1997,  2013,  2037,  2053,
    2069,  2093,  2109,  2125,  2149,  2165,  2181,  2205,  2221,  2237,
    -258,  2711,    72,  2733,   251,  -258,  2261,  -258,   251,  -258,
     251,   183,  2277,   145,    46,  -258,  -258,  -258,  -258,  -258,
    1306,  -258,   271,  -258,  -258,   191,  -258,  2625,  -258,  -258,
    -258,  -258,  -258,   108,    22,  -258,  -258,    40,  2293,  -258,
      21,  2513,  2569,   178,  -258,  2681,    75,  -258,  -258,   264,
    1675,   334,   202,    86,  2755,  -258,  -258,  2317,  -258,   103,
    -258,   173,   338,  1697,   348,   143,  -258,  2434,  -258,  2434,
    -258,  2434,  -258,   186,  -258,   186,  -258,   186,  -258,   186,
    -258,  2969,  -258,  2985,  -258,  3039,  -258,  3053,  -258,  2434,
    -258,  2434,  -258,  2434,  -258,  2419,  -258,   825,  -258,   825,
    -258,   186,  -258,   186,  -258,   186,  -258,   186,  -258,   275,
    -258,  2915,  -258,    26,  -258,  2755,    58,  -258,  -258,  2915,
     352,  -258,  -258,   577,    77,  -258,  1306,  -258,    62,   175,
     790,  -258,  -258,    68,   199,  -258,   192,  2625,  -258,  2915,
    -258,  2333,  -258,   435,  -258,   507,  2755,  -258,   176,   216,
    -258,   135,  1365,  -258,  -258,  2349,   353,  -258,   356,  1719,
    2755,  2915,  -258,  2915,  2373,    45,  -258,   367,  -258,   399,
    1749,  -258,   189,  -258,  -258,  2733,  2895,  -258,  -258,  -258,
    1421,  -258,  -258,  2625,    20,  -258,  -258,  -258,  -258,    62,
     179,   846,  -258,  2839,  -258,  -258,  -258,  -258,  2455,  1477,
     124,  -258,  1533,  -258,  2915,   400,  -258,  2915,  -258,   413,
    2389,  -258,  -258,   902,  -258,  -258,  1182,  -258,  2625,    51,
    -258,  -258,  1306,  1589,  -258,  -258,  1645,  -258,  2915,  -258,
     958,  1014,  -258,  1182,  -258,  1306,  -258,  1070
  };

  const short
  NelSonParser::yydefact_[] =
  {
       0,     5,   239,   204,   205,   206,    68,     0,     0,     0,
      82,   207,     0,     0,    81,    51,    80,    79,    63,    67,
      66,     0,     0,     0,     0,     0,     0,     0,     0,    26,
       3,    51,    44,     0,    65,    64,    62,    61,    60,    55,
      54,    59,    58,    53,    56,    57,    49,    52,    50,   208,
     145,     0,   209,   194,    74,    69,    73,    72,     0,    71,
      70,   125,   239,   205,   206,     0,   130,     0,   209,    16,
       0,     0,     0,     0,   119,   113,     0,     0,   122,     0,
       0,    51,   183,   182,   273,     0,   212,   263,   262,   216,
     264,   269,     0,     0,     0,   260,   265,   185,   184,   200,
     195,     0,   197,   224,   222,     0,     0,   258,     1,    27,
      45,    46,    47,    48,    77,    78,    76,    75,     0,     0,
       0,     0,     0,     0,     0,   191,     0,     0,     0,     0,
       0,     0,     0,     0,     0,     0,     0,     0,     0,     0,
     190,     0,     0,     0,   193,   241,     0,   240,   192,   239,
     210,     0,     0,   137,   131,   132,   129,    95,    94,    96,
     128,    93,    17,    98,    97,     0,    30,    51,    24,    25,
      29,    34,    39,     0,     0,    37,    20,     0,     0,   117,
       0,    51,    51,    99,    91,    51,     0,   272,   271,   211,
       0,   217,     0,   266,   267,   201,    42,     0,    43,     0,
      40,     0,   218,     0,   223,     0,   167,   166,   171,   170,
     173,   172,   177,   176,   179,   178,   181,   180,   189,   188,
     161,   160,   163,   162,   157,   156,   159,   158,   165,   164,
     169,   168,   175,   174,   144,   143,   147,   146,   149,   148,
     151,   150,   153,   152,   155,   154,   187,   186,   251,     0,
     244,   250,   256,     0,   248,     0,     0,   242,   140,   139,
     211,   135,   134,     0,     0,   133,   127,    18,     0,     0,
      51,    32,    35,     0,     0,    21,     0,    51,   118,   112,
     116,     0,   108,     0,   120,     0,     0,    92,   107,   100,
     101,   239,    51,    84,    83,     0,   214,   261,   213,     0,
     268,   270,   203,   199,     0,     0,   196,   220,   259,   219,
       0,   255,   254,   245,   243,     0,     0,   247,   246,   138,
      51,   126,   124,    51,     0,    36,    31,    38,    22,     0,
       0,    51,   115,     0,   110,   109,   123,   121,     0,    51,
       0,   102,    51,   142,   141,   215,   202,   198,    41,   221,
       0,   257,   249,    51,    28,    19,    51,    15,    51,     0,
     114,   111,   104,    51,    90,    89,    51,   253,   252,    13,
      51,    51,    23,    51,    14,   103,    12,    51
  };

  const short
  NelSonParser::yypgoto_[] =
  {
    -258,  -258,   225,  -172,  -258,  -257,  -258,  -258,   -14,  -162,
     -44,   -13,    16,  -258,  -258,  -258,  -258,  -258,  -258,  -258,
    -258,  -258,  -258,  -258,  -258,   -73,  -174,  -258,  -258,   -18,
    -258,  -258,  -258,  -258,  -258,   127,  -258,  -258,   136,  -258,
    -258,  -258,    97,  -258,  -258,  -258,  -258,     0,   236,   -41,
     -17,   170,   211,    -3,   -19,   226,   -26,   221,  -258
  };

  const short
  NelSonParser::yydefgoto_[] =
  {
       0,    28,    29,   167,    30,   357,    73,   174,   175,   199,
     200,    31,    32,    33,    34,    35,    36,    37,    38,    39,
      40,    41,   186,    42,   183,   160,   168,   288,   289,   290,
     340,    43,    77,    44,    45,    66,   153,   154,   155,   264,
      46,    47,    48,   102,    49,    50,    51,    68,   144,   147,
     252,   253,   105,    92,    93,    94,    95,    96,    53
  };

  const short
  NelSonParser::yytable_[] =
  {
      52,   107,    81,   269,   181,   277,   182,   184,   106,   287,
     145,   108,   145,    -4,     1,    52,     2,     3,   -51,   -51,
     354,   355,   280,   272,     8,   163,   164,   313,     4,     5,
       6,    52,     7,     8,     9,    10,    11,    12,   157,   158,
      13,   275,   149,    14,    15,   163,   164,   110,   196,    16,
      17,   354,   372,    18,    19,    20,   163,   164,   150,   317,
     111,   112,   151,    58,    21,    22,   162,   163,   164,   325,
     163,   164,   152,   190,    23,   254,   293,    24,   321,    25,
     107,    52,    26,    27,   281,   -51,   203,   273,   314,   171,
     192,   172,    90,   294,    90,   322,   323,   110,    90,   369,
     159,   276,   374,   257,    67,    90,    74,   257,    75,    79,
      80,   198,    90,   195,   330,   196,   376,   342,    82,    83,
      85,    91,    98,    90,    91,   364,   165,    90,   166,   318,
      90,   326,   190,   255,    90,    87,    88,    90,    54,    55,
     163,   164,   365,    54,    55,   170,   178,   266,    87,    88,
      56,    57,   356,   173,   270,    56,    57,   358,    90,    69,
      52,    70,    91,   201,   297,   304,    76,    52,   283,   285,
     263,   271,   292,   299,   197,    90,   306,   308,   198,    87,
      88,    52,    52,   163,   164,    52,   310,   373,    87,    88,
      91,    91,   267,   328,   196,   196,    99,    71,   100,   124,
     125,   202,   172,    91,    58,   339,   286,    87,    88,    58,
     176,   179,   177,   180,   309,   207,   209,   211,   213,   215,
     217,   219,    72,   221,   223,   225,   227,   229,   231,   233,
     235,   237,   239,   241,   243,   245,   247,   324,   251,   189,
     251,   359,    59,   259,   286,   139,   140,    90,   260,    67,
     320,    90,   350,   268,   329,   109,   101,   198,   198,   113,
     327,   348,    60,    52,   331,   362,    52,   298,   114,   115,
      52,   341,   -33,   297,   -33,   279,   311,    52,   312,   262,
     116,   117,   110,    52,   308,    52,   110,    91,  -225,   148,
     265,   301,    52,   161,   303,  -225,   169,  -225,   351,   110,
      91,   110,   141,   161,   146,   161,   161,  -226,   110,   142,
     353,   143,   141,   256,  -226,   193,  -226,   205,     0,   142,
      52,   143,   194,    52,     0,  -227,   363,   295,  -225,   366,
       0,    52,  -227,     0,  -227,  -225,   110,  -225,     0,    52,
       0,  -226,    52,   370,     0,   371,     0,   110,  -226,   375,
    -226,     0,   316,    52,     0,     0,    52,     0,    52,     0,
     377,     0,    52,    52,     0,  -231,    52,     0,     0,   110,
      52,    52,  -231,    52,  -231,    52,     0,    52,   333,   110,
       0,  -237,   110,   338,     0,     0,   110,   110,  -237,     0,
    -237,   110,   344,   110,     0,  -232,    91,   301,     0,  -233,
     274,   347,  -232,   169,  -232,     0,  -233,    91,  -233,  -238,
       0,     0,   251,  -227,  -229,     0,  -238,  -228,  -238,   300,
    -227,  -229,  -227,  -229,  -228,   305,  -228,     0,  -235,     0,
       0,     0,     0,     0,     0,  -235,   334,  -235,     2,     3,
     -51,   -51,     0,     0,     0,     0,     0,   368,     0,     0,
       4,     5,     6,   335,     7,     0,     9,    10,    11,    12,
    -234,  -230,    13,     0,     0,    14,    15,  -234,  -230,  -234,
    -230,    16,    17,     0,  -236,    18,    19,    20,     0,   315,
       0,  -236,   315,  -236,     0,     0,    21,    22,     0,     0,
       0,     0,     0,     0,   169,   305,    23,     0,     0,    24,
       0,    25,     0,     0,    26,    27,     0,   -51,   336,     0,
       2,     3,   -51,   -51,     0,     0,     0,     0,     0,     0,
       0,     0,     4,     5,     6,   337,     7,     0,     9,    10,
      11,    12,     0,     0,    13,     0,     0,    14,    15,     0,
       0,     0,     0,    16,    17,     0,     0,    18,    19,    20,
     169,     0,     0,     0,     0,   169,   305,     0,    21,    22,
       0,     0,     0,     0,   161,     0,     0,     0,    23,     0,
       0,    24,     0,    25,     0,     0,    26,    27,   319,   -51,
       2,     3,   -51,   -51,     0,   169,     0,     0,     0,     0,
       0,     0,     4,     5,     6,     0,     7,     0,     9,    10,
      11,    12,     0,     0,    13,     0,     0,    14,    15,     0,
       0,     0,     0,    16,    17,     0,     0,    18,    19,    20,
      62,     3,     0,     0,     0,     0,     0,     0,    21,    22,
       0,     0,    63,    64,     0,     0,     0,     0,    23,     0,
      11,    24,     0,    25,     0,     0,    26,    27,   156,   -51,
       0,     0,   157,   158,   118,   119,   120,   121,   122,   123,
     124,   125,    86,     0,    62,     3,    87,    88,    21,    22,
       0,     0,     0,     0,     0,     0,    63,    64,    23,     0,
       0,    65,   191,    25,    11,     0,    26,    27,     0,    90,
     126,   127,   128,   129,   130,   131,   132,   133,   134,   135,
     136,   137,   138,    62,     3,     0,   139,   140,     0,     0,
       0,     0,    21,    22,   159,    63,    64,     0,     0,    90,
       0,     0,    23,    11,     0,    65,    89,    25,     0,     0,
      26,    27,   103,    90,    62,     3,    87,    88,     0,     0,
       0,     0,     0,     0,     0,     0,    63,    64,     0,     0,
       0,    21,    22,     0,    11,     0,     0,     0,     0,     0,
       0,    23,     0,     0,    65,     0,    25,     0,     0,    26,
      27,   204,    90,     0,     0,     0,     0,     0,     0,     0,
       0,     0,    21,    22,     0,     0,     0,     0,     0,     0,
      -9,     0,    23,     2,     3,    65,     0,    25,     0,     0,
      26,    27,   104,    90,     0,     4,     5,     6,     0,     7,
      -9,     9,    10,    11,    12,     0,     0,    13,     0,     0,
      14,    15,     0,     0,     0,     0,    16,    17,     0,     0,
      18,    19,    20,     0,     0,   121,   122,   123,   124,   125,
       0,    21,    22,     0,     0,     0,    -8,     0,     0,     2,
       3,    23,     0,     0,    24,     0,    25,     0,     0,    26,
      27,     4,     5,     6,     0,     7,    -8,     9,    10,    11,
      12,     0,     0,    13,     0,     0,    14,    15,   136,   137,
     138,     0,    16,    17,   139,   140,    18,    19,    20,     0,
       0,     0,     0,     0,     0,     0,     0,    21,    22,     0,
       0,     0,   -11,     0,     0,     2,     3,    23,     0,     0,
      24,     0,    25,     0,     0,    26,    27,     4,     5,     6,
       0,     7,   -11,     9,    10,    11,    12,     0,     0,    13,
       0,     0,    14,    15,     0,     0,     0,     0,    16,    17,
       0,     0,    18,    19,    20,     0,     0,     0,     0,     0,
       0,     0,     0,    21,    22,     0,     0,     0,    -7,     0,
       0,     2,     3,    23,     0,     0,    24,     0,    25,     0,
       0,    26,    27,     4,     5,     6,     0,     7,    -7,     9,
      10,    11,    12,     0,     0,    13,     0,     0,    14,    15,
       0,     0,     0,     0,    16,    17,     0,     0,    18,    19,
      20,     0,     0,     0,     0,     0,     0,     0,     0,    21,
      22,     0,     0,     0,   -10,     0,     0,     2,     3,    23,
       0,     0,    24,     0,    25,     0,     0,    26,    27,     4,
       5,     6,     0,     7,   -10,     9,    10,    11,    12,     0,
       0,    13,     0,     0,    14,    15,     0,     0,     0,     0,
      16,    17,     0,     0,    18,    19,    20,     0,     0,     0,
       0,     0,     0,     0,     0,    21,    22,     0,     0,     0,
      -6,     0,     0,     2,     3,    23,     0,     0,    24,     0,
      25,     0,     0,    26,    27,     4,     5,     6,     0,     7,
      -6,     9,    10,    11,    12,     0,     0,    13,     0,     0,
      14,    15,     0,     0,     0,     0,    16,    17,     0,     0,
      18,    19,    20,     0,     0,     0,     0,     0,     0,     0,
       0,    21,    22,     0,     0,     0,    -2,     0,     0,     2,
       3,    23,     0,     0,    24,     0,    25,     0,     0,    26,
      27,     4,     5,     6,     0,     7,     0,     9,    10,    11,
      12,     0,     0,    13,     0,     0,    14,    15,     0,     0,
       0,     0,    16,    17,     0,     0,    18,    19,    20,     0,
       0,     0,     0,     0,     0,     0,     0,    21,    22,     0,
       0,     0,   354,     0,     0,     2,     3,    23,     0,     0,
      24,     0,    25,     0,     0,    26,    27,     4,     5,     6,
       0,     7,     0,     9,    10,    11,    12,     0,     0,    13,
       0,     0,    14,    15,     0,     0,     0,     0,    16,    17,
       0,     0,    18,    19,    20,     0,     0,     0,     0,     0,
       0,     0,     0,    21,    22,     0,     0,     0,     0,   -88,
       0,     2,     3,    23,     0,     0,    24,     0,    25,     0,
       0,    26,    27,     4,     5,     6,   -88,     7,     0,     9,
      10,    11,    12,     0,     0,    13,     0,     0,    14,    15,
     185,     0,     0,     0,    16,    17,     0,     0,    18,    19,
      20,     0,     0,     0,     0,     0,     0,     0,     0,    21,
      22,     0,     0,     0,     0,     0,     0,     0,     0,    23,
       0,     0,    24,     0,    25,     0,     0,    26,    27,     2,
       3,   -51,   -51,     0,     0,     0,     0,     0,     0,     0,
       0,     4,     5,     6,     0,     7,     0,     9,    10,    11,
      12,     0,     0,    13,     0,     0,    14,    15,     0,     0,
       0,     0,    16,    17,     0,     0,    18,    19,    20,     0,
       0,     0,     0,     0,     0,     0,     0,    21,    22,     0,
       0,     0,     0,     0,     0,     0,   -87,    23,     2,     3,
      24,     0,    25,     0,     0,    26,    27,     0,   -51,     0,
       4,     5,     6,   -87,     7,     0,     9,    10,    11,    12,
       0,     0,    13,     0,     0,    14,    15,     0,     0,     0,
       0,    16,    17,     0,     0,    18,    19,    20,     0,     0,
       0,     0,     0,     0,     0,     0,    21,    22,     0,     0,
       0,     0,  -136,     0,     2,     3,    23,     0,     0,    24,
       0,    25,     0,     0,    26,    27,     4,     5,     6,  -136,
       7,     0,     9,    10,    11,    12,     0,     0,    13,     0,
       0,    14,    15,     0,     0,     0,     0,    16,    17,     0,
       0,    18,    19,    20,     0,     0,     0,     0,     0,     0,
       0,     0,    21,    22,     0,     0,     0,     0,  -106,     0,
       2,     3,    23,     0,     0,    24,     0,    25,     0,     0,
      26,    27,     4,     5,     6,  -106,     7,     0,     9,    10,
      11,    12,     0,     0,    13,     0,     0,    14,    15,     0,
       0,     0,     0,    16,    17,     0,     0,    18,    19,    20,
       0,     0,     0,     0,     0,     0,     0,     0,    21,    22,
       0,     0,     0,     0,   -86,     0,     2,     3,    23,     0,
       0,    24,     0,    25,     0,     0,    26,    27,     4,     5,
       6,   -86,     7,     0,     9,    10,    11,    12,     0,     0,
      13,     0,     0,    14,    15,     0,     0,     0,     0,    16,
      17,     0,     0,    18,    19,    20,     0,     0,     0,     0,
       0,     0,     0,     0,    21,    22,     0,     0,     0,     0,
    -105,     0,     2,     3,    23,     0,     0,    24,     0,    25,
       0,     0,    26,    27,     4,     5,     6,  -105,     7,     0,
       9,    10,    11,    12,     0,     0,    13,     0,     0,    14,
      15,     0,     0,     0,     0,    16,    17,     0,     0,    18,
      19,    20,     0,     0,     0,     0,     0,     0,     0,     0,
      21,    22,     0,     0,     0,     0,   -85,     0,     2,     3,
      23,     0,     0,    24,     0,    25,     0,     0,    26,    27,
       4,     5,     6,   -85,     7,     0,     9,    10,    11,    12,
       0,     0,    13,     0,     0,    14,    15,     0,    62,     3,
       0,    16,    17,     0,     0,    18,    19,    20,     0,     0,
      63,    64,     0,     0,     0,     0,    21,    22,    11,     0,
      62,     3,     0,     0,     0,     0,    23,     0,     0,    24,
       0,    25,    63,    64,    26,    27,     0,     0,     0,     0,
      11,     0,    62,     3,     0,     0,    21,    22,     0,     0,
       0,     0,     0,     0,    63,    64,    23,     0,     0,    65,
     296,    25,    11,     0,    26,    27,     0,    90,    21,    22,
       0,     0,    62,     3,     0,     0,     0,     0,    23,     0,
       0,    65,     0,    25,    63,    64,    26,    27,   307,    90,
      21,    22,    11,     0,     0,     0,     0,     0,     0,     0,
      23,     0,     0,    65,   345,    25,     0,     0,    26,    27,
      61,    90,    62,     3,     0,     0,     0,     0,     0,     0,
      21,    22,     0,     0,    63,    64,     0,     0,     0,     0,
      23,     0,    11,    65,    78,    25,    62,     3,    26,    27,
     349,    90,     0,     0,     0,     0,     0,     0,    63,    64,
      84,     0,    62,     3,     0,     0,    11,     0,     0,     0,
      21,    22,     0,     0,    63,    64,    97,     0,    62,     3,
      23,     0,    11,    65,     0,    25,     0,     0,    26,    27,
      63,    64,     0,     0,    21,    22,     0,     0,    11,     0,
     206,     0,    62,     3,    23,     0,     0,    65,     0,    25,
      21,    22,    26,    27,    63,    64,   208,     0,    62,     3,
      23,     0,    11,    65,     0,    25,    21,    22,    26,    27,
      63,    64,   210,     0,    62,     3,    23,     0,    11,    65,
       0,    25,     0,     0,    26,    27,    63,    64,     0,     0,
      21,    22,     0,     0,    11,     0,   212,     0,    62,     3,
      23,     0,     0,    65,     0,    25,    21,    22,    26,    27,
      63,    64,   214,     0,    62,     3,    23,     0,    11,    65,
       0,    25,    21,    22,    26,    27,    63,    64,   216,     0,
      62,     3,    23,     0,    11,    65,     0,    25,     0,     0,
      26,    27,    63,    64,     0,     0,    21,    22,     0,     0,
      11,     0,   218,     0,    62,     3,    23,     0,     0,    65,
       0,    25,    21,    22,    26,    27,    63,    64,   220,     0,
      62,     3,    23,     0,    11,    65,     0,    25,    21,    22,
      26,    27,    63,    64,   222,     0,    62,     3,    23,     0,
      11,    65,     0,    25,     0,     0,    26,    27,    63,    64,
       0,     0,    21,    22,     0,     0,    11,     0,   224,     0,
      62,     3,    23,     0,     0,    65,     0,    25,    21,    22,
      26,    27,    63,    64,   226,     0,    62,     3,    23,     0,
      11,    65,     0,    25,    21,    22,    26,    27,    63,    64,
     228,     0,    62,     3,    23,     0,    11,    65,     0,    25,
       0,     0,    26,    27,    63,    64,     0,     0,    21,    22,
       0,     0,    11,     0,   230,     0,    62,     3,    23,     0,
       0,    65,     0,    25,    21,    22,    26,    27,    63,    64,
     232,     0,    62,     3,    23,     0,    11,    65,     0,    25,
      21,    22,    26,    27,    63,    64,   234,     0,    62,     3,
      23,     0,    11,    65,     0,    25,     0,     0,    26,    27,
      63,    64,     0,     0,    21,    22,     0,     0,    11,     0,
     236,     0,    62,     3,    23,     0,     0,    65,     0,    25,
      21,    22,    26,    27,    63,    64,   238,     0,    62,     3,
      23,     0,    11,    65,     0,    25,    21,    22,    26,    27,
      63,    64,   240,     0,    62,     3,    23,     0,    11,    65,
       0,    25,     0,     0,    26,    27,    63,    64,     0,     0,
      21,    22,     0,     0,    11,     0,   242,     0,    62,     3,
      23,     0,     0,    65,     0,    25,    21,    22,    26,    27,
      63,    64,   244,     0,    62,     3,    23,     0,    11,    65,
       0,    25,    21,    22,    26,    27,    63,    64,   246,     0,
      62,     3,    23,     0,    11,    65,     0,    25,     0,     0,
      26,    27,    63,    64,     0,     0,    21,    22,     0,     0,
      11,     0,   258,     0,    62,     3,    23,     0,     0,    65,
       0,    25,    21,    22,    26,    27,    63,    64,   261,     0,
      62,     3,    23,     0,    11,    65,     0,    25,    21,    22,
      26,    27,    63,    64,   278,     0,    62,     3,    23,     0,
      11,    65,     0,    25,     0,     0,    26,    27,    63,    64,
       0,     0,    21,    22,     0,     0,    11,     0,   302,     0,
      62,     3,    23,     0,     0,    65,     0,    25,    21,    22,
      26,    27,    63,    64,   332,     0,    62,     3,    23,     0,
      11,    65,     0,    25,    21,    22,    26,    27,    63,    64,
     343,     0,    62,     3,    23,     0,    11,    65,     0,    25,
       0,     0,    26,    27,    63,    64,     0,     0,    21,    22,
       0,     0,    11,     0,   346,     0,    62,     3,    23,     0,
       0,    65,     0,    25,    21,    22,    26,    27,    63,    64,
     367,     0,    62,     3,    23,     0,    11,    65,     0,    25,
      21,    22,    26,    27,    63,    64,     0,     0,     0,     0,
      23,     0,    11,    65,     0,    25,     0,     0,    26,    27,
       0,     0,     0,     0,    21,    22,     0,     0,     0,   121,
     122,   123,   124,   125,    23,     0,     0,    65,     0,    25,
      21,    22,    26,    27,   121,   122,   123,   124,   125,     0,
      23,     0,     0,    65,     0,    25,     0,     0,    26,    27,
     157,   158,   118,   119,   120,   121,   122,   123,   124,   125,
     134,   135,   136,   137,   138,     0,     0,     0,   139,   140,
       0,     0,     0,     0,   133,   134,   135,   136,   137,   138,
       0,     0,     0,   139,   140,     0,     0,     0,   126,   127,
     128,   129,   130,   131,   132,   133,   134,   135,   136,   137,
     138,     0,     0,     0,   139,   140,     2,     3,     0,     0,
       0,     0,   159,     0,     0,     0,     0,    90,     4,     5,
       6,   282,     7,     0,     9,    10,    11,    12,     0,     0,
      13,     0,     0,    14,    15,     0,     0,     0,     0,    16,
      17,     0,     0,    18,    19,    20,     0,     0,     0,     0,
       0,     0,     0,     0,    21,    22,     0,     0,     0,     0,
       0,     0,     2,     3,    23,     0,     0,    24,     0,    25,
       0,     0,    26,    27,     4,     5,     6,   284,     7,     0,
       9,    10,    11,    12,     0,     0,    13,     0,     0,    14,
      15,     0,     0,     0,     0,    16,    17,     0,     0,    18,
      19,    20,     0,     0,     0,     0,     0,     0,     0,     0,
      21,    22,     0,     0,     0,     0,     0,     0,     2,     3,
      23,     0,     0,    24,     0,    25,     0,     0,    26,    27,
       4,     5,     6,     0,     7,     0,     9,    10,    11,    12,
       0,     0,    13,     0,     0,    14,    15,     0,     0,     0,
       0,    16,    17,     0,     0,    18,    19,    20,     0,     0,
       0,     0,     0,     0,     0,     0,    21,    22,     0,     0,
       0,     0,     0,     0,   291,     3,    23,     0,     0,    24,
       0,    25,     0,     0,    26,    27,     4,     5,     6,     0,
       7,     0,     9,    10,    11,    12,     0,     0,    13,     0,
       0,    14,    15,     0,    62,     3,     0,    16,    17,     0,
       0,    18,    19,    20,     0,     0,    63,    64,     0,     0,
       0,     0,    21,    22,    11,     0,    62,     3,     0,     0,
       0,     0,    23,     0,     0,    24,     0,    25,    63,    64,
      26,    27,     0,     0,     0,     0,    11,     0,    62,     3,
       0,   248,    21,    22,     0,   249,     0,     0,     0,     0,
      63,    64,    23,   250,     0,    65,     0,    25,    11,     0,
      26,    27,     0,   248,    21,    22,     0,   249,     0,     0,
       0,     0,     0,     0,    23,     0,     0,    65,     0,    25,
       0,     0,    26,    27,     0,     0,    21,    22,     0,     0,
       0,     0,     0,     0,     0,     0,    23,     0,     0,    65,
     187,    25,     0,     0,    26,    27,   118,   119,   120,   121,
     122,   123,   124,   125,     0,     0,     0,     0,     0,     0,
     360,     0,     0,     0,     0,     0,   118,   119,   120,   121,
     122,   123,   124,   125,     0,     0,     0,     0,     0,     0,
       0,     0,   126,   127,   128,   129,   130,   131,   132,   133,
     134,   135,   136,   137,   138,     0,     0,     0,   139,   140,
       0,   188,   126,   127,   128,   129,   130,   131,   132,   133,
     134,   135,   136,   137,   138,     0,     0,     0,   139,   140,
       0,   361,   118,   119,   120,   121,   122,   123,   124,   125,
       0,     0,     0,     0,     0,     0,     0,     0,     0,     0,
       0,     0,   118,   119,   120,   121,   122,   123,   124,   125,
       0,     0,     0,     0,     0,     0,     0,     0,   126,   127,
     128,   129,   130,   131,   132,   133,   134,   135,   136,   137,
     138,     0,     0,     0,   139,   140,     0,   352,   126,   127,
     128,   129,   130,   131,   132,   133,   134,   135,   136,   137,
     138,     0,     0,     0,   139,   140,   118,   119,   120,   121,
     122,   123,   124,   125,     0,     0,     0,     0,     0,     0,
       0,     0,   118,   119,   120,   121,   122,   123,   124,   125,
       0,     0,     0,     0,     0,     0,     0,     0,     0,     0,
       0,     0,     0,   127,   128,   129,   130,   131,   132,   133,
     134,   135,   136,   137,   138,     0,     0,     0,   139,   140,
     128,   129,   130,   131,   132,   133,   134,   135,   136,   137,
     138,     0,     0,     0,   139,   140,   118,   119,   120,   121,
     122,   123,   124,   125,     0,     0,     0,     0,     0,     0,
     118,   119,   120,   121,   122,   123,   124,   125,     0,     0,
       0,     0,     0,     0,     0,     0,     0,     0,     0,     0,
       0,     0,     0,     0,     0,   129,   130,   131,   132,   133,
     134,   135,   136,   137,   138,     0,     0,     0,   139,   140,
     130,   131,   132,   133,   134,   135,   136,   137,   138,     0,
       0,     0,   139,   140
  };

  const short
  NelSonParser::yycheck_[] =
  {
       0,    27,    15,   165,    77,   177,    79,    80,    27,   183,
      51,     0,    53,     0,     1,    15,     3,     4,     5,     6,
       0,     1,     1,     1,    20,     5,     6,     1,    15,    16,
      17,    31,    19,    20,    21,    22,    23,    24,     5,     6,
      27,     1,     3,    30,    31,     5,     6,    31,     3,    36,
      37,     0,     1,    40,    41,    42,     5,     6,    58,     1,
       5,     6,    65,    69,    51,    52,     1,     5,     6,     1,
       5,     6,    26,    92,    61,     3,     1,    64,     1,    66,
     106,    81,    69,    70,    63,    72,   105,    65,    62,     1,
      93,     3,    72,    18,    72,    18,   268,    81,    72,   356,
      67,    61,   359,   144,     7,    72,     1,   148,     3,    12,
      13,    66,    72,     1,   276,     3,   373,   291,    21,    22,
      23,    24,    25,    72,    27,     1,    61,    72,    63,    71,
      72,    63,   151,    61,    72,     5,     6,    72,     3,     4,
       5,     6,    18,     3,     4,    63,    63,   160,     5,     6,
      15,    16,   324,    65,   167,    15,    16,   329,    72,     1,
     160,     3,    65,    68,   190,    62,    61,   167,   181,   182,
      25,    63,   185,   192,    62,    72,     3,   203,    66,     5,
       6,   181,   182,     5,     6,   185,   205,   359,     5,     6,
      93,    94,     1,     1,     3,     3,     1,    39,     3,    13,
      14,    71,     3,   106,    69,    29,    28,     5,     6,    69,
       1,     1,     3,     3,    71,   118,   119,   120,   121,   122,
     123,   124,    64,   126,   127,   128,   129,   130,   131,   132,
     133,   134,   135,   136,   137,   138,   139,    62,   141,    65,
     143,    62,    15,   146,    28,    59,    60,    72,    65,   152,
     263,    72,    63,    62,    62,    30,    61,    66,    66,    33,
     274,   305,    16,   263,   277,   338,   266,    65,     3,     4,
     270,   289,     1,   299,     3,   178,     1,   277,     3,   152,
      15,    16,   266,   283,   310,   285,   270,   190,    61,    53,
     154,   194,   292,    67,   197,    68,    70,    70,   315,   283,
     203,   285,    61,    77,    63,    79,    80,    61,   292,    68,
     323,    70,    61,   143,    68,    94,    70,   106,    -1,    68,
     320,    70,    96,   323,    -1,    61,   339,    63,    61,   342,
      -1,   331,    68,    -1,    70,    68,   320,    70,    -1,   339,
      -1,    61,   342,   356,    -1,   358,    -1,   331,    68,   362,
      70,    -1,   255,   353,    -1,    -1,   356,    -1,   358,    -1,
     373,    -1,   362,   363,    -1,    61,   366,    -1,    -1,   353,
     370,   371,    68,   373,    70,   375,    -1,   377,   281,   363,
      -1,    61,   366,   286,    -1,    -1,   370,   371,    68,    -1,
      70,   375,   295,   377,    -1,    61,   299,   300,    -1,    61,
     174,   304,    68,   177,    70,    -1,    68,   310,    70,    61,
      -1,    -1,   315,    61,    61,    -1,    68,    61,    70,   193,
      68,    68,    70,    70,    68,   199,    70,    -1,    61,    -1,
      -1,    -1,    -1,    -1,    -1,    68,     1,    70,     3,     4,
       5,     6,    -1,    -1,    -1,    -1,    -1,   350,    -1,    -1,
      15,    16,    17,    18,    19,    -1,    21,    22,    23,    24,
      61,    61,    27,    -1,    -1,    30,    31,    68,    68,    70,
      70,    36,    37,    -1,    61,    40,    41,    42,    -1,   253,
      -1,    68,   256,    70,    -1,    -1,    51,    52,    -1,    -1,
      -1,    -1,    -1,    -1,   268,   269,    61,    -1,    -1,    64,
      -1,    66,    -1,    -1,    69,    70,    -1,    72,     1,    -1,
       3,     4,     5,     6,    -1,    -1,    -1,    -1,    -1,    -1,
      -1,    -1,    15,    16,    17,    18,    19,    -1,    21,    22,
      23,    24,    -1,    -1,    27,    -1,    -1,    30,    31,    -1,
      -1,    -1,    -1,    36,    37,    -1,    -1,    40,    41,    42,
     324,    -1,    -1,    -1,    -1,   329,   330,    -1,    51,    52,
      -1,    -1,    -1,    -1,   338,    -1,    -1,    -1,    61,    -1,
      -1,    64,    -1,    66,    -1,    -1,    69,    70,     1,    72,
       3,     4,     5,     6,    -1,   359,    -1,    -1,    -1,    -1,
      -1,    -1,    15,    16,    17,    -1,    19,    -1,    21,    22,
      23,    24,    -1,    -1,    27,    -1,    -1,    30,    31,    -1,
      -1,    -1,    -1,    36,    37,    -1,    -1,    40,    41,    42,
       3,     4,    -1,    -1,    -1,    -1,    -1,    -1,    51,    52,
      -1,    -1,    15,    16,    -1,    -1,    -1,    -1,    61,    -1,
      23,    64,    -1,    66,    -1,    -1,    69,    70,     1,    72,
      -1,    -1,     5,     6,     7,     8,     9,    10,    11,    12,
      13,    14,     1,    -1,     3,     4,     5,     6,    51,    52,
      -1,    -1,    -1,    -1,    -1,    -1,    15,    16,    61,    -1,
      -1,    64,    65,    66,    23,    -1,    69,    70,    -1,    72,
      43,    44,    45,    46,    47,    48,    49,    50,    51,    52,
      53,    54,    55,     3,     4,    -1,    59,    60,    -1,    -1,
      -1,    -1,    51,    52,    67,    15,    16,    -1,    -1,    72,
      -1,    -1,    61,    23,    -1,    64,    65,    66,    -1,    -1,
      69,    70,     1,    72,     3,     4,     5,     6,    -1,    -1,
      -1,    -1,    -1,    -1,    -1,    -1,    15,    16,    -1,    -1,
      -1,    51,    52,    -1,    23,    -1,    -1,    -1,    -1,    -1,
      -1,    61,    -1,    -1,    64,    -1,    66,    -1,    -1,    69,
      70,    71,    72,    -1,    -1,    -1,    -1,    -1,    -1,    -1,
      -1,    -1,    51,    52,    -1,    -1,    -1,    -1,    -1,    -1,
       0,    -1,    61,     3,     4,    64,    -1,    66,    -1,    -1,
      69,    70,    71,    72,    -1,    15,    16,    17,    -1,    19,
      20,    21,    22,    23,    24,    -1,    -1,    27,    -1,    -1,
      30,    31,    -1,    -1,    -1,    -1,    36,    37,    -1,    -1,
      40,    41,    42,    -1,    -1,    10,    11,    12,    13,    14,
      -1,    51,    52,    -1,    -1,    -1,     0,    -1,    -1,     3,
       4,    61,    -1,    -1,    64,    -1,    66,    -1,    -1,    69,
      70,    15,    16,    17,    -1,    19,    20,    21,    22,    23,
      24,    -1,    -1,    27,    -1,    -1,    30,    31,    53,    54,
      55,    -1,    36,    37,    59,    60,    40,    41,    42,    -1,
      -1,    -1,    -1,    -1,    -1,    -1,    -1,    51,    52,    -1,
      -1,    -1,     0,    -1,    -1,     3,     4,    61,    -1,    -1,
      64,    -1,    66,    -1,    -1,    69,    70,    15,    16,    17,
      -1,    19,    20,    21,    22,    23,    24,    -1,    -1,    27,
      -1,    -1,    30,    31,    -1,    -1,    -1,    -1,    36,    37,
      -1,    -1,    40,    41,    42,    -1,    -1,    -1,    -1,    -1,
      -1,    -1,    -1,    51,    52,    -1,    -1,    -1,     0,    -1,
      -1,     3,     4,    61,    -1,    -1,    64,    -1,    66,    -1,
      -1,    69,    70,    15,    16,    17,    -1,    19,    20,    21,
      22,    23,    24,    -1,    -1,    27,    -1,    -1,    30,    31,
      -1,    -1,    -1,    -1,    36,    37,    -1,    -1,    40,    41,
      42,    -1,    -1,    -1,    -1,    -1,    -1,    -1,    -1,    51,
      52,    -1,    -1,    -1,     0,    -1,    -1,     3,     4,    61,
      -1,    -1,    64,    -1,    66,    -1,    -1,    69,    70,    15,
      16,    17,    -1,    19,    20,    21,    22,    23,    24,    -1,
      -1,    27,    -1,    -1,    30,    31,    -1,    -1,    -1,    -1,
      36,    37,    -1,    -1,    40,    41,    42,    -1,    -1,    -1,
      -1,    -1,    -1,    -1,    -1,    51,    52,    -1,    -1,    -1,
       0,    -1,    -1,     3,     4,    61,    -1,    -1,    64,    -1,
      66,    -1,    -1,    69,    70,    15,    16,    17,    -1,    19,
      20,    21,    22,    23,    24,    -1,    -1,    27,    -1,    -1,
      30,    31,    -1,    -1,    -1,    -1,    36,    37,    -1,    -1,
      40,    41,    42,    -1,    -1,    -1,    -1,    -1,    -1,    -1,
      -1,    51,    52,    -1,    -1,    -1,     0,    -1,    -1,     3,
       4,    61,    -1,    -1,    64,    -1,    66,    -1,    -1,    69,
      70,    15,    16,    17,    -1,    19,    -1,    21,    22,    23,
      24,    -1,    -1,    27,    -1,    -1,    30,    31,    -1,    -1,
      -1,    -1,    36,    37,    -1,    -1,    40,    41,    42,    -1,
      -1,    -1,    -1,    -1,    -1,    -1,    -1,    51,    52,    -1,
      -1,    -1,     0,    -1,    -1,     3,     4,    61,    -1,    -1,
      64,    -1,    66,    -1,    -1,    69,    70,    15,    16,    17,
      -1,    19,    -1,    21,    22,    23,    24,    -1,    -1,    27,
      -1,    -1,    30,    31,    -1,    -1,    -1,    -1,    36,    37,
      -1,    -1,    40,    41,    42,    -1,    -1,    -1,    -1,    -1,
      -1,    -1,    -1,    51,    52,    -1,    -1,    -1,    -1,     1,
      -1,     3,     4,    61,    -1,    -1,    64,    -1,    66,    -1,
      -1,    69,    70,    15,    16,    17,    18,    19,    -1,    21,
      22,    23,    24,    -1,    -1,    27,    -1,    -1,    30,    31,
      32,    -1,    -1,    -1,    36,    37,    -1,    -1,    40,    41,
      42,    -1,    -1,    -1,    -1,    -1,    -1,    -1,    -1,    51,
      52,    -1,    -1,    -1,    -1,    -1,    -1,    -1,    -1,    61,
      -1,    -1,    64,    -1,    66,    -1,    -1,    69,    70,     3,
       4,     5,     6,    -1,    -1,    -1,    -1,    -1,    -1,    -1,
      -1,    15,    16,    17,    -1,    19,    -1,    21,    22,    23,
      24,    -1,    -1,    27,    -1,    -1,    30,    31,    -1,    -1,
      -1,    -1,    36,    37,    -1,    -1,    40,    41,    42,    -1,
      -1,    -1,    -1,    -1,    -1,    -1,    -1,    51,    52,    -1,
      -1,    -1,    -1,    -1,    -1,    -1,     1,    61,     3,     4,
      64,    -1,    66,    -1,    -1,    69,    70,    -1,    72,    -1,
      15,    16,    17,    18,    19,    -1,    21,    22,    23,    24,
      -1,    -1,    27,    -1,    -1,    30,    31,    -1,    -1,    -1,
      -1,    36,    37,    -1,    -1,    40,    41,    42,    -1,    -1,
      -1,    -1,    -1,    -1,    -1,    -1,    51,    52,    -1,    -1,
      -1,    -1,     1,    -1,     3,     4,    61,    -1,    -1,    64,
      -1,    66,    -1,    -1,    69,    70,    15,    16,    17,    18,
      19,    -1,    21,    22,    23,    24,    -1,    -1,    27,    -1,
      -1,    30,    31,    -1,    -1,    -1,    -1,    36,    37,    -1,
      -1,    40,    41,    42,    -1,    -1,    -1,    -1,    -1,    -1,
      -1,    -1,    51,    52,    -1,    -1,    -1,    -1,     1,    -1,
       3,     4,    61,    -1,    -1,    64,    -1,    66,    -1,    -1,
      69,    70,    15,    16,    17,    18,    19,    -1,    21,    22,
      23,    24,    -1,    -1,    27,    -1,    -1,    30,    31,    -1,
      -1,    -1,    -1,    36,    37,    -1,    -1,    40,    41,    42,
      -1,    -1,    -1,    -1,    -1,    -1,    -1,    -1,    51,    52,
      -1,    -1,    -1,    -1,     1,    -1,     3,     4,    61,    -1,
      -1,    64,    -1,    66,    -1,    -1,    69,    70,    15,    16,
      17,    18,    19,    -1,    21,    22,    23,    24,    -1,    -1,
      27,    -1,    -1,    30,    31,    -1,    -1,    -1,    -1,    36,
      37,    -1,    -1,    40,    41,    42,    -1,    -1,    -1,    -1,
      -1,    -1,    -1,    -1,    51,    52,    -1,    -1,    -1,    -1,
       1,    -1,     3,     4,    61,    -1,    -1,    64,    -1,    66,
      -1,    -1,    69,    70,    15,    16,    17,    18,    19,    -1,
      21,    22,    23,    24,    -1,    -1,    27,    -1,    -1,    30,
      31,    -1,    -1,    -1,    -1,    36,    37,    -1,    -1,    40,
      41,    42,    -1,    -1,    -1,    -1,    -1,    -1,    -1,    -1,
      51,    52,    -1,    -1,    -1,    -1,     1,    -1,     3,     4,
      61,    -1,    -1,    64,    -1,    66,    -1,    -1,    69,    70,
      15,    16,    17,    18,    19,    -1,    21,    22,    23,    24,
      -1,    -1,    27,    -1,    -1,    30,    31,    -1,     3,     4,
      -1,    36,    37,    -1,    -1,    40,    41,    42,    -1,    -1,
      15,    16,    -1,    -1,    -1,    -1,    51,    52,    23,    -1,
       3,     4,    -1,    -1,    -1,    -1,    61,    -1,    -1,    64,
      -1,    66,    15,    16,    69,    70,    -1,    -1,    -1,    -1,
      23,    -1,     3,     4,    -1,    -1,    51,    52,    -1,    -1,
      -1,    -1,    -1,    -1,    15,    16,    61,    -1,    -1,    64,
      65,    66,    23,    -1,    69,    70,    -1,    72,    51,    52,
      -1,    -1,     3,     4,    -1,    -1,    -1,    -1,    61,    -1,
      -1,    64,    -1,    66,    15,    16,    69,    70,    71,    72,
      51,    52,    23,    -1,    -1,    -1,    -1,    -1,    -1,    -1,
      61,    -1,    -1,    64,    65,    66,    -1,    -1,    69,    70,
       1,    72,     3,     4,    -1,    -1,    -1,    -1,    -1,    -1,
      51,    52,    -1,    -1,    15,    16,    -1,    -1,    -1,    -1,
      61,    -1,    23,    64,     1,    66,     3,     4,    69,    70,
      71,    72,    -1,    -1,    -1,    -1,    -1,    -1,    15,    16,
       1,    -1,     3,     4,    -1,    -1,    23,    -1,    -1,    -1,
      51,    52,    -1,    -1,    15,    16,     1,    -1,     3,     4,
      61,    -1,    23,    64,    -1,    66,    -1,    -1,    69,    70,
      15,    16,    -1,    -1,    51,    52,    -1,    -1,    23,    -1,
       1,    -1,     3,     4,    61,    -1,    -1,    64,    -1,    66,
      51,    52,    69,    70,    15,    16,     1,    -1,     3,     4,
      61,    -1,    23,    64,    -1,    66,    51,    52,    69,    70,
      15,    16,     1,    -1,     3,     4,    61,    -1,    23,    64,
      -1,    66,    -1,    -1,    69,    70,    15,    16,    -1,    -1,
      51,    52,    -1,    -1,    23,    -1,     1,    -1,     3,     4,
      61,    -1,    -1,    64,    -1,    66,    51,    52,    69,    70,
      15,    16,     1,    -1,     3,     4,    61,    -1,    23,    64,
      -1,    66,    51,    52,    69,    70,    15,    16,     1,    -1,
       3,     4,    61,    -1,    23,    64,    -1,    66,    -1,    -1,
      69,    70,    15,    16,    -1,    -1,    51,    52,    -1,    -1,
      23,    -1,     1,    -1,     3,     4,    61,    -1,    -1,    64,
      -1,    66,    51,    52,    69,    70,    15,    16,     1,    -1,
       3,     4,    61,    -1,    23,    64,    -1,    66,    51,    52,
      69,    70,    15,    16,     1,    -1,     3,     4,    61,    -1,
      23,    64,    -1,    66,    -1,    -1,    69,    70,    15,    16,
      -1,    -1,    51,    52,    -1,    -1,    23,    -1,     1,    -1,
       3,     4,    61,    -1,    -1,    64,    -1,    66,    51,    52,
      69,    70,    15,    16,     1,    -1,     3,     4,    61,    -1,
      23,    64,    -1,    66,    51,    52,    69,    70,    15,    16,
       1,    -1,     3,     4,    61,    -1,    23,    64,    -1,    66,
      -1,    -1,    69,    70,    15,    16,    -1,    -1,    51,    52,
      -1,    -1,    23,    -1,     1,    -1,     3,     4,    61,    -1,
      -1,    64,    -1,    66,    51,    52,    69,    70,    15,    16,
       1,    -1,     3,     4,    61,    -1,    23,    64,    -1,    66,
      51,    52,    69,    70,    15,    16,     1,    -1,     3,     4,
      61,    -1,    23,    64,    -1,    66,    -1,    -1,    69,    70,
      15,    16,    -1,    -1,    51,    52,    -1,    -1,    23,    -1,
       1,    -1,     3,     4,    61,    -1,    -1,    64,    -1,    66,
      51,    52,    69,    70,    15,    16,     1,    -1,     3,     4,
      61,    -1,    23,    64,    -1,    66,    51,    52,    69,    70,
      15,    16,     1,    -1,     3,     4,    61,    -1,    23,    64,
      -1,    66,    -1,    -1,    69,    70,    15,    16,    -1,    -1,
      51,    52,    -1,    -1,    23,    -1,     1,    -1,     3,     4,
      61,    -1,    -1,    64,    -1,    66,    51,    52,    69,    70,
      15,    16,     1,    -1,     3,     4,    61,    -1,    23,    64,
      -1,    66,    51,    52,    69,    70,    15,    16,     1,    -1,
       3,     4,    61,    -1,    23,    64,    -1,    66,    -1,    -1,
      69,    70,    15,    16,    -1,    -1,    51,    52,    -1,    -1,
      23,    -1,     1,    -1,     3,     4,    61,    -1,    -1,    64,
      -1,    66,    51,    52,    69,    70,    15,    16,     1,    -1,
       3,     4,    61,    -1,    23,    64,    -1,    66,    51,    52,
      69,    70,    15,    16,     1,    -1,     3,     4,    61,    -1,
      23,    64,    -1,    66,    -1,    -1,    69,    70,    15,    16,
      -1,    -1,    51,    52,    -1,    -1,    23,    -1,     1,    -1,
       3,     4,    61,    -1,    -1,    64,    -1,    66,    51,    52,
      69,    70,    15,    16,     1,    -1,     3,     4,    61,    -1,
      23,    64,    -1,    66,    51,    52,    69,    70,    15,    16,
       1,    -1,     3,     4,    61,    -1,    23,    64,    -1,    66,
      -1,    -1,    69,    70,    15,    16,    -1,    -1,    51,    52,
      -1,    -1,    23,    -1,     1,    -1,     3,     4,    61,    -1,
      -1,    64,    -1,    66,    51,    52,    69,    70,    15,    16,
       1,    -1,     3,     4,    61,    -1,    23,    64,    -1,    66,
      51,    52,    69,    70,    15,    16,    -1,    -1,    -1,    -1,
      61,    -1,    23,    64,    -1,    66,    -1,    -1,    69,    70,
      -1,    -1,    -1,    -1,    51,    52,    -1,    -1,    -1,    10,
      11,    12,    13,    14,    61,    -1,    -1,    64,    -1,    66,
      51,    52,    69,    70,    10,    11,    12,    13,    14,    -1,
      61,    -1,    -1,    64,    -1,    66,    -1,    -1,    69,    70,
       5,     6,     7,     8,     9,    10,    11,    12,    13,    14,
      51,    52,    53,    54,    55,    -1,    -1,    -1,    59,    60,
      -1,    -1,    -1,    -1,    50,    51,    52,    53,    54,    55,
      -1,    -1,    -1,    59,    60,    -1,    -1,    -1,    43,    44,
      45,    46,    47,    48,    49,    50,    51,    52,    53,    54,
      55,    -1,    -1,    -1,    59,    60,     3,     4,    -1,    -1,
      -1,    -1,    67,    -1,    -1,    -1,    -1,    72,    15,    16,
      17,    18,    19,    -1,    21,    22,    23,    24,    -1,    -1,
      27,    -1,    -1,    30,    31,    -1,    -1,    -1,    -1,    36,
      37,    -1,    -1,    40,    41,    42,    -1,    -1,    -1,    -1,
      -1,    -1,    -1,    -1,    51,    52,    -1,    -1,    -1,    -1,
      -1,    -1,     3,     4,    61,    -1,    -1,    64,    -1,    66,
      -1,    -1,    69,    70,    15,    16,    17,    18,    19,    -1,
      21,    22,    23,    24,    -1,    -1,    27,    -1,    -1,    30,
      31,    -1,    -1,    -1,    -1,    36,    37,    -1,    -1,    40,
      41,    42,    -1,    -1,    -1,    -1,    -1,    -1,    -1,    -1,
      51,    52,    -1,    -1,    -1,    -1,    -1,    -1,     3,     4,
      61,    -1,    -1,    64,    -1,    66,    -1,    -1,    69,    70,
      15,    16,    17,    -1,    19,    -1,    21,    22,    23,    24,
      -1,    -1,    27,    -1,    -1,    30,    31,    -1,    -1,    -1,
      -1,    36,    37,    -1,    -1,    40,    41,    42,    -1,    -1,
      -1,    -1,    -1,    -1,    -1,    -1,    51,    52,    -1,    -1,
      -1,    -1,    -1,    -1,     3,     4,    61,    -1,    -1,    64,
      -1,    66,    -1,    -1,    69,    70,    15,    16,    17,    -1,
      19,    -1,    21,    22,    23,    24,    -1,    -1,    27,    -1,
      -1,    30,    31,    -1,     3,     4,    -1,    36,    37,    -1,
      -1,    40,    41,    42,    -1,    -1,    15,    16,    -1,    -1,
      -1,    -1,    51,    52,    23,    -1,     3,     4,    -1,    -1,
      -1,    -1,    61,    -1,    -1,    64,    -1,    66,    15,    16,
      69,    70,    -1,    -1,    -1,    -1,    23,    -1,     3,     4,
      -1,    50,    51,    52,    -1,    54,    -1,    -1,    -1,    -1,
      15,    16,    61,    62,    -1,    64,    -1,    66,    23,    -1,
      69,    70,    -1,    50,    51,    52,    -1,    54,    -1,    -1,
      -1,    -1,    -1,    -1,    61,    -1,    -1,    64,    -1,    66,
      -1,    -1,    69,    70,    -1,    -1,    51,    52,    -1,    -1,
      -1,    -1,    -1,    -1,    -1,    -1,    61,    -1,    -1,    64,
       1,    66,    -1,    -1,    69,    70,     7,     8,     9,    10,
      11,    12,    13,    14,    -1,    -1,    -1,    -1,    -1,    -1,
       1,    -1,    -1,    -1,    -1,    -1,     7,     8,     9,    10,
      11,    12,    13,    14,    -1,    -1,    -1,    -1,    -1,    -1,
      -1,    -1,    43,    44,    45,    46,    47,    48,    49,    50,
      51,    52,    53,    54,    55,    -1,    -1,    -1,    59,    60,
      -1,    62,    43,    44,    45,    46,    47,    48,    49,    50,
      51,    52,    53,    54,    55,    -1,    -1,    -1,    59,    60,
      -1,    62,     7,     8,     9,    10,    11,    12,    13,    14,
      -1,    -1,    -1,    -1,    -1,    -1,    -1,    -1,    -1,    -1,
      -1,    -1,     7,     8,     9,    10,    11,    12,    13,    14,
      -1,    -1,    -1,    -1,    -1,    -1,    -1,    -1,    43,    44,
      45,    46,    47,    48,    49,    50,    51,    52,    53,    54,
      55,    -1,    -1,    -1,    59,    60,    -1,    62,    43,    44,
      45,    46,    47,    48,    49,    50,    51,    52,    53,    54,
      55,    -1,    -1,    -1,    59,    60,     7,     8,     9,    10,
      11,    12,    13,    14,    -1,    -1,    -1,    -1,    -1,    -1,
      -1,    -1,     7,     8,     9,    10,    11,    12,    13,    14,
      -1,    -1,    -1,    -1,    -1,    -1,    -1,    -1,    -1,    -1,
      -1,    -1,    -1,    44,    45,    46,    47,    48,    49,    50,
      51,    52,    53,    54,    55,    -1,    -1,    -1,    59,    60,
      45,    46,    47,    48,    49,    50,    51,    52,    53,    54,
      55,    -1,    -1,    -1,    59,    60,     7,     8,     9,    10,
      11,    12,    13,    14,    -1,    -1,    -1,    -1,    -1,    -1,
       7,     8,     9,    10,    11,    12,    13,    14,    -1,    -1,
      -1,    -1,    -1,    -1,    -1,    -1,    -1,    -1,    -1,    -1,
      -1,    -1,    -1,    -1,    -1,    46,    47,    48,    49,    50,
      51,    52,    53,    54,    55,    -1,    -1,    -1,    59,    60,
      47,    48,    49,    50,    51,    52,    53,    54,    55,    -1,
      -1,    -1,    59,    60
  };

  const unsigned char
  NelSonParser::yystos_[] =
  {
       0,     1,     3,     4,    15,    16,    17,    19,    20,    21,
      22,    23,    24,    27,    30,    31,    36,    37,    40,    41,
      42,    51,    52,    61,    64,    66,    69,    70,    74,    75,
      77,    84,    85,    86,    87,    88,    89,    90,    91,    92,
      93,    94,    96,   104,   106,   107,   113,   114,   115,   117,
     118,   119,   120,   131,     3,     4,    15,    16,    69,    15,
      16,     1,     3,    15,    16,    64,   108,   115,   120,     1,
       3,    39,    64,    79,     1,     3,    61,   105,     1,   115,
     115,    84,   115,   115,     1,   115,     1,     5,     6,    65,
      72,   115,   126,   127,   128,   129,   130,     1,   115,     1,
       3,    61,   116,     1,    71,   125,   127,   129,     0,    75,
      85,     5,     6,   128,     3,     4,    15,    16,     7,     8,
       9,    10,    11,    12,    13,    14,    43,    44,    45,    46,
      47,    48,    49,    50,    51,    52,    53,    54,    55,    59,
      60,    61,    68,    70,   121,   122,    63,   122,   121,     3,
     120,   126,    26,   109,   110,   111,     1,     5,     6,    67,
      98,   128,     1,     5,     6,    61,    63,    76,    99,   128,
      63,     1,     3,    65,    80,    81,     1,     3,    63,     1,
       3,    98,    98,    97,    98,    32,    95,     1,    62,    65,
     127,    65,   126,   130,   128,     1,     3,    62,    66,    82,
      83,    68,    71,   127,    71,   125,     1,   115,     1,   115,
       1,   115,     1,   115,     1,   115,     1,   115,     1,   115,
       1,   115,     1,   115,     1,   115,     1,   115,     1,   115,
       1,   115,     1,   115,     1,   115,     1,   115,     1,   115,
       1,   115,     1,   115,     1,   115,     1,   115,    50,    54,
      62,   115,   123,   124,     3,    61,   124,   122,     1,   115,
      65,     1,   108,    25,   112,   111,    84,     1,    62,    82,
      84,    63,     1,    65,   128,     1,    61,    76,     1,   115,
       1,    63,    18,    84,    18,    84,    28,    99,   100,   101,
     102,     3,    84,     1,    18,    63,    65,   129,    65,   127,
     128,   115,     1,   115,    62,   128,     3,    71,   129,    71,
     127,     1,     3,     1,    62,   128,   115,     1,    71,     1,
      84,     1,    18,    76,    62,     1,    63,    81,     1,    62,
      82,    84,     1,   115,     1,    18,     1,    18,   115,    29,
     103,   102,    99,     1,   115,    65,     1,   115,    83,    71,
      63,   123,    62,    84,     0,     1,    76,    78,    76,    62,
       1,    62,    98,    84,     1,    18,    84,     1,   115,    78,
      84,    84,     1,    76,    78,    84,    78,    84
  };

  const unsigned char
  NelSonParser::yyr1_[] =
  {
       0,    73,    74,    74,    74,    74,    75,    75,    75,    75,
      75,    75,    75,    75,    75,    75,    75,    75,    75,    75,
      75,    75,    75,    75,    76,    76,    77,    77,    78,    79,
      79,    79,    79,    79,    79,    79,    79,    80,    80,    81,
      82,    82,    83,    83,    84,    84,    85,    85,    85,    86,
      86,    86,    86,    86,    86,    86,    86,    86,    86,    86,
      86,    86,    86,    86,    86,    86,    87,    88,    89,    89,
      89,    89,    89,    89,    89,    89,    89,    89,    89,    90,
      91,    92,    93,    94,    94,    95,    95,    95,    95,    96,
      96,    97,    97,    98,    98,    98,    98,    99,    99,   100,
     100,   101,   101,   102,   102,   103,   103,   103,   104,   104,
     104,   105,   105,   105,   105,   105,   105,   105,   105,   105,
     106,   106,   106,   106,   107,   107,   107,   108,   108,   108,
     109,   109,   110,   110,   111,   111,   112,   112,   112,   113,
     113,   114,   114,   115,   115,   115,   115,   115,   115,   115,
     115,   115,   115,   115,   115,   115,   115,   115,   115,   115,
     115,   115,   115,   115,   115,   115,   115,   115,   115,   115,
     115,   115,   115,   115,   115,   115,   115,   115,   115,   115,
     115,   115,   115,   115,   115,   115,   115,   115,   115,   115,
     115,   115,   115,   115,   115,   116,   116,   117,   117,   117,
     117,   117,   117,   117,   118,   118,   118,   118,   118,   118,
     118,   118,   118,   118,   118,   118,   118,   118,   118,   118,
     118,   118,   118,   118,   118,   119,   119,   119,   119,   119,
     119,   119,   119,   119,   119,   119,   119,   119,   119,   120,
     120,   121,   121,   122,   122,   122,   122,   122,   122,   122,
     123,   123,   123,   123,   123,   123,   124,   124,   125,   125,
     126,   126,   127,   127,   128,   129,   129,   129,   129,   130,
     130,   131,   131,   131
  };

  const signed char
  NelSonParser::yyr2_[] =
  {
       0,     2,     1,     1,     0,     1,     8,     7,     5,     4,
       7,     6,     8,     7,     7,     6,     2,     3,     4,     6,
       3,     4,     5,     7,     1,     1,     1,     2,     1,     2,
       2,     4,     3,     2,     2,     3,     4,     1,     3,     1,
       1,     3,     1,     1,     1,     2,     2,     2,     2,     1,
       1,     0,     1,     1,     1,     1,     1,     1,     1,     1,
       1,     1,     1,     1,     1,     1,     1,     1,     1,     2,
       2,     2,     2,     2,     2,     2,     2,     2,     2,     1,
       1,     1,     1,     4,     4,     4,     3,     2,     0,     6,
       6,     1,     2,     1,     1,     1,     1,     1,     1,     0,
       1,     1,     2,     4,     3,     2,     1,     0,     4,     5,
       5,     5,     3,     1,     5,     4,     3,     2,     3,     1,
       4,     5,     2,     5,     5,     2,     5,     3,     2,     2,
       0,     1,     1,     2,     2,     2,     2,     0,     2,     3,
       3,     5,     5,     3,     3,     1,     3,     3,     3,     3,
       3,     3,     3,     3,     3,     3,     3,     3,     3,     3,
       3,     3,     3,     3,     3,     3,     3,     3,     3,     3,
       3,     3,     3,     3,     3,     3,     3,     3,     3,     3,
       3,     3,     2,     2,     2,     2,     3,     3,     3,     3,
       2,     2,     2,     2,     1,     1,     3,     2,     5,     4,
       2,     3,     5,     4,     1,     1,     1,     1,     1,     1,
       3,     3,     2,     4,     4,     5,     2,     3,     3,     4,
       4,     5,     2,     3,     2,     1,     1,     3,     4,     4,
       5,     2,     3,     3,     4,     4,     5,     2,     3,     1,
       2,     1,     2,     3,     2,     3,     3,     3,     2,     4,
       1,     1,     4,     4,     2,     2,     1,     3,     1,     3,
       1,     3,     1,     1,     1,     1,     2,     2,     3,     1,
       3,     3,     3,     2
  };


#if YYDEBUG
  // YYTNAME[SYMBOL-NUM] -- String name of the symbol SYMBOL-NUM.
  // First, the terminals, then, starting at \a YYNTOKENS, nonterminals.
  const char*
  const NelSonParser::yytname_[] =
  {
  "\"end of file\"", "error", "\"invalid token\"", "IDENT", "NUMERIC",
  "ENDQSTMNT", "ENDSTMNT", "LE", "GE", "EQ", "DOTTIMES", "DOTRDIV",
  "DOTLDIV", "DOTPOWER", "DOTTRANSPOSE", "CHARACTER", "STRING",
  "SPECIALCALL", "END", "IF", "FUNCTION", "FOR", "BREAK", "MAGICEND",
  "WHILE", "ELSE", "ELSEIF", "SWITCH", "CASE", "OTHERWISE", "CONTINUE",
  "TRY", "CATCH", "FIELD", "REFLPAREN", "REFRPAREN", "KEYBOARD", "RETURN",
  "VARARGIN", "VARARGOUT", "ABORT", "ENDFUNCTION", "ARGUMENTS", "SOR",
  "SAND", "'|'", "'&'", "'<'", "'>'", "NE", "':'", "'+'", "'-'", "'*'",
  "'/'", "'\\\\'", "POS", "NEG", "NOT", "'^'", "'\\''", "'('", "')'",
  "'='", "'['", "']'", "'~'", "';'", "'.'", "'@'", "'{'", "'}'", "','",
  "$accept", "program", "functionDef", "functionSignatureTerminator",
  "functionDefList", "emptyFunctionBody", "returnDeclaration",
  "argumentList", "argument", "inputArgumentList", "inputArgument",
  "statementList", "statement", "statementType", "argumentsStatement",
  "functionTerminatorStatement", "specialSyntaxStatement",
  "returnStatement", "pauseStatement", "continueStatement",
  "breakStatement", "tryStatement", "optionalCatch", "switchStatement",
  "switchExprTerminator", "optionalEndStatement", "newLine", "caseBlock",
  "caseList", "caseStatement", "otherwiseClause", "forStatement",
  "forIndexExpression", "whileStatement", "ifStatement",
  "conditionedStatement", "elseIfBlock", "elseIfStatementList",
  "elseIfStatement", "elseStatement", "assignmentStatement",
  "multiFunctionCall", "expr", "namedHandleTarget", "anonymousFunction",
  "terminal", "postfixableLiteral", "symbRefList", "postfixRefList",
  "symbRef", "indexElement", "indexList", "cellDef", "matrixDef",
  "rowSeparator", "columnSep", "rowDef", "rowElements", "parenExpr", YY_NULLPTR
  };
#endif


#if YYDEBUG
  const short
  NelSonParser::yyrline_[] =
  {
       0,    93,    93,    94,    94,    95,    99,   106,   114,   122,
     131,   139,   148,   156,   165,   173,   182,   183,   184,   185,
     186,   187,   188,   189,   196,   197,   201,   202,   206,   213,
     214,   215,   216,   217,   218,   219,   220,   224,   225,   229,
     233,   234,   238,   239,   243,   244,   248,   252,   256,   263,
     264,   265,   266,   267,   268,   269,   270,   271,   272,   273,
     274,   275,   276,   277,   278,   279,   283,   287,   290,   291,
     292,   293,   294,   295,   296,   297,   298,   299,   300,   303,
     307,   311,   314,   318,   324,   329,   333,   340,   341,   345,
     351,   362,   363,   367,   368,   369,   370,   374,   375,   380,
     381,   385,   389,   395,   398,   404,   407,   410,   416,   420,
     425,   430,   431,   432,   434,   435,   436,   437,   438,   439,
     443,   447,   452,   453,   457,   463,   464,   468,   471,   474,
     478,   479,   483,   487,   493,   496,   500,   503,   504,   508,
     509,   513,   516,   520,   521,   522,   523,   524,   525,   526,
     527,   528,   529,   530,   531,   532,   533,   534,   535,   536,
     537,   538,   539,   540,   541,   542,   543,   544,   545,   546,
     547,   548,   549,   550,   551,   552,   553,   554,   555,   556,
     557,   558,   559,   560,   561,   562,   563,   564,   565,   566,
     567,   568,   569,   570,   571,   575,   576,   580,   581,   582,
     583,   584,   585,   586,   589,   590,   591,   592,   593,   594,
     595,   596,   597,   598,   599,   600,   601,   602,   603,   604,
     605,   606,   607,   608,   609,   613,   614,   615,   616,   617,
     618,   619,   620,   621,   622,   623,   624,   625,   626,   630,
     631,   635,   636,   640,   641,   642,   643,   644,   645,   646,
     650,   651,   652,   653,   654,   655,   659,   660,   664,   665,
     669,   670,   674,   675,   679,   683,   684,   685,   686,   690,
     691,   696,   697,   698
  };

  void
  NelSonParser::yy_stack_print_ () const
  {
    *yycdebug_ << "Stack now";
    for (stack_type::const_iterator
           i = yystack_.begin (),
           i_end = yystack_.end ();
         i != i_end; ++i)
      *yycdebug_ << ' ' << int (i->state);
    *yycdebug_ << '\n';
  }

  void
  NelSonParser::yy_reduce_print_ (int yyrule) const
  {
    int yylno = yyrline_[yyrule];
    int yynrhs = yyr2_[yyrule];
    // Print the symbols being reduced, and their result.
    *yycdebug_ << "Reducing stack by rule " << yyrule - 1
               << " (line " << yylno << "):\n";
    // The symbols being reduced.
    for (int yyi = 0; yyi < yynrhs; yyi++)
      YY_SYMBOL_PRINT ("   $" << yyi + 1 << " =",
                       yystack_[(yynrhs) - (yyi + 1)]);
  }
#endif // YYDEBUG

  NelSonParser::symbol_kind_type
  NelSonParser::yytranslate_ (int t) YY_NOEXCEPT
  {
    // YYTRANSLATE[TOKEN-NUM] -- Symbol number corresponding to
    // TOKEN-NUM as returned by yylex.
    static
    const signed char
    translate_table[] =
    {
       0,     2,     2,     2,     2,     2,     2,     2,     2,     2,
       2,     2,     2,     2,     2,     2,     2,     2,     2,     2,
       2,     2,     2,     2,     2,     2,     2,     2,     2,     2,
       2,     2,     2,     2,     2,     2,     2,     2,    46,    60,
      61,    62,    53,    51,    72,    52,    68,    54,     2,     2,
       2,     2,     2,     2,     2,     2,     2,     2,    50,    67,
      47,    63,    48,     2,    69,     2,     2,     2,     2,     2,
       2,     2,     2,     2,     2,     2,     2,     2,     2,     2,
       2,     2,     2,     2,     2,     2,     2,     2,     2,     2,
       2,    64,    55,    65,    59,     2,     2,     2,     2,     2,
       2,     2,     2,     2,     2,     2,     2,     2,     2,     2,
       2,     2,     2,     2,     2,     2,     2,     2,     2,     2,
       2,     2,     2,    70,    45,    71,    66,     2,     2,     2,
       2,     2,     2,     2,     2,     2,     2,     2,     2,     2,
       2,     2,     2,     2,     2,     2,     2,     2,     2,     2,
       2,     2,     2,     2,     2,     2,     2,     2,     2,     2,
       2,     2,     2,     2,     2,     2,     2,     2,     2,     2,
       2,     2,     2,     2,     2,     2,     2,     2,     2,     2,
       2,     2,     2,     2,     2,     2,     2,     2,     2,     2,
       2,     2,     2,     2,     2,     2,     2,     2,     2,     2,
       2,     2,     2,     2,     2,     2,     2,     2,     2,     2,
       2,     2,     2,     2,     2,     2,     2,     2,     2,     2,
       2,     2,     2,     2,     2,     2,     2,     2,     2,     2,
       2,     2,     2,     2,     2,     2,     2,     2,     2,     2,
       2,     2,     2,     2,     2,     2,     2,     2,     2,     2,
       2,     2,     2,     2,     2,     2,     1,     2,     3,     4,
       5,     6,     7,     8,     9,    10,    11,    12,    13,    14,
      15,    16,    17,    18,    19,    20,    21,    22,    23,    24,
      25,    26,    27,    28,    29,    30,    31,    32,    33,    34,
      35,    36,    37,    38,    39,    40,    41,    42,    43,    44,
      49,    56,    57,    58
    };
    // Last valid token kind.
    const int code_max = 303;

    if (t <= 0)
      return symbol_kind::S_YYEOF;
    else if (t <= code_max)
      return static_cast <symbol_kind_type> (translate_table[t]);
    else
      return symbol_kind::S_YYUNDEF;
  }

#line 5 "modules/interpreter/src/grammar/NelSonParserCpp.yxx"
} // Nelson
#line 3294 "modules/interpreter/src/grammar/NelSonParserCpp.cpp"

#line 700 "modules/interpreter/src/grammar/NelSonParserCpp.yxx"

//=============================================================================
namespace Nelson {
//=============================================================================
  int callyyparse(LexerContext& lexerContext, ParserContext& parserContext) {
    NelSonParser parser(lexerContext, parserContext);
    return parser.parse();
  }

  static int yylex(ParserValue* semanticValue, Nelson::LexerContext& lexerContext) {
    int token = ::yylex(lexerContext);
    if (token > 0) {
      *semanticValue = ::yylval;
    }
    return token;
  }

  void NelSonParser::error(const std::string& message) {
    const int column = lexerContext.linestart == nullptr
        ? 0
        : static_cast<int>(lexerContext.datap - lexerContext.linestart + 1);
    setParserDiagnostic(message, lexerContext.lineNumber + 1, column);
  }
//=============================================================================
}
//=============================================================================
// clang-format on
