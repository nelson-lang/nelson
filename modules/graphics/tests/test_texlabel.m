%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
% <--ADV-CLI MODE-->
%=============================================================================
% names and numbers in braces, products as spaces
asserts.isequal(texlabel('sin(x)'), '{sin}({x})');
asserts.isequal(texlabel('y = 3*x + 2'), '{y} = {3} {x} + {2}');
asserts.isequal(texlabel('1.5*x'), '{1.5} {x}');
asserts.isequal(texlabel('a.*b'), '{a} {b}');
asserts.isequal(texlabel('a./b'), '{a}/{b}');
asserts.isequal(texlabel('a.^2'), '{a}^{2}');
asserts.isequal(texlabel('a.\b'), '{a}.\{b}');
asserts.isequal(texlabel('f(x,y)'), '{f}({x},{y})');
asserts.isequal(texlabel('x.y'), '{x.y}');
asserts.isequal(texlabel('.5'), '{.5}');
asserts.isequal(texlabel('1e-3'), '{1e}-{3}');
asserts.isequal(texlabel('  x  '), '  {x}  ');
%=============================================================================
% greek names
asserts.isequal(texlabel('alpha*beta'), '{\alpha} {\beta}');
asserts.isequal(texlabel('Gamma(n)'), '{\Gamma}({n})');
asserts.isequal(texlabel('pi*r^2'), '{\pi} {r}^{2}');
asserts.isequal(texlabel('Alpha'), '{Alpha}');
asserts.isequal(texlabel('omicron'), '{omicron}');
asserts.isequal(texlabel('varphi'), '{varphi}');
asserts.isequal(texlabel('alphabeta'), '{alphabeta}');
asserts.isequal(texlabel('alpha.beta'), '{\alpha.beta}');
asserts.isequal(texlabel('deltaT'), '{deltaT}');
%=============================================================================
% digits after the leading letters are a subscript
asserts.isequal(texlabel('theta1'), '{\theta_{1}}');
asserts.isequal(texlabel('alpha2beta'), '{\alpha_{2beta}}');
asserts.isequal(texlabel('x12y'), '{x_{12y}}');
asserts.isequal(texlabel('x1.5'), '{x_{1}.5}');
asserts.isequal(texlabel('2x'), '{2x}');
asserts.isequal(texlabel('z1_2'), '{z_{1}}_{2}');
%=============================================================================
% exponents in parentheses become groups
asserts.isequal(texlabel('lambda^(n+1)'), '{\lambda}^{{n}+{1}}');
asserts.isequal(texlabel('x^(y^(z))'), '{x}^{{y}^{{z}}}');
asserts.isequal(texlabel('x^(a)(b)'), '{x}^{{a}}({b})');
asserts.isequal(texlabel('x^(a))'), '{x}^{{a}})');
asserts.isequal(texlabel('x^ (a)'), '{x}^ ({a})');
asserts.isequal(texlabel('x_(i+1)'), '{x}_({i}+{1})');
asserts.isequal(texlabel('x^-1'), '{x}^-{1}');
asserts.isequal(texlabel('x^{2}'), '{x}^{{2}}');
% a function call in an exponent keeps its parentheses inside the group
asserts.isequal(texlabel('x^sin(y)+1'), '{x}^{{sin}({y})}+{1}');
asserts.isequal(texlabel('e^cos(x)^2'), '{e}^{{cos}({x})}^{2}');
asserts.isequal(texlabel('x^f(g(y))'), '{x}^{{f}({g}({y}))}');
asserts.isequal(texlabel('x^a_b(c)'), '{x}^{{a}_{b}({c})}');
asserts.isequal(texlabel('x^a.b(c)'), '{x}^{a.b}({c})');
asserts.isequal(texlabel('x^a (b)'), '{x}^{a} ({b})');
%=============================================================================
% literal: names as written, underscores shown
asserts.isequal(texlabel('alpha_beta', 'literal'), '{alpha}\_{beta}');
asserts.isequal(texlabel('theta1^(2)', 'literal'), '{theta1}^{{2}}');
asserts.isequal(texlabel('x__y', 'literal'), '{x}\_\_{y}');
asserts.isequal(texlabel('alpha_1', "literal"), '{alpha}\_{1}');
%=============================================================================
% string input gives a character vector; empty gives empty
asserts.isequal(texlabel("x^2"), '{x}^{2}');
asserts.isequal(texlabel(''), '');
asserts.isequal(size(texlabel('')), [0 0]);
%=============================================================================
msg = 'Input must be a character vector or string scalar.';
assert_checkerror('texlabel(5)', msg, 'Nelson:texlabel:invalidInput');
assert_checkerror('texlabel([''ab''; ''cd''])', msg, 'Nelson:texlabel:invalidInput');
assert_checkerror('texlabel({''a''})', msg, 'Nelson:texlabel:invalidInput');
assert_checkerror('texlabel(["a", "b"])', msg, 'Nelson:texlabel:invalidInput');
msg = 'Second argument must be ''literal''.';
assert_checkerror('texlabel(''x'', ''bad'')', msg, 'Nelson:texlabel:invalidOption');
assert_checkerror('texlabel(''x'', ''LITERAL'')', msg, 'Nelson:texlabel:invalidOption');
msg = 'Unbalanced parentheses in exponent.';
assert_checkerror('texlabel(''x^(a'')', msg, 'Nelson:texlabel:unbalancedParentheses');
assert_checkerror('texlabel(''x^a(b'')', msg, 'Nelson:texlabel:unbalancedParentheses');
%=============================================================================
% the label shows as TeX in a title
f = figure('Visible', 'off');
title(texlabel('omega_0*t'));
asserts.isequal(get(get(gca(), 'Title'), 'String'), '{\omega}_{0} {t}');
close(f);
%=============================================================================
