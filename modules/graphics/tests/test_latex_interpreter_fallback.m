%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
% <--WEIGHT 2-->
% <--ADV-CLI MODE-->
%=============================================================================
% The 'latex' interpreter sets math between $...$ and $$...$$; a string it
% cannot read (an unknown command such as \mathbb, a command outside math, an
% unbalanced dollar or brace) is drawn as it is, like the 'none' interpreter.
%=============================================================================
f = figure('Visible', 'off');
ax = axes('Parent', f);
%=============================================================================
% 'latex' is an accepted Interpreter value and leaves String untouched.
t = text(0.5, 0.5, '$\alpha_0$', 'Interpreter', 'latex');
assert_isequal(get(t, 'Interpreter'), 'latex');
assert_isequal(get(t, 'String'), '$\alpha_0$');
%=============================================================================
% The math is set: narrower than the same string drawn verbatim.
tl = text(0.5, 0.5, '$x$', 'Interpreter', 'latex');
tn = text(0.5, 0.5, '$x$', 'Interpreter', 'none');
extentLatex = get(tl, 'Extent');
extentNone = get(tn, 'Extent');
assert_istrue(extentLatex(3) < extentNone(3));
%=============================================================================
% Strings the interpreter cannot read are drawn as they are.
unreadable = {'\alpha', '$\mathbb{R}$', '$x', '$x^$', '${x$', '$\unknown{x}$'};
for k = 1:numel(unreadable)
  tl = text(0.5, 0.5, unreadable{k}, 'Interpreter', 'latex', 'Units', 'pixels');
  tn = text(0.5, 0.5, unreadable{k}, 'Interpreter', 'none', 'Units', 'pixels');
  asserts.isapprox(get(tl, 'Extent'), get(tn, 'Extent'), 0, 1e-6);
  delete(tl);
  delete(tn);
end
%=============================================================================
% Rendering through getframe does not error.
title('$\int_0^\infty e^{-x^2}\,dx = \frac{\sqrt{\pi}}{2}$', 'Interpreter', 'latex');
frame = getframe(f);
assert_istrue(size(frame.cdata, 3) == 3);
assert_istrue(all(size(frame.cdata) > 0));
%=============================================================================
