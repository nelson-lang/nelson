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
% uilabel, uibutton, uiradiobutton and uitogglebutton send their 'tex' or
% 'latex' Interpreter to the page, which sets their text as math; 'none' sends
% nothing. The layout of the math rides along for the picture of the figure:
% glyphs (the italic x and its raised 2) and, for a fraction, its bar. An
% 'html' text goes as markup, with no math.
%=============================================================================
u = uifigure('Visible', 'off');
l = uilabel(u, 'Text', '$x^2$', 'Interpreter', 'latex');
b = uibutton(u, 'Text', 'x^2', 'Interpreter', 'tex');
n = uilabel(u, 'Text', '$x^2$');
f = uilabel(u, 'Text', '$\frac{a}{b}$', 'Interpreter', 'latex');
h = uilabel(u, 'Text', '<b>x^2</b>', 'Interpreter', 'html');
s = jsondecode(char(__web_display_list__(u)));
controls = s.controls;
if ~iscell(controls)
  controls = num2cell(controls);
end
found = struct('latex', false, 'tex', false, 'none', false, 'frac', false, 'html', false);
for k = 1:numel(controls)
  c = controls{k};
  hasInterpreter = isfield(c, 'data') && isstruct(c.data) && isfield(c.data, 'interpreter');
  if strcmp(c.text, '$x^2$') && hasInterpreter
    asserts.isequal(c.data.interpreter, 'latex');
    runs = c.data.math.runs;
    asserts.isequal({runs.t}, {'x', '2'});
    asserts.istrue(runs(1).italic);
    asserts.istrue(runs(2).y > 0);
    asserts.istrue(runs(2).size < runs(1).size);
    asserts.istrue(c.data.math.width > 0);
    found.latex = true;
  elseif strcmp(c.text, 'x^2')
    asserts.isequal(c.data.interpreter, 'tex');
    asserts.isequal(numel(c.data.math.runs), 2);
    found.tex = true;
  elseif strcmp(c.text, '$\frac{a}{b}$')
    asserts.isequal(size(c.data.math.rules, 1), 1);
    asserts.istrue(c.data.math.ascent > c.data.math.runs(1).size);
    found.frac = true;
  elseif strcmp(c.text, '<b>x^2</b>')
    asserts.isequal(c.data.interpreter, 'html');
    asserts.isfalse(isfield(c.data, 'math'));
    found.html = true;
  elseif strcmp(c.text, '$x^2$')
    found.none = true;
  end
end
asserts.istrue(found.latex);
asserts.istrue(found.tex);
asserts.istrue(found.none);
asserts.istrue(found.frac);
asserts.istrue(found.html);
%=============================================================================
