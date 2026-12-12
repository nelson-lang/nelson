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
% 'html' text goes as markup; its picture is laid out as runs in bold, italic
% and color, as the reference draws it.
%=============================================================================
u = uifigure('Visible', 'off');
l = uilabel(u, 'Text', '$x^2$', 'Interpreter', 'latex');
b = uibutton(u, 'Text', 'x^2', 'Interpreter', 'tex');
n = uilabel(u, 'Text', '$x^2$');
f = uilabel(u, 'Text', '$\frac{a}{b}$', 'Interpreter', 'latex');
h = uilabel(u, 'Text', '<b>x^2</b>', 'Interpreter', 'html');
s = jsondecode(char(nelson.graphics.internal.webDisplayList(u)));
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
    % no script in an 'html' text: one bold run
    asserts.isequal({c.data.math.runs.t}, {'x^2'});
    asserts.istrue(c.data.math.runs(1).bold);
    asserts.isequal(c.data.math.runs(1).y, 0);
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
% the runs of an 'html' text and of a \color in a 'tex' text carry their color
u = uifigure('Visible', 'off');
texts = {'<b>Bold</b> plain <font color="red">red</font> <i>it</i>', ...
  'a  x  <font color="#00f">b</font>', ...
  '<span style="color:blue;font-weight:bold">blue</span>', ...
  'one<br>two', 'x^2 \color{red}red'};
for k = 1:numel(texts) - 1
  uilabel(u, 'Text', texts{k}, 'Interpreter', 'html', 'FontSize', 20);
end
uilabel(u, 'Text', texts{end}, 'Interpreter', 'tex', 'FontSize', 20);
s = jsondecode(char(nelson.graphics.internal.webDisplayList(u)));
controls = s.controls;
if ~iscell(controls)
  controls = num2cell(controls);
end
math = cell(1, numel(texts));
for k = 1:numel(controls)
  c = controls{k};
  index = find(strcmp(texts, c.text));
  if ~isempty(index) && isfield(c, 'data') && isstruct(c.data) && isfield(c.data, 'math')
    math{index} = controls{k}.data.math;
  end
end
% the spaces alone between two tags are left out, those inside a text kept
runs = mathRuns(math{1});
asserts.isequal({runs.t}, {'Bold', ' plain ', 'red', 'it'});
asserts.isequal([runs.bold], [true, false, false, false]);
asserts.isequal([runs.italic], [false, false, false, true]);
asserts.isequal(runs(3).color, '#ff0000');
asserts.istrue(isempty(runs(1).color));
asserts.istrue(all(diff([runs.x]) > 0));
asserts.istrue(math{1}.width > runs(4).x);
runs = mathRuns(math{2});
asserts.isequal({runs.t}, {'a  x  ', 'b'});
asserts.isequal(runs(2).color, '#0000ff');
% a style attribute is not drawn
runs = mathRuns(math{3});
asserts.isequal({runs.t}, {'blue'});
asserts.isfalse(runs(1).bold);
% a text on two lines is drawn as it is shown
asserts.istrue(isempty(math{4}));
% the \color of a 'tex' text
runs = mathRuns(math{5});
asserts.isequal(runs(end).color, '#ff0000');
close(u);
%=============================================================================
% the picture of the figure shows the red run in red, the rest in the text color
u = uifigure('Visible', 'off', 'Position', [100 100 300 80]);
uilabel(u, 'Position', [10 20 280 40], 'FontSize', 20, 'Interpreter', 'html', ...
  'Text', 'plain <font color="red">red</font>');
filename = [tempname(), '.png'];
exportapp(u, filename);
close(u);
img = double(imread(filename));
delete(filename);
red = img(:, :, 1) > 200 & img(:, :, 2) < 80 & img(:, :, 3) < 80;
dark = all(img < 100, 3);
asserts.istrue(nnz(red) > 20);
asserts.istrue(nnz(dark) > 20);
% the red ink is right of the dark one
[~, redColumns] = find(red);
[~, darkColumns] = find(dark);
asserts.istrue(min(redColumns) > max(darkColumns));
%=============================================================================
function runs = mathRuns(math)
  % the runs of a layout as one array, a run without its own color having ''
  runs = math.runs;
  if ~iscell(runs)
    runs = num2cell(runs);
  end
  for k = 1:numel(runs)
    if ~isfield(runs{k}, 'color')
      runs{k}.color = '';
    end
    runs{k} = orderfields(runs{k});
  end
  runs = [runs{:}];
end
%=============================================================================
