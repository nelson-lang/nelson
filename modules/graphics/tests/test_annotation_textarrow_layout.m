%=============================================================================
% Copyright (c) 2026-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
% <--ADV-CLI MODE-->
%=============================================================================
% The text of a text arrow: placed at the tail away from the head, its alignments
% following the arrow until set, its color following Color until set, and its box
% measured as it is drawn.
%=============================================================================
function test_annotation_textarrow_layout()
  checkAlignmentsFollowTheArrow();
  checkAlignmentsSetStay();
  checkTextColorFollowsColor();
  checkMeasuredBox();
  checkCopyKeepsModes();
end
%=============================================================================
function f = newFigure()
  f = figure('Visible', 'off', 'Position', [100 100 560 420]);
end
%=============================================================================
function checkAlignmentsFollowTheArrow()
  f = newFigure();
  % the direction of the tail seen from the head, in pixels, and the alignments
  cases = {0, 'left', 'middle'; 29, 'left', 'middle'; 31, 'left', 'bottom'; ...
    59, 'left', 'bottom'; 61, 'center', 'bottom'; 90, 'center', 'bottom'; ...
    119, 'center', 'bottom'; 121, 'right', 'bottom'; 149, 'right', 'bottom'; ...
    151, 'right', 'middle'; 180, 'right', 'middle'; -45, 'left', 'top'; ...
    -90, 'center', 'top'; -135, 'right', 'top'};
  for k = 1:size(cases, 1)
    t = cases{k, 1} * pi / 180;
    a = annotation(f, 'textarrow', [0.5, 0.5 - 0.2 * cos(t)], ...
      [0.5, 0.5 - 0.2 * sin(t) * 560 / 420], 'String', 'Peak');
    drawnow();
    assert_isequal({a.HorizontalAlignment, a.VerticalAlignment}, cases(k, 2:3));
    delete(a);
  end
  close(f);
end
%=============================================================================
function checkAlignmentsSetStay()
  f = newFigure();
  a = annotation(f, 'textarrow', [0.3 0.5], [0.5 0.3], 'String', 'Peak', ...
    'HorizontalAlignment', 'left');
  drawnow();
  assert_isequal(a.HorizontalAlignment, 'left');
  assert_isequal(a.VerticalAlignment, 'bottom');
  a.Y = [0.3 0.5];
  drawnow();
  assert_isequal(a.HorizontalAlignment, 'left');
  assert_isequal(a.VerticalAlignment, 'top');
  close(f);
end
%=============================================================================
function checkTextColorFollowsColor()
  f = newFigure();
  a = annotation(f, 'textarrow', [0.3 0.5], [0.5 0.3], 'String', 'Peak');
  assert_isequal(a.TextColor, a.Color);
  a.Color = [0 0 1];
  assert_isequal(a.TextColor, [0 0 1]);
  a.TextColor = [0 1 0];
  a.Color = [1 0 1];
  assert_isequal(a.TextColor, [0 1 0]);
  b = annotation(f, 'textarrow', [0.3 0.5], [0.5 0.3], 'Color', [1 0 0], 'TextColor', [0 0 1]);
  assert_isequal(b.TextColor, [0 0 1]);
  close(f);
end
%=============================================================================
function checkMeasuredBox()
  f = newFigure();
  a = annotation(f, 'textarrow', [0.3 0.5], [0.5 0.3], 'String', 'Peak');
  box = nelson.graphics.internal.textArrowBox(a);
  % right and bottom: the text ends at the tail, the margin (in points) around it
  margin = 2 * 96 / 72;
  assert_isapprox(box(1) + box(3), 0.3 + margin / 560, 1e-9);
  assert_isapprox(box(2), 0.5 - margin / 420, 1e-9);
  % one line of 10 points, as the reference lays it out
  assert_isapprox(box(4) * 420, 21, 1.5);
  assert_isapprox(box(3) * 560, 37, 2);
  two = annotation(f, 'textarrow', [0.3 0.5], [0.5 0.3], 'String', {'Two', 'lines here'});
  boxTwo = nelson.graphics.internal.textArrowBox(two);
  assert_isapprox(boxTwo(4) * 420, 36, 2);
  a.TextMargin = 8;
  wide = nelson.graphics.internal.textArrowBox(a);
  assert_isapprox(wide(3) * 560 - box(3) * 560, 2 * 6 * 96 / 72, 1e-6);
  % no text, no box
  empty = annotation(f, 'textarrow', [0.3 0.5], [0.5 0.3]);
  assert_isequal(nelson.graphics.internal.textArrowBox(empty), []);
  assert_checkerror('nelson.graphics.internal.textArrowBox(annotation(f, ''arrow''))', ...
    _('A text arrow expected.'));
  % the figure page takes the text of the arrow as the arrow
  list = jsondecode(nelson.graphics.internal.webDisplayList(f));
  shapes = list.annotations;
  if ~iscell(shapes)
    shapes = num2cell(shapes);
  end
  withText = shapes(cellfun(@(s) isfield(s, 'textBox') && ~isempty(s.textBox), shapes));
  assert_isequal(numel(withText), 2);
  close(f);
end
%=============================================================================
function checkCopyKeepsModes()
  f = newFigure();
  a = annotation(f, 'textarrow', [0.3 0.5], [0.5 0.3], 'String', 'Peak');
  b = copyobj(a, f);
  b.Y = [0.3 0.5];
  b.Color = [0 0 1];
  drawnow();
  assert_isequal(b.VerticalAlignment, 'top');
  assert_isequal(b.TextColor, [0 0 1]);
  close(f);
end
%=============================================================================
