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
% Sliders and knobs label, with automatic MajorTicks, the most ticks whose labels stay
% readable: a step of few digits from the lower limit, the upper limit last.
%=============================================================================
f = uifigure('Visible', 'off', 'Position', [50 50 900 600]);
cases = {
  [0 100], 60, [0 50 100];
  [0 100], 100, 0:20:100;
  [0 100], 250, 0:10:100;
  [0 100], 400, 0:5:100;
  [0 1], 300, 0:0.1:1;
  [-5 5], 200, -5:5;
  [1 13], 150, 1:2:13;
  [0 1000], 100, 0:250:1000;
  [-37 512], 400, [-37:50:463, 512];
  [0 7], 100, 0:1.4:7;
};
for k = 1:size(cases, 1)
  uislider(f, 'Limits', cases{k, 1}, 'Position', [10 10 cases{k, 2} 3]);
end
knobs = {40, 0:20:100; 60, 0:10:100; 150, 0:5:100};
for k = 1:size(knobs, 1)
  uiknob(f, 'Position', [500 100 knobs{k, 1} knobs{k, 1}]);
end
%=============================================================================
% the property keeps its coarse value
s = uislider(f, 'Position', [10 10 400 3]);
assert_isequal(s.MajorTicks, 0:20:100);
s.MajorTicks = [0 25 100];
%=============================================================================
c = sceneControls(f);
for k = 1:size(cases, 1)
  assert_isapprox(c{k}.data.major(:)', cases{k, 3}, 1e-12);
  assert_isequal(numel(c{k}.data.labels), numel(cases{k, 3}));
end
n = size(cases, 1);
for k = 1:size(knobs, 1)
  assert_isequal(c{n + k}.data.major(:)', knobs{k, 2});
end
%=============================================================================
% labels follow the ticks; manual MajorTicks are kept as set
assert_isequal(c{4}.data.labels(1:3)', {'0', '5', '10'});
assert_isequal(c{end}.data.major(:)', [0 25 100]);
close(f);
%=============================================================================
function c = sceneControls(f)
  p = [tempdir(), 'test_uislider_tick_density.json'];
  nelson.graphics.internal.saveFigureScene(f, p);
  s = jsondecode(fileread(p));
  delete(p);
  c = s.controls;
  if isstruct(c)
    c = num2cell(c);
  end
end
%=============================================================================
