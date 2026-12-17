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
% A 3D axes saved as a scene keeps its tick labels with the scene, which turns
% them with the camera. A 'latex' label carries its laid-out block: a fraction
% over two lines, with its bar, as the figure draws it.
%=============================================================================
f = figure('Visible', 'off');
ax = axes(f);
surf(ax, peaks(10));
view(ax, 3);
ax.TickLabelInterpreter = 'latex';
xticks(ax, [2 5 8]);
xticklabels(ax, {'$\frac{1}{2}$', '$x^2$', 'eight'});
sceneFile = [tempdir(), 'test_scene_axes3d_latex_tick_labels.json'];
nelson.graphics.internal.saveFigureScene(f, sceneFile);
s = jsondecode(fileread(sceneFile));
delete(sceneFile);
asserts.istrue(isfield(s, 'axes3d'));
labels = s.axes3d(1).labels;
if ~iscell(labels)
  labels = num2cell(labels);
end
texts = cellfun(@(l) l.text, labels, 'UniformOutput', false);
withMath = cellfun(@(l) isfield(l, 'math') && ~isempty(l.math), labels);
% each 'latex' label comes with its block, the text standing in for it
k = find(strcmp(texts, '1/2'), 1);
if isempty(k)
  k = find(withMath & contains(texts, '1'), 1);
end
asserts.isfalse(isempty(k));
m = labels{k}.math;
runs = m.runs;
if ~iscell(runs)
  runs = num2cell(runs);
end
asserts.istrue(any(cellfun(@(r) strcmp(r.t, '1'), runs)));
asserts.istrue(any(cellfun(@(r) strcmp(r.t, '2'), runs)));
asserts.isequal(size(m.rules, 2), 8);
asserts.istrue(m.ascent > 0 && m.descent > 0 && m.width > 0);
asserts.istrue(any(withMath & contains(texts, 'x')));
% a plain word is set as math too, in the serif font
k = find(contains(texts, 'eight'), 1);
asserts.istrue(withMath(k));
asserts.isequal(labels{k}.math.runs(1).family, 'Liberation Serif, serif');
close(f);
%=============================================================================
% 'tex' labels stay text
f = figure('Visible', 'off');
ax = axes(f);
surf(ax, peaks(10));
view(ax, 3);
xticks(ax, [2 5 8]);
xticklabels(ax, {'a', 'b', 'c'});
sceneFile = [tempdir(), 'test_scene_axes3d_tex_tick_labels.json'];
nelson.graphics.internal.saveFigureScene(f, sceneFile);
s = jsondecode(fileread(sceneFile));
delete(sceneFile);
labels = s.axes3d(1).labels;
if ~iscell(labels)
  labels = num2cell(labels);
end
asserts.isfalse(any(cellfun(@(l) isfield(l, 'math'), labels)));
close(f);
%=============================================================================
