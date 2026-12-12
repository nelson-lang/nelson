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
% A LabelFormat text is applied to the level with the rules of sprintf: a %d
% given a non-integer level and a %s given a number print as sprintf prints
% them, instead of reading the level as another type.
% The labels are read back from an SVG export, in the red LabelColor that
% tells them apart from the axis tick labels.
%=============================================================================
Z = repmat(linspace(0, 10, 5)', 1, 5);
formats = {'%d m', '%s', '%.2f', '%g'};
levels = [4.5, 4.5, 4.5, 4];
for k = 1:numel(formats)
  expected = sprintf(formats{k}, levels(k));
  svgPath = [tempname(), '.svg'];
  f = figure('Visible', 'off', 'Position', [100 100 560 470]);
  contour(Z, [levels(k) levels(k)], 'ShowText', 'on', 'LabelColor', [1 0 0], ...
      'LabelFormat', formats{k});
  saveas(f, svgPath);
  close(f);
  svgText = fileread(svgPath);
  rmfile(svgPath);
  labels = 0;
  svgLines = strsplit(svgText, char(10));
  for i = 1:numel(svgLines)
    if contains(svgLines{i}, ['>', expected, '</text>']) && contains(svgLines{i}, 'rgba(255,0,0')
      labels = labels + 1;
    end
  end
  asserts.istrue(labels > 0, ['no label ''', expected, ''' for LabelFormat ''', formats{k}, '''']);
end
%=============================================================================
