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
% The labels of contour3 lines take their places from the plane layout of the lines, as seen
% from above, and float at the height of their level: a view changes where they show, not how
% many there are. They read level.
%=============================================================================
function labels = contour_labels(f)
  svgPath = [tempname(), '.svg'];
  saveas(f, svgPath);
  svgText = fileread(svgPath);
  rmfile(svgPath);
  labels = {};
  svgLines = strsplit(svgText, char(10));
  for i = 1:numel(svgLines)
    svgLine = svgLines{i};
    % contour labels are drawn in the red LabelColor given below, tick labels in grey
    if contains(svgLine, '</text>') && contains(svgLine, 'rgba(255,0,0')
      labels{end + 1} = svgLine;
    end
  end
end
%=============================================================================
f = figure('Visible', 'off', 'Position', [100 100 560 470]);
contour3(peaks(20), 'ShowText', 'on', 'LabelColor', [1 0 0]);
drawnow();
inView = contour_labels(f);
view(2);
drawnow();
fromAbove = contour_labels(f);
close(f);
asserts.istrue(numel(inView) >= 15);
asserts.isequal(numel(inView), numel(fromAbove));
asserts.istrue(~any(contains(inView, 'rotate(')));
