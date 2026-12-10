%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function [ax, axisName, kind] = rulerOfAxes(ruler)
  % The axes a ruler belongs to, the letter of its axis and the kind of its values
  % ('numeric', 'datetime', 'duration' or 'categorical').
  if ~isscalar(ruler) || ~isgraphics(ruler) || ~endsWith(ruler.Type, 'ruler') ...
      || ~isgraphics(ruler.Parent)
    error('Nelson:num2ruler:rulerExpected', 'Second input must be a ruler object from an axes.');
  end
  ax = ruler.Parent;
  axisName = '';
  for letter = {'X', 'Y', 'Z'}
    if isprop(ax, [letter{1}, 'Axis']) && any(ax.([letter{1}, 'Axis']) == ruler)
      axisName = letter{1};
      break
    end
  end
  if isempty(axisName)
    error('Nelson:num2ruler:rulerExpected', 'Second input must be a ruler object from an axes.');
  end
  kind = extractBefore(ruler.Type, 'ruler');
end
%=============================================================================
