%=============================================================================
% Copyright (c) 2026-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function linkaxes(varargin)
  % linkaxes(ax) keeps the x, y and z limits of the axes ax equal; linkaxes(ax, dims)
  % links only the dimensions dims ('x', 'y', 'z' or a combination of them), and
  % linkaxes(ax, 'off') takes them out of their link. The linked limits start as the
  % union of the limits of the axes, in manual mode.
  narginchk(1, 2);
  dimensions = 'xyz';
  if nargin > 1
    dimensions = linkaxesOption(varargin{2});
  end
  ax = linkaxesTargets(varargin{1});
  nelson.graphics.internal.graphicsLink('unlinkaxes', ax);
  if strcmp(dimensions, 'off') || numel(ax) < 2
    return
  end
  names = cell(1, numel(dimensions));
  for k = 1:numel(dimensions)
    names{k} = [upper(dimensions(k)), 'Lim'];
    limits = get(ax, names{k});
    limits = vertcat(limits{:});
    set(ax, names{k}, [min(limits(:, 1)), max(limits(:, 2))]);
  end
  nelson.graphics.internal.graphicsLink('create', ax, names, true);
end
%=============================================================================
function dimensions = linkaxesOption(option)
  % 'off', or x, y and z each at most once, in any case and order
  valid = (ischar(option) && isrow(option)) || isStringScalar(option);
  dimensions = '';
  if valid
    option = lower(char(option));
    letters = 'xyz';
    dimensions = letters(ismember(letters, option));
    valid = strcmp(option, 'off') || (all(ismember(option, letters)) && ...
      numel(unique(option)) == numel(option));
  end
  if ~valid
    error('Nelson:linkaxes:invalidOption', ...
      'Second argument must be ''x'', ''y'', ''z'', a combination of them, or ''off''.');
  end
  if strcmp(option, 'off')
    dimensions = 'off';
  end
end
%=============================================================================
function ax = linkaxesTargets(ax)
  % the valid axes of the list, at least one
  if isgraphics(ax)
    ax = ax(isgraphics(ax, 'axes'));
  else
    ax = [];
  end
  if isempty(ax)
    error('Nelson:linkaxes:invalidAxes', 'There must be at least one valid axes.');
  end
  ax = reshape(ax, 1, []);
end
%=============================================================================
