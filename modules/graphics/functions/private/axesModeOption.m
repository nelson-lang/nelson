%=============================================================================
% Copyright (c) 2026-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function value = axesModeOption(fig, name, ax, value)
  % Reads (three inputs) or sets what a mode may do in some axes: name is
  % 'ZoomAllowed', 'PanAllowed', 'RotateAllowed', 'ZoomMotion', 'PanMotion',
  % 'ZoomConstraint' or 'PanConstraint'. Read values are columns, one row per
  % axes; a motion never set reads 'both'.
  if isempty(ax) || ~all(isgraphics(ax(:), 'axes'))
    error('Nelson:graphics:invalidModeAxes', 'Axes objects expected.');
  end
  ax = ax(:);
  constraint = endsWith(name, 'Constraint');
  stored = name;
  if constraint
    stored = [extractBefore(name, 'Constraint'), 'Motion'];
  end
  if nargin < 4
    options = nelson.graphics.internal.interactionMode(fig, 'AxesOptions', ax);
    value = options.(stored);
    if iscell(value)
      value(cellfun(@isempty, value)) = {'both'};
      if constraint
        value = cellfun(@motionConstraint, value, 'UniformOutput', false);
      end
    end
    return;
  end
  if endsWith(name, 'Allowed')
    if ~(isnumeric(value) || islogical(value)) || ~isscalar(value) || ~any(double(value) == [0 1])
      error('Nelson:graphics:invalidModeAllow', 'Value must be 0 or 1.');
    end
    value = logical(value);
  else
    if ~((ischar(value) && (isrow(value) || isempty(value))) || isStringScalar(value))
      error('Nelson:graphics:invalidModeMotion', 'Motion must be ''horizontal'', ''vertical'' or ''both''.');
    end
    value = char(value);
    if constraint
      value = constraintMotion(value);
    end
    % any other text gives a free motion
    if ~any(strcmp(value, {'horizontal', 'vertical'}))
      value = 'both';
    end
  end
  nelson.graphics.internal.interactionMode(fig, 'AxesOptions', ax, stored, value);
end
%=============================================================================
function constraint = motionConstraint(motion)
  constraints = struct('horizontal', 'x', 'vertical', 'y', 'both', 'unconstrained');
  constraint = constraints.(motion);
end
%=============================================================================
function motion = constraintMotion(constraint)
  motions = struct('x', 'horizontal', 'y', 'vertical');
  motion = 'both';
  if isfield(motions, constraint)
    motion = motions.(constraint);
  end
end
%=============================================================================
