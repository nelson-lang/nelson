%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function secondaryLabelSet(axisName, args)
  % sets the SecondaryLabel text of the axisName ruler of the target axes
  [targets, args] = secondaryLabelTargets(args);
  [label, visible] = secondaryLabelOptions(args);
  for k = 1:numel(targets)
    text = rulerOf(targets(k), axisName).SecondaryLabel;
    if ~isempty(label)
      set(text, 'String', label{1});
    end
    if ~isempty(visible)
      set(text, 'Visible', visible);
    end
  end
end
%=============================================================================
function [targets, args] = secondaryLabelTargets(args)
  first = args{1};
  if ~isempty(first) && all(isgraphics(first(:)))
    if ~all(arrayfun(@(h) strcmp(get(h, 'Type'), 'axes'), first(:)))
      error('Nelson:secondarylabel:invalidAxes', 'Target must be an axes object or an array of axes objects.');
    end
    targets = first(:)';
    args = args(2:end);
    if isempty(args)
      error('Nelson:secondarylabel:notEnoughInputs', 'Not enough input arguments.');
    end
  else
    targets = gca();
  end
end
%=============================================================================
function [label, visible] = secondaryLabelOptions(args)
  % label: {} when not given, {text} otherwise; visible: '' when not given
  label = {};
  visible = '';
  if isVisibleName(args{1})
    visible = visibleValue(args(2:end));
    return
  end
  if numel(args) ~= 1 && numel(args) ~= 3
    error('Nelson:secondarylabel:invalidArguments', 'Invalid parameter/value pair arguments.');
  end
  label = {labelText(args{1})};
  % a label of its own is shown; 'auto' gives the end of the ruler back to the axes
  visible = 'on';
  if numel(args) == 3
    if ~isVisibleName(args{2})
      error('Nelson:secondarylabel:invalidArguments', 'Invalid parameter/value pair arguments.');
    end
    visible = visibleValue(args(3));
  end
end
%=============================================================================
function tf = isVisibleName(value)
  tf = (ischar(value) || (isstring(value) && isscalar(value))) && strcmpi(value, 'Visible');
end
%=============================================================================
function visible = visibleValue(args)
  msg = 'Visible option must be ''on'' or ''off''.';
  if numel(args) ~= 1
    error('Nelson:secondarylabel:invalidVisible', msg);
  end
  value = args{1};
  if islogical(value) && isscalar(value)
    states = {'off', 'on'};
    value = states{1 + value};
  end
  if ~(ischar(value) || (isstring(value) && isscalar(value))) || ~any(strcmpi(value, {'on', 'off'}))
    error('Nelson:secondarylabel:invalidVisible', msg);
  end
  visible = lower(char(value));
end
%=============================================================================
function label = labelText(value)
  if isstring(value)
    if isscalar(value)
      label = char(value);
    else
      label = cellstr(value(:));
    end
  elseif isnumeric(value) || islogical(value)
    label = num2str(value);
  else
    label = value;
  end
  if ischar(label) && strcmp(label, 'auto')
    % the axes writes its own exponent, unit or date again
    label = '';
  end
end
%=============================================================================
function ruler = rulerOf(ax, axisName)
  ruler = get(ax, [axisName, 'Axis']);
  if numel(ruler) > 1
    % the y ruler of the active side of a two y-axes plot
    ruler = ruler(1 + strcmp(get(ax, 'YAxisLocation'), 'right'));
  end
end
%=============================================================================
