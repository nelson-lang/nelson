%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function varargout = uistack(handles, option, steps)
  narginchk(1, 3);
  nargoutchk(0, 1);
  if nargin < 2
    option = 'up';
  end
  if nargin < 3
    steps = 1;
  end
  option = convertStringsToChars(option);
  [handles, parent] = uistackCheck(handles, option, steps);
  % hidden children move too: the whole list is given back
  children = reshape(allchild(parent), 1, []);
  moved = arrayfun(@(h) any(children == h), handles);
  handles = handles(moved);
  switch lower(option)
    case 'top'
      children = [handles, children(~isStacked(children, handles))];
    case 'bottom'
      children = [children(~isStacked(children, handles)), handles];
    case 'up'
      children = stackShift(children, handles, -max(steps, 0));
    case 'down'
      children = stackShift(fliplr(children), handles, -max(steps, 0));
      children = fliplr(children);
  end
  set(parent, 'Children', reshape(children, [], 1));
  if nargout == 1
    varargout{1} = get(parent, 'Children');
  end
end
%=============================================================================
function [handles, parent] = uistackCheck(handles, option, steps)
  if ~(~isempty(handles) && all(isgraphics(handles(:))))
    error('Nelson:uistack:invalidHandle', 'Invalid object specified for uistack.');
  end
  if ~(ischar(option) && any(strcmpi(option, {'up', 'down', 'top', 'bottom'})))
    error('Nelson:uistack:invalidOption', ...
      'Stacking location must be ''up'', ''down'', ''top'' or ''bottom''.');
  end
  if ~(isnumeric(steps) && isscalar(steps) && isreal(steps) && steps == fix(steps))
    error('Nelson:uistack:invalidSteps', 'Number of steps must be an integer.');
  end
  handles = reshape(handles, 1, []);
  parent = get(handles(1), 'Parent');
  for k = 2:numel(handles)
    if ~isequal(get(handles(k), 'Parent'), parent)
      error('Nelson:uistack:sameParent', 'Objects must have the same parent.');
    end
  end
end
%=============================================================================
function children = stackShift(children, handles, shift)
  % the object nearest the head moves first, each by the same number of places
  positions = find(isStacked(children, handles));
  for position = positions
    target = max(position + shift, 1);
    object = children(position);
    children(position) = [];
    children = [children(1:target - 1), object, children(target:end)];
  end
end
%=============================================================================
function tf = isStacked(children, handles)
  tf = arrayfun(@(child) any(child == handles), children);
end
%=============================================================================
