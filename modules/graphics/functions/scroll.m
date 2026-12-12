%=============================================================================
% Copyright (c) 2026-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function scroll(container, varargin)
  % scroll(container, location)
  % scroll(container, x, y)
  narginchk(2, 3);
  if ~(isscalar(container) && isgraphics(container) && isprop(container, 'Scrollable'))
    error('Nelson:scroll:invalidContainer', ...
    _('First argument must be a figure, panel, tab, button group or grid layout.'));
  end
  if ~strcmp(container.Scrollable, 'on')
    warning('Nelson:scroll:notScrollable', _('Scrollable must be ''on'' to scroll the container.'));
    return
  end
  % places the lower-left corner of the viewport can take; a grid layout overflows
  % downward, below 1
  range = nelson.graphics.internal.scrollableExtent(container);
  if isempty(range)
    range = [1 1 1 1];
  end
  first = range(1:2);
  last = range(3:4);
  if nargin == 3
    location = coordinatesLocation(varargin{1}, varargin{2});
  else
    location = namedLocation(varargin{1}, container.ScrollableViewportLocation, first, last);
  end
  container.ScrollableViewportLocation = min(max(location, first), last);
end
%=============================================================================
function location = coordinatesLocation(x, y)
  if ~(isnumeric(x) && isreal(x) && isscalar(x) && isnumeric(y) && isreal(y) && isscalar(y))
    error('Nelson:scroll:invalidCoordinates', _('Coordinates must be real numeric scalars.'));
  end
  location = [double(x), double(y)];
end
%=============================================================================
function location = namedLocation(where, location, first, last)
  if isStringScalar(where)
    where = char(where);
  end
  if ~ischar(where)
    error('Nelson:scroll:invalidLocation', _('Location must be a text value.'));
  end
  switch lower(where)
    case 'top'
      location(2) = last(2);
    case 'bottom'
      location(2) = first(2);
    case 'left'
      location(1) = 1;
    case 'right'
      location(1) = last(1);
    case 'topleft'
      location = [1, last(2)];
    case 'topright'
      location = last;
    case 'bottomleft'
      location = first;
    case 'bottomright'
      location = [last(1), first(2)];
    otherwise
      error('Nelson:scroll:invalidLocation', _(['Location must be ''top'', ''bottom'', ''left'', ', ...
        '''right'', ''topleft'', ''topright'', ''bottomleft'' or ''bottomright''.']));
  end
end
%=============================================================================
