%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
% Axis-aligned bounds [xmin xmax ymin ymax zmin zmax] of a graphics object.
% For an axes the current limits are used, otherwise the object XData/YData/
% ZData (falling back to a zero Z range when the object is planar).
function b = camObjectBounds(h)
  % data bounds [xmin xmax ymin ymax zmin zmax] of an object, or of the
  % objects an axes holds (its limits when none has data)
  if (isgraphics(h, 'axes'))
    children = findobj(h);
    b = [];
    for k = 1:numel(children)
      if (~isgraphics(children(k), 'axes'))
        b = mergeBounds(b, objectBounds(children(k)));
      end
    end
    if (isempty(b))
      b = [get(h, 'XLim'), get(h, 'YLim'), get(h, 'ZLim')];
    end
    return
  end
  b = objectBounds(h);
  if (isempty(b))
    error('Nelson:graphics:camlookatNoData', 'Object has no data to look at.');
  end
end
%=============================================================================
function b = objectBounds(h)
  b = [];
  xs = dataValues(h, 'XData');
  ys = dataValues(h, 'YData');
  if (isempty(xs) || isempty(ys))
    return
  end
  zs = dataValues(h, 'ZData');
  if (isempty(zs))
    zs = 0;
  end
  b = [min(xs), max(xs), min(ys), max(ys), min(zs), max(zs)];
end
%=============================================================================
function b = mergeBounds(a, b)
  if (isempty(a))
    return
  end
  if (isempty(b))
    b = a;
    return
  end
  b = [min(a(1), b(1)), max(a(2), b(2)), min(a(3), b(3)), max(a(4), b(4)), min(a(5), b(5)), max(a(6), b(6))];
end
%=============================================================================
function v = dataValues(h, name)
  v = [];
  if (isprop(h, name))
    d = get(h, name);
    if (isnumeric(d) || islogical(d))
      v = double(d(:));
      v = v(isfinite(v));
    end
  end
end
%=============================================================================
