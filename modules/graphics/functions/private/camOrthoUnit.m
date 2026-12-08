%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
% Part of w perpendicular to direction d, of length 1 (w itself when w is
% along d).
function r = camOrthoUnit(vector, direction)
  w = double(vector(:).');
  d = double(direction(:).');
  dn = norm(d);
  if (dn > 0 && isfinite(dn))
    d = d / dn;
    r = w - dot(w, d) * d;
  else
    r = w;
  end
  n = norm(r);
  if (n > 0 && isfinite(n))
    r = r / n;
  else
    r = w / max(norm(w), eps);
  end
end
%=============================================================================
