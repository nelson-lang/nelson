%=============================================================================
% Copyright (c) 2026-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function limits = keepZoomSpan(limits)
  % A zoom in keeps a span of at least 99 eps of the largest limit, centred
  % where the zoom would have put it: past that, limits stop being distinct.
  least = 99 * eps * max(abs(limits));
  if limits(2) - limits(1) < least
    centre = (limits(1) + limits(2)) / 2;
    limits = centre + [-least, least] / 2;
  end
end
%=============================================================================
