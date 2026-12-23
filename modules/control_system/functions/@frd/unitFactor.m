%=============================================================================
% Copyright (c) 2026-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function factor = unitFactor(unit, timeUnit)
  % radians per time unit of the model in one frequency unit
  names = {'nanoseconds', 'microseconds', 'milliseconds', 'seconds', 'minutes', ...
    'hours', 'days', 'weeks', 'months', 'years'};
  durations = [1e-9, 1e-6, 1e-3, 1, 60, 3600, 86400, 604800, 2592000, 31536000];
  duration = durations(strcmp(names, timeUnit));
  switch unit
    case 'rad/TimeUnit'
      factor = 1;
    case 'cycles/TimeUnit'
      factor = 2 * pi;
    case 'rad/s'
      factor = duration;
    case 'rpm'
      factor = 2 * pi / 60 * duration;
    otherwise
      scales = [1, 1e3, 1e6, 1e9];
      factor = 2 * pi * scales(strcmp({'Hz', 'kHz', 'MHz', 'GHz'}, unit)) * duration;
  end
end
%=============================================================================
