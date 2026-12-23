%=============================================================================
% Copyright (c) 2026-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function unit = unitName(unit)
  % full name of a frequency unit
  names = {'rad/TimeUnit', 'cycles/TimeUnit', 'rad/s', 'Hz', 'kHz', 'MHz', 'GHz', 'rpm'};
  found = [];
  if ischar(unit) || isStringScalar(unit)
    found = find(strcmpi(names, char(unit)));
  end
  if isempty(found)
    error('Nelson:control_system:frequencyUnit', 'Unknown frequency unit: %s expected.', strjoin(names, ', '));
  end
  unit = names{found};
end
%=============================================================================
