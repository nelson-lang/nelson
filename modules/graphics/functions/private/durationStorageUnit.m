%=============================================================================
% Copyright (c) 2026-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
% Time unit in which a duration axis keeps its coordinates: the unit of a
% one-letter format ('y', 'd', 'h', 'm', 's'), minutes for clock formats.
function unit = durationStorageUnit(durationFormat)
  if any(strcmp(durationFormat, {'y', 'd', 'h', 'm', 's'}))
    unit = durationFormat;
  else
    unit = 'm';
  end
end
%=============================================================================
