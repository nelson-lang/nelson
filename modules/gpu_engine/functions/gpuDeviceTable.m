%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function t = gpuDeviceTable()
  narginchk(0, 0);
  d = gpuDevice();
  t = table(d.Index, string(d.Name), string(d.Vendor), string(d.Backend), d.MaxBufferSize, true, true, ...
    'VariableNames', {'Index', 'Name', 'Vendor', 'Backend', 'MaxBufferSize', 'DeviceAvailable', 'DeviceSelected'});
end
%=============================================================================
