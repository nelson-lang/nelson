%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function [all, v10, numeric, integer] = ssp_type_names()
  % Connector / parameter type element names.
  %   all      every type of SSP 2.0 (including Clock)
  %   v10      the types that exist in SSP 1.0
  %   numeric  floating point types
  %   integer  integer types
  numeric = {'Real', 'Float64', 'Float32'};
  integer = {'Integer', 'Int8', 'UInt8', 'Int16', 'UInt16', 'Int32', 'UInt32', 'Int64', 'UInt64'};
  all = [numeric, integer, {'Boolean', 'String', 'Enumeration', 'Binary', 'Clock'}];
  v10 = {'Real', 'Integer', 'Boolean', 'String', 'Enumeration', 'Binary'};
end
%=============================================================================
