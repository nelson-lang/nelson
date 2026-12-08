%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function [nflowPath, report] = importer(filename, options)
  % IMPORTER  Importer of SSP packages (.ssp) and descriptions (.ssd),
  % registered with NFlow.registerImporter by the nflow_ssp module.
  %   [nflowPath, report] = NFlow.ssp.internal.importer(filename, options)
  %
  %   options.Destination is the folder where the model is written. The file
  %   is imported with the default options of NFlow.ssp.import.
  [nflowPath, report] = NFlow.ssp.import(filename, options.Destination);
end
%=============================================================================
