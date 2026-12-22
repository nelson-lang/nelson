%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function registerImporters()
  NFlow.registerImporter('.ssp', @NFlow.ssp.internal.importer, 'Description', 'SSP package', 'Module', 'nflow_ssp');
  NFlow.registerImporter('.ssd', @NFlow.ssp.internal.importer, 'Description', 'SSP system structure description', 'Module', 'nflow_ssp');
end
%=============================================================================
