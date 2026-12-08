%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
% nflow_ssp reads, validates and writes SSP 1.0 and 2.0 system structures.
addpath(modulepath('nflow_ssp', 'functions'), '-begin', '-frozen');
addgateway(modulepath('nflow_ssp', 'builtin'), 'nflow_ssp');
% SSP packages and descriptions open through the NFlow importer registry
% (open_system, load_system, uiopen, file associations, Import menu).
NFlow.registerImporter('.ssp', @NFlow.ssp.internal.importer, 'Description', 'SSP package', 'Module', 'nflow_ssp');
NFlow.registerImporter('.ssd', @NFlow.ssp.internal.importer, 'Description', 'SSP system structure description', 'Module', 'nflow_ssp');
%=============================================================================
