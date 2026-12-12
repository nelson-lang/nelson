%=============================================================================
% Copyright (c) 2026-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function documentJson = prepareModelJson(documentJson)
  % The model is first brought to the current format (a format NFlow does
  % not read raises Nelson:nflow_engine:unsupportedFormatVersion), so the
  % expansions below see the current block names.
  documentJson = nelson.nflow.internal.migrateFormat(documentJson);
  documentJson = NFlow.internal.expandModelica(documentJson);
  documentJson = NFlow.internal.acausalExpand(documentJson);
  documentJson = NFlow.internal.planarExpand(documentJson);
end
%=============================================================================
