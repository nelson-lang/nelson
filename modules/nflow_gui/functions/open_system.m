%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function open_system(modelOrFile)
  % open_system  Open the nflow editor on a model, a model file, or a file of
  % another format that has an importer.
  %   open_system(name)  open a model loaded in memory (by name or handle)
  %   open_system(file)  open a .nflow model file
  %   open_system(file)  import a file whose extension has a registered
  %                      importer (NFlow.registerImporter), for example an
  %                      SSP package (.ssp), and open the resulting model
  %
  %   Handles and in-memory model names are passed straight through.
  narginchk(1, 1);
  if ischar(modelOrFile) || (isstring(modelOrFile) && isscalar(modelOrFile))
    p = char(modelOrFile);
    [~, ~, ext] = fileparts(p);
    if ~isempty(ext) && ~strcmpi(ext, '.nflow') && isfile(p) && ~isempty(nelson.nflow.internal.importers(ext))
      modelOrFile = NFlow.internal.importModelFile(p);
    end
  end
  nelson.nflow.internal.openSystem(modelOrFile);
end
%=============================================================================
