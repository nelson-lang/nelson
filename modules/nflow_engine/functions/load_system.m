%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function h = load_system(modelOrFile)
  % load_system  Load a model in memory without opening the editor.
  %   h = load_system(file)  load a .nflow model file
  %   h = load_system(name)  return the handle of a model already loaded
  %
  %   A file of another format whose extension has a registered importer
  %   (NFlow.registerImporter) is imported to a .nflow model first, and that
  %   model is loaded.
  narginchk(1, 1);
  if ischar(modelOrFile) || (isstring(modelOrFile) && isscalar(modelOrFile))
    p = char(modelOrFile);
    [~, ~, ext] = fileparts(p);
    if ~isempty(ext) && ~strcmpi(ext, '.nflow') && isfile(p) && ~isempty(nelson.nflow.internal.importers(ext))
      modelOrFile = NFlow.internal.importModelFile(p);
    end
  end
  h = nelson.nflow.internal.loadSystem(modelOrFile);
end
%=============================================================================
