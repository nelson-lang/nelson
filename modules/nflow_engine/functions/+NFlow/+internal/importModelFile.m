%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function [nflowFile, report] = importModelFile(srcFile, destination)
  % IMPORTMODELFILE  Import a file through the importer registered for its
  % extension (NFlow.registerImporter) and return the .nflow model written.
  %   nflowFile = NFlow.internal.importModelFile(srcFile)
  %   [nflowFile, report] = NFlow.internal.importModelFile(srcFile, destination)
  %
  %   destination defaults to a folder of tempdir() named after the file
  %   (<stem>_<extension>). report is the importer's second output, or [] when
  %   the importer returns only the model file.
  narginchk(1, 2);
  srcFile = char(srcFile);
  [~, stem, ext] = fileparts(srcFile);
  entry = nelson.nflow.internal.importers(ext);
  if isempty(entry)
    error('Nelson:nflow_engine:noImporter', ...
      'No importer is registered for ''%s'' files (see NFlow.registerImporter).', lower(ext));
  end
  if ~isfile(srcFile)
    error('Nelson:nflow_engine:importFileNotFound', 'The file does not exist: %s', srcFile);
  end
  if nargin < 2 || isempty(destination)
    destination = fullfile(tempdir(), [stem, '_', lower(ext(2:end))]);
  end
  destination = char(destination);
  if ~isdir(destination)
    mkdir(destination);
  end
  options = struct('Destination', destination);
  handlerName = entry{1, 2};
  handler = str2func(handlerName);
  report = [];
  if importerOutputs(handlerName) == 1
    nflowFile = handler(srcFile, options);
  else
    [nflowFile, report] = handler(srcFile, options);
  end
  if ~(ischar(nflowFile) || (isstring(nflowFile) && isscalar(nflowFile))) || ~isfile(char(nflowFile))
    error('Nelson:nflow_engine:importerResult', ...
      'The importer ''%s'' of ''%s'' files did not return an existing .nflow file.', ...
      handlerName, lower(ext));
  end
  nflowFile = char(nflowFile);
end
%=============================================================================
function n = importerOutputs(handlerName)
  % The number of outputs the importer declares (2 when it cannot be told).
  n = 2;
  try
    n = nargout(handlerName);
  catch
  end
  if n < 0
    n = 2;
  end
end
%=============================================================================
