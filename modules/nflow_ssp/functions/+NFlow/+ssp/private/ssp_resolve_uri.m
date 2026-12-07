%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function [file, fragment] = ssp_resolve_uri(baseDir, uri)
  % Resolve a relative (or file:) URI against a directory.
  %   fragment is the part after '#' ('' when absent).
  uri = char(uri);
  fragment = '';
  k = find(uri == '#', 1);
  if ~isempty(k)
    fragment = uri(k + 1:end);
    uri = uri(1:k - 1);
  end
  if strncmpi(uri, 'file:///', 8)
    uri = uri(9:end);
    if ~ispc()
      uri = ['/', uri];
    end
  elseif strncmpi(uri, 'file:', 5)
    uri = uri(6:end);
  end
  uri = strrep(uri, '%20', ' ');
  if isempty(uri)
    file = '';
    return
  end
  isAbsolute = uri(1) == '/' || uri(1) == '\' || (numel(uri) > 1 && uri(2) == ':');
  if isAbsolute
    file = uri;
  else
    file = fullfile(baseDir, strrep(uri, '/', filesep));
  end
end
%=============================================================================
