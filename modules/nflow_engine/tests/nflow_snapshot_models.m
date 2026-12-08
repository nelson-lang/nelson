%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
% list = nflow_snapshot_models()
%
% Models covered by the simulation snapshots: every .nflow under
% nflow_blocks/examples (recursively) and nflow_engine/tests/golden_format.
% Each entry is a struct {key, file}; key is a stable, path-independent name
% ('nflow_blocks/examples/causal/foo.nflow') used to name the snapshot file.
%=============================================================================
function list = nflow_snapshot_models()
  list = struct('key', {}, 'file', {});
  roots = {'nflow_blocks', 'examples'; 'nflow_engine', 'tests/golden_format'};
  for r = 1:size(roots, 1)
    base = fullfile(modulepath(roots{r, 1}), roots{r, 2});
    files = nflow_snapshot_find(base);
    for k = 1:numel(files)
      rel = strrep(files{k}(numel(base) + 2:end), '\', '/');
      entry.key = [roots{r, 1}, '/', roots{r, 2}, '/', rel];
      entry.file = files{k};
      list(end + 1) = entry; %#ok<AGROW>
    end
  end
  [~, order] = sort({list.key});
  list = list(order);
end
%=============================================================================
function files = nflow_snapshot_find(folder)
  files = {};
  entries = dir(folder);
  for k = 1:numel(entries)
    name = entries(k).name;
    if any(strcmp(name, {'.', '..'}))
      continue
    end
    full = fullfile(folder, name);
    if entries(k).isdir
      files = [files, nflow_snapshot_find(full)]; %#ok<AGROW>
    elseif numel(name) > 6 && strcmp(name(end - 5:end), '.nflow')
      files{end + 1} = full; %#ok<AGROW>
    end
  end
end
%=============================================================================
