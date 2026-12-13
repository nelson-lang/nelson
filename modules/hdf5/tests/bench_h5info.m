%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
filename = [tempname(), '.h5'];
nGroups = 20;
nDatasets = 15;
for g = 1:nGroups
  for d = 1:nDatasets
    location = sprintf('/group_%02d/dataset_%02d', g, d);
    h5create(filename, location, [100 50], 'ChunkSize', [10 10], 'Deflate', 4);
    h5writeatt(filename, location, 'unit', 'meter');
    h5writeatt(filename, location, 'scale', [1 2 3 4]);
  end
end
% whole file
tic();
for k = 1:20
  info = h5info(filename);
end
toc();
asserts.isequal(numel(info.Groups), nGroups);
asserts.isequal(numel(info.Groups(nGroups).Datasets), nDatasets);
asserts.isequal(numel(info.Groups(1).Datasets(1).Attributes), 2);
% one group
tic();
for k = 1:200
  g = h5info(filename, '/group_07');
end
toc();
asserts.isequal(numel(g.Datasets), nDatasets);
% one dataset
tic();
for k = 1:500
  d = h5info(filename, '/group_07/dataset_03');
end
toc();
asserts.isequal(d.Dataspace.Size, [100 50]);
asserts.isequal(d.ChunkSize, [10 10]);
% display of the whole file
tic();
txt = evalc('h5disp(filename)');
toc();
asserts.istrue(contains(txt, 'Dataset ''dataset_15'''));
delete(filename);
%=============================================================================
