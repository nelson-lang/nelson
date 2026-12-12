%=============================================================================
% Copyright (c) 2026-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
% <--ADV-CLI MODE-->
%=============================================================================
% A streamed frame names an unchanged marker blob by its revision instead of resending it.
f = figure('Visible', 'off');
ax = axes(f);
n = 1e5;
s = scatter(ax, rand(1, n), rand(1, n), 10, rand(1, n), 'filled');
hold(ax, 'on');
l = plot(ax, [0 1], [0.5 0.5]);
xlim(ax, [0 1]);
ylim(ax, [0 1]);
first = nelson.graphics.internal.webFigureFrame(f, true);
headerLength = double(typecast(first(5:8), 'uint32'));
header = jsondecode(char(first(9:8 + headerLength)));
batch = markerBatch(header);
assert_istrue(isfield(batch, 'dataBin'));
assert_istrue(isfield(batch, 'dataRev'));
assert_isequal(batch.dataBin(2), n * 20);
revision = batch.dataRev;
%=============================================================================
% Only the line moved: the marker batch carries its revision and no bytes.
set(l, 'YData', [0.6 0.6]);
bytes = nelson.graphics.internal.webFigureFrame(f, true);
headerLength = double(typecast(bytes(5:8), 'uint32'));
header = jsondecode(char(bytes(9:8 + headerLength)));
batch = markerBatch(header);
assert_isfalse(isfield(batch, 'dataBin'));
assert_isequal(batch.dataRev, revision);
assert_istrue(numel(bytes) < numel(first) / 10);
%=============================================================================
% New colors change the blob: it travels again under a new revision.
set(s, 'CData', rand(1, n));
bytes = nelson.graphics.internal.webFigureFrame(f, true);
headerLength = double(typecast(bytes(5:8), 'uint32'));
header = jsondecode(char(bytes(9:8 + headerLength)));
batch = markerBatch(header);
assert_istrue(isfield(batch, 'dataBin'));
assert_isfalse(isequal(batch.dataRev, revision));
%=============================================================================
% A full frame always carries every blob, and the next streamed frame sends them again.
bytes = nelson.graphics.internal.webFigureFrame(f);
headerLength = double(typecast(bytes(5:8), 'uint32'));
header = jsondecode(char(bytes(9:8 + headerLength)));
batch = markerBatch(header);
assert_istrue(isfield(batch, 'dataBin'));
assert_isfalse(isfield(batch, 'dataRev'));
bytes = nelson.graphics.internal.webFigureFrame(f, true);
headerLength = double(typecast(bytes(5:8), 'uint32'));
header = jsondecode(char(bytes(9:8 + headerLength)));
batch = markerBatch(header);
assert_istrue(isfield(batch, 'dataBin'));
close(f);
%=============================================================================
function batch = markerBatch(header)
  % The marker batch of the scatter: the only points primitive of the figure.
  batch = [];
  primitives = header.primitives;
  for k = 1:numel(primitives)
    if iscell(primitives)
      primitive = primitives{k};
    else
      primitive = primitives(k);
    end
    if strcmp(primitive.kind, 'points')
      batch = primitive;
    end
  end
  assert_isfalse(isempty(batch));
end
%=============================================================================
