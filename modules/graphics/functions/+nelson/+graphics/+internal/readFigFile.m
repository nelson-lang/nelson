%=============================================================================
% Copyright (c) 2026-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function figfile = readFigFile(filename)
  % Reads a figure file stored as a MAT-file (level 5) whose graphics objects are saved
  % as class objects. Returns the objects as a struct array (class, names, values) and
  % the index of the figure. A value that refers to other objects is struct('refs', ids).
  bytes = readFileBytes(filename);
  if numel(bytes) < 136 || ~isequal(char(bytes(127:128)), 'IM')
    invalidFile();
  end
  [subsystem, graphicsObjects] = figureVariables(readElements(bytes, 129, numel(bytes)));
  inner = readElements(reshape(subsystem, 1, []), 9, numel(subsystem));
  if isempty(inner) || ~isstruct(inner{1}.value) || ~isfield(inner{1}.value, 'MCOS')
    invalidFile();
  end
  figfile = decodeObjects(inner{1}.value.MCOS.data);
  holder = objectRefs(graphicsObjects.data);
  if isempty(holder)
    invalidFile();
  end
  format3 = propertyValue(figfile.objects(holder(1)), 'Format3Data');
  if ~isstruct(format3) || ~isfield(format3, 'refs') || isempty(format3.refs)
    invalidFile();
  end
  figfile.root = format3.refs(1);
end
%=============================================================================
function [subsystem, graphicsObjects] = figureVariables(variables)
  % the objects are kept in the unnamed subsystem variable, the figure in hgM_080000
  subsystem = [];
  graphicsObjects = [];
  for k = 1:numel(variables)
    v = variables{k};
    if isempty(v.name) && strcmp(v.class, 'uint8')
      subsystem = v.value;
    elseif strcmp(v.name, 'hgM_080000') && isstruct(v.value) && isfield(v.value, 'GraphicsObjects')
      graphicsObjects = v.value.GraphicsObjects;
    end
  end
  if isempty(subsystem) || ~isstruct(graphicsObjects) || ~isfield(graphicsObjects, 'opaque')
    invalidFile();
  end
end
%=============================================================================
function invalidFile()
  error('Nelson:openfig:invalidFigureFile', 'Invalid figure file.');
end
%=============================================================================
function bytes = readFileBytes(filename)
  fid = fopen(filename, 'r');
  if fid < 0
    error('Nelson:openfig:cannotOpenFile', 'Cannot open file: %s', filename);
  end
  bytes = fread(fid, Inf, 'uint8=>uint8');
  fclose(fid);
  bytes = reshape(bytes, 1, []);
end
%=============================================================================
function variables = readElements(bytes, pos, last)
  % Top-level elements: arrays, possibly compressed one by one.
  variables = {};
  while pos + 7 <= last
    [type, body, pos] = readTag(bytes, pos);
    if type == 15
      try
        body = nelson.io.internal.streamDecompress('zlib', body, Inf, Inf);
      catch
        invalidFile();
      end
      [type, body] = readTag(body, 1);
    end
    if type == 14 && ~isempty(body)
      variables{end + 1} = readArray(body); %#ok<AGROW>
    end
  end
end
%=============================================================================
function [type, body, next] = readTag(bytes, pos)
  head = double(typecast(bytes(pos:pos + 7), 'uint32'));
  if head(1) >= 65536
    % small data element: 4 bytes of tag, up to 4 bytes of data
    type = mod(head(1), 65536);
    count = floor(head(1) / 65536);
    body = bytes(pos + 4:pos + 3 + count);
    next = pos + 8;
    return
  end
  type = head(1);
  count = head(2);
  body = bytes(pos + 8:pos + 7 + count);
  next = pos + 8 + count;
  if type ~= 15
    next = next + mod(8 - mod(count, 8), 8);
  end
end
%=============================================================================
function v = readArray(b)
  [~, flags, pos] = readTag(b, 1);
  flags = double(typecast(flags(1:4), 'uint32'));
  classId = mod(flags, 256);
  isComplex = bitand(flags, 2048) ~= 0;
  isLogical = bitand(flags, 512) ~= 0;
  if classId == 17
    v = readOpaque(b, pos);
    return
  end
  [type, dims, pos] = readTag(b, pos);
  dims = double(numericData(type, dims));
  [~, name, pos] = readTag(b, pos);
  v.name = char(name);
  switch classId
    case 1
      v.class = 'cell';
      v.value = readCell(b, pos, dims);
    case {2, 3}
      v.class = 'struct';
      v.value = readStruct(b, pos, dims, classId == 3);
    case 4
      v.class = 'char';
      [type, data] = readTag(b, pos);
      v.value = reshape(char(textData(type, data)), dims);
    case 5
      v.class = 'sparse';
      v.value = [];
    otherwise
      [v.class, v.value] = readNumeric(b, pos, dims, classId, isComplex, isLogical);
  end
end
%=============================================================================
function v = readOpaque(b, pos)
  [~, name, pos] = readTag(b, pos);
  [~, ~, pos] = readTag(b, pos);
  [~, className, pos] = readTag(b, pos);
  [~, body] = readTag(b, pos);
  v.name = char(name);
  v.class = 'opaque';
  data = readArray(body);
  v.value = struct('opaque', char(className), 'data', {data.value});
end
%=============================================================================
function c = readCell(b, pos, dims)
  c = cell(dims);
  for k = 1:prod(dims)
    [~, body, pos] = readTag(b, pos);
    if isempty(body)
      c{k} = [];
    else
      element = readArray(body);
      c{k} = element.value;
    end
  end
end
%=============================================================================
function s = readStruct(b, pos, dims, isObject)
  if isObject
    [~, ~, pos] = readTag(b, pos);
  end
  [type, nameLength, pos] = readTag(b, pos);
  nameLength = double(numericData(type, nameLength));
  [~, allNames, pos] = readTag(b, pos);
  count = numel(allNames) / nameLength;
  names = cell(1, count);
  for k = 1:count
    chunk = allNames((k - 1) * nameLength + 1:k * nameLength);
    names{k} = char(chunk(1:find([chunk, 0] == 0, 1) - 1));
  end
  s = repmat(cell2struct(cell(count, 1), names, 1), dims);
  for e = 1:prod(dims)
    for k = 1:count
      [~, body, pos] = readTag(b, pos);
      if ~isempty(body)
        element = readArray(body);
        s(e).(names{k}) = element.value;
      end
    end
  end
end
%=============================================================================
function [className, value] = readNumeric(b, pos, dims, classId, isComplex, isLogical)
  classNames = {'', '', '', '', '', 'double', 'single', 'int8', 'uint8', 'int16', 'uint16', ...
    'int32', 'uint32', 'int64', 'uint64'};
  className = classNames{classId};
  [type, data, pos] = readTag(b, pos);
  value = cast(numericData(type, data), className);
  if isComplex
    [type, data] = readTag(b, pos);
    value = complex(value, cast(numericData(type, data), className));
  end
  value = reshape(value, dims);
  if isLogical
    value = logical(value);
    className = 'logical';
  end
end
%=============================================================================
function values = numericData(type, data)
  types = {'int8', 'uint8', 'int16', 'uint16', 'int32', 'uint32', 'single', '', 'double', ...
    '', '', 'int64', 'uint64'};
  if isempty(data)
    values = [];
    return
  end
  values = typecast(data, types{type});
end
%=============================================================================
function codes = textData(type, data)
  switch type
    case 16
      codes = double(native2unicode(data, 'UTF-8'));
    case 17
      codes = double(typecast(data, 'uint16'));
    case 18
      codes = double(typecast(data, 'uint32'));
    otherwise
      codes = double(numericData(type, data));
  end
end
%=============================================================================
function figfile = decodeObjects(cells)
  % cells{1} holds the object table; the values of the properties follow.
  meta = reshape(uint8(cells{1}), 1, []);
  header = double(typecast(meta(1:40), 'uint32'));
  stringCount = header(2);
  offsets = header(3:10);
  [strings, ~] = readStrings(meta, 41, stringCount);
  classTable = reshape(double(typecast(meta(offsets(1) + 1:offsets(2)), 'uint32')), 4, []);
  objectTable = reshape(double(typecast(meta(offsets(3) + 1:offsets(4)), 'uint32')), 6, []);
  blocks = readPropertyBlocks(double(typecast(meta(offsets(4) + 1:offsets(5)), 'uint32')));
  objectCount = size(objectTable, 2) - 1;
  objects = repmat(struct('class', '', 'names', {{}}, 'values', {{}}), 1, objectCount);
  for k = 1:objectCount
    entry = objectTable(:, k + 1);
    objects(k).class = classNameAt(strings, classTable(:, entry(1) + 1));
    block = blocks{entry(5) + 1};
    count = size(block, 2);
    names = cell(1, count);
    values = cell(1, count);
    for p = 1:count
      names{p} = strings{block(1, p)};
      values{p} = propertyContent(block(2, p), block(3, p), strings, cells);
    end
    objects(k).names = names;
    objects(k).values = values;
  end
  figfile.objects = objects;
end
%=============================================================================
function [strings, pos] = readStrings(meta, pos, count)
  % count strings, each ended by a zero byte
  strings = cell(1, count);
  stops = pos - 1 + find(meta(pos:end) == 0, count);
  if numel(stops) < count
    invalidFile();
  end
  starts = [pos, stops(1:end - 1) + 1];
  text = char(meta);
  for k = 1:count
    strings{k} = text(starts(k):stops(k) - 1);
  end
  pos = stops(end) + 1;
end
%=============================================================================
function blocks = readPropertyBlocks(words)
  % Each block: a count, then (name, kind, value) triples, padded to 8 bytes.
  blocks = {};
  k = 1;
  while k <= numel(words)
    count = words(k);
    blocks{end + 1} = reshape(words(k + 1:k + 3 * count), 3, count); %#ok<AGROW>
    k = k + 1 + 3 * count + mod(1 + 3 * count, 2);
  end
end
%=============================================================================
function name = classNameAt(strings, entry)
  name = '';
  if entry(1) > 0
    name = [strings{entry(1)}, '.'];
  end
  if entry(2) > 0
    name = [name, strings{entry(2)}];
  end
end
%=============================================================================
function value = propertyContent(kind, raw, strings, cells)
  switch kind
    case 0
      value = '';
      if raw > 0
        value = strings{raw};
      end
    case 1
      value = cells{raw + 3};
      refs = objectRefs(value);
      if ~isempty(refs) || isReference(value)
        value = struct('refs', refs);
      end
    otherwise
      value = logical(raw);
  end
end
%=============================================================================
function tf = isReference(value)
  tf = isa(value, 'uint32') && numel(value) >= 4 && value(1) == uint32(3707764736);
end
%=============================================================================
function refs = objectRefs(value)
  % uint32 [0xDD000000, ndims, dims..., object ids..., class id]
  refs = [];
  if ~isReference(value)
    return
  end
  value = double(value(:)');
  dimCount = value(2);
  count = prod(value(3:2 + dimCount));
  refs = value(3 + dimCount:2 + dimCount + count);
end
%=============================================================================
function value = propertyValue(object, name)
  value = [];
  k = find(strcmp(object.names, name), 1);
  if ~isempty(k)
    value = object.values{k};
  end
end
%=============================================================================
