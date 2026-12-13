%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function h5disp(varargin)
  % h5disp(filename)
  % h5disp(filename, location)
  % h5disp(filename, location, mode)
  % h5disp(..., 'TextEncoding', encoding)
  narginchk(1, 5);
  nargoutchk(0, 0);
  filename = convertStringsToChars(varargin{1});
  args = varargin(2:end);
  encoding = {};
  if numel(args) >= 2 && isTextScalar(args{end - 1}) && strcmpi(args{end - 1}, 'TextEncoding')
    encoding = {'TextEncoding', args{end}};
    args = args(1:end - 2);
  end
  if numel(args) > 2
    error('Nelson:h5disp:tooManyInputs', _('Too many input arguments.'));
  end
  location = '/';
  if numel(args) >= 1
    location = convertStringsToChars(args{1});
  end
  mode = 'simple';
  if numel(args) == 2
    mode = args{2};
    if ~isTextScalar(mode) || ~any(strcmpi(mode, {'min', 'simple'}))
      error('Nelson:h5disp:invalidMode', _('Mode must be ''min'' or ''simple''.'));
    end
    mode = lower(convertStringsToChars(mode));
  end
  info = h5info(filename, location, encoding{:});
  detailed = strcmp(mode, 'simple');
  [~, name, extension] = fileparts(info.Filename);
  fprintf('HDF5 %s%s \n', name, extension);
  if isfield(info, 'Groups')
    dispGroup(info, '', detailed);
  elseif isfield(info, 'Dataspace')
    dispDataset(info, '', detailed);
  else
    dispNamedDatatype(info, '', detailed);
  end
end
%=============================================================================
function tf = isTextScalar(value)
  tf = (ischar(value) && (isrow(value) || isempty(value))) || (isstring(value) && isscalar(value));
end
%=============================================================================
function dispGroup(group, indent, detailed)
  fprintf('%sGroup ''%s'' \n', indent, group.Name);
  inner = [indent, '    '];
  if detailed
    dispAttributes(group.Attributes, inner);
  end
  for k = 1:numel(group.Datasets)
    dispDataset(group.Datasets(k), inner, detailed);
  end
  if detailed
    for k = 1:numel(group.Datatypes)
      dispNamedDatatype(group.Datatypes(k), inner, detailed);
    end
    for k = 1:numel(group.Links)
      dispLink(group.Links(k), inner);
    end
  end
  for k = 1:numel(group.Groups)
    dispGroup(group.Groups(k), inner, detailed);
  end
end
%=============================================================================
function dispDataset(dataset, indent, detailed)
  fprintf('%sDataset ''%s'' \n', indent, dataset.Name);
  if ~detailed
    return
  end
  inner = [indent, '    '];
  fprintf('%sSize:  %s\n', inner, sizeText(dataset.Dataspace, dataset.Dataspace.Size));
  fprintf('%sMaxSize:  %s\n', inner, sizeText(dataset.Dataspace, dataset.Dataspace.MaxSize));
  dispLines(datatypeLines(dataset.Datatype), [inner, 'Datatype:   '], [inner, '    ']);
  if isempty(dataset.ChunkSize)
    fprintf('%sChunkSize:  []\n', inner);
  else
    fprintf('%sChunkSize:  %s\n', inner, dimensionsText(dataset.ChunkSize));
  end
  fprintf('%sFilters:  %s\n', inner, filtersText(dataset.Filters));
  fprintf('%sFillValue:  %s\n', inner, valueText(dataset.FillValue, dataset.Datatype.Class));
  dispAttributes(dataset.Attributes, inner);
end
%=============================================================================
function dispNamedDatatype(datatype, indent, detailed)
  fprintf('%sDatatype ''%s'' \n', indent, datatype.Name);
  if ~detailed
    return
  end
  inner = [indent, '    '];
  dispLines(datatypeLines(datatype), [inner, 'Datatype:   '], [inner, '    ']);
  dispAttributes(datatype.Attributes, inner);
end
%=============================================================================
function dispLink(link, indent)
  switch link.Type
    case 'soft link'
      fprintf('%sSoft Link ''%s'' to ''%s''\n', indent, link.Name, targetText(link.Value, 1));
    case 'external link'
      fprintf('%sExternal Link ''%s'' to file ''%s'', object ''%s''\n', indent, link.Name, ...
        targetText(link.Value, 1), targetText(link.Value, 2));
    case 'hard link'
      fprintf('%sHard Link ''%s'' to ''%s''\n', indent, link.Name, targetText(link.Value, 1));
    otherwise
      fprintf('%sUser-Defined Link ''%s''\n', indent, link.Name);
  end
end
%=============================================================================
function txt = targetText(value, index)
  txt = '';
  if iscell(value) && numel(value) >= index
    txt = value{index};
  end
end
%=============================================================================
function dispAttributes(attributes, indent)
  if isempty(attributes)
    return
  end
  fprintf('%sAttributes:\n', indent);
  for k = 1:numel(attributes)
    attribute = attributes(k);
    fprintf('%s    ''%s'':  %s\n', indent, attribute.Name, ...
      valueText(attribute.Value, attribute.Datatype.Class));
  end
end
%=============================================================================
function dispLines(lines, firstPrefix, nextPrefix)
  fprintf('%s%s\n', firstPrefix, lines{1});
  for k = 2:numel(lines)
    fprintf('%s%s\n', nextPrefix, lines{k});
  end
end
%=============================================================================
function lines = datatypeLines(datatype)
  % first line: summary of the datatype, next lines: its details
  if ischar(datatype.Type)
    switch datatype.Class
      case 'H5T_OPAQUE'
        lines = {'H5T_OPAQUE'; ['Tag: ', datatype.Type]};
      otherwise
        lines = {atomicText(datatype.Type)};
    end
    return
  end
  details = datatype.Type;
  lines = {datatype.Class};
  switch datatype.Class
    case 'H5T_STRING'
      if ischar(details.Length)
        lines{end + 1, 1} = 'String Length: variable';
      else
        lines{end + 1, 1} = sprintf('String Length: %d', details.Length);
      end
      lines{end + 1, 1} = ['Padding: ', details.Padding];
      lines{end + 1, 1} = ['Character Set: ', details.CharacterSet];
      lines{end + 1, 1} = ['Character Type: ', details.CharacterType];
    case 'H5T_COMPOUND'
      for k = 1:numel(details.Member)
        member = details.Member(k);
        memberLines = datatypeLines(member.Datatype);
        lines{end + 1, 1} = sprintf('Member ''%s'': %s', member.Name, memberLines{1});
        lines = [lines; indentLines(memberLines(2:end))];
      end
    case 'H5T_ENUM'
      lines{end + 1, 1} = ['Base Type: ', atomicText(details.Type)];
      for k = 1:numel(details.Member)
        lines{end + 1, 1} = sprintf('Member ''%s'': %d', details.Member(k).Name, ...
          details.Member(k).Value);
      end
    case 'H5T_ARRAY'
      lines{end + 1, 1} = ['Size: ', dimensionsText(details.Dimensions)];
      lines = [lines; baseTypeLines(details.Datatype)];
    case 'H5T_VLEN'
      lines = [lines; baseTypeLines(details)];
  end
end
%=============================================================================
function lines = baseTypeLines(datatype)
  lines = {};
  if ~isstruct(datatype)
    return
  end
  baseLines = datatypeLines(datatype);
  lines = [{['Base Type: ', baseLines{1}]}; indentLines(baseLines(2:end))];
end
%=============================================================================
function lines = indentLines(lines)
  lines = reshape(lines, [], 1);
  for k = 1:numel(lines)
    lines{k} = ['    ', lines{k}];
  end
end
%=============================================================================
function txt = atomicText(typeName)
  % name of the type, with the class its values are read as
  txt = typeName;
  className = '';
  if startsWith(typeName, 'H5T_IEEE_F32')
    className = 'single';
  elseif startsWith(typeName, 'H5T_IEEE_F64')
    className = 'double';
  elseif startsWith(typeName, 'H5T_STD_I') || startsWith(typeName, 'H5T_STD_U')
    bits = typeName(10:end - 2);
    if any(strcmp(bits, {'8', '16', '32', '64'}))
      if typeName(9) == 'U'
        className = ['uint', bits];
      else
        className = ['int', bits];
      end
    end
  end
  if ~isempty(className)
    txt = [typeName, ' (', className, ')'];
  end
end
%=============================================================================
function txt = sizeText(dataspace, dims)
  switch dataspace.Type
    case 'scalar'
      txt = 'scalar';
    case 'null'
      txt = 'null';
    otherwise
      txt = dimensionsText(dims);
  end
end
%=============================================================================
function txt = dimensionsText(dims)
  parts = cell(1, numel(dims));
  for k = 1:numel(dims)
    if isinf(dims(k))
      parts{k} = 'Inf';
    else
      parts{k} = sprintf('%d', dims(k));
    end
  end
  txt = strjoin(parts, 'x');
end
%=============================================================================
function txt = filtersText(filters)
  if isempty(filters)
    txt = 'none';
    return
  end
  parts = cell(1, numel(filters));
  for k = 1:numel(filters)
    parts{k} = filters(k).Name;
    if strcmp(filters(k).Name, 'deflate') && ~isempty(filters(k).Data)
      parts{k} = sprintf('deflate(%d)', filters(k).Data(1));
    end
  end
  txt = strjoin(parts, ', ');
end
%=============================================================================
function txt = valueText(value, className)
  % short values are shown, the others are summarized by size and class
  maxElements = 10;
  if ischar(value) && (isrow(value) || isempty(value))
    txt = ['''', value, ''''];
  elseif isempty(value)
    txt = '[]';
  elseif (isnumeric(value) || islogical(value)) && isvector(value) && numel(value) <= maxElements
    txt = strtrim(sprintf('%g ', double(value)));
  elseif iscellstr(value) && isvector(value) && numel(value) <= maxElements
    parts = cell(1, numel(value));
    for k = 1:numel(value)
      parts{k} = ['''', value{k}, ''''];
    end
    txt = strjoin(parts, ', ');
  else
    txt = [dimensionsText(size(value)), ' ', className];
  end
end
%=============================================================================
