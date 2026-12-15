source = 'y = k * x;';
oldDirectory = pwd();
[tree, diagnostics] = nelson.introspection.astparse(source, 'Source', 'text');
assert_isequal(pwd(), oldDirectory);
assert_istrue(isstruct(tree));
assert_isequal(tree.schemaVersion, '1.4.0');
assert_isequal(tree.source.kind, 'text');
assert_isequal(tree.source.name, '<memory>');
assert_isequal(tree.source.encoding, 'UTF-8');
assert_isequal(tree.source.revision, '');
assert_isequal(tree.source.hashAlgorithm, 'SHA-256');
assert_isequal(length(tree.source.hash), 64);
assert_isequal(tree.source.hash, ...
  'a26f63321f3f158c291ad7f45da31f57cfb5608436505df358e849dca713ec00');
assert_isequal(tree.source.positionEncoding, 'utf8');
assert_istrue(tree.complete);
assert_istrue(~isfield(tree, 'comments'));
assert_istrue(~isfield(tree, 'tokens'));
assert_isequal(tree.requiredFeatures, ...
  {'ordered-node-ids', 'utf8-byte-spans', 'named-node-roles'});
assert_isequal(tree.root.span.startByte, uint64(0));
assert_isequal(tree.root.span.endByte, uint64(10));
assert_isequal(tree.root.span.startLine, uint64(1));
assert_isequal(tree.root.span.endColumn, uint64(11));
assert_isequal(tree.root.children{1}.span.endByte, uint64(10));
assert_istrue(isstruct(diagnostics));
assert_isequal(size(diagnostics), [0 1]);
script = tree.root.children{1};
assert_isequal(script.kind, 'Script');
binaryNode = script.children{1}.children{1}.children{2};
assert_isequal(binaryNode.kind, 'Binary');
assert_isequal(binaryNode.left.kind, 'Name');
assert_isequal(binaryNode.left.text, 'k');
assert_isequal(binaryNode.left.id, binaryNode.id + 1);
assert_isequal(binaryNode.right.kind, 'Name');
assert_isequal(binaryNode.right.text, 'x');
assert_isequal(binaryNode.right.id, binaryNode.id + 2);

json = nelson.introspection.astparse(source, 'Source', 'text', 'Format', 'json');
assert_istrue(ischar(json));
assert_istrue(~isempty(strfind(json, '"endByte":10')));
assert_istrue(~isempty(strfind(json, '"operator":"*"')));
assert_istrue(~isempty(strfind(json, '"left":{"kind":"Name"')));
assert_istrue(~isempty(strfind(json, '"right":{"kind":"Name"')));
assert_istrue(isempty(strfind(json, '"precision":"unknown"')));
assert_istrue(~isempty(strfind(json, ...
    '"span":{"startByte":4,"endByte":9,"startLine":1,"startColumn":5,"endLine":1,"endColumn":10,"precision":"exact"}')));
assert_istrue(~isempty(strfind(json, ...
    '"operatorSpan":{"startByte":6,"endByte":7,"startLine":1,"startColumn":7,"endLine":1,"endColumn":8,"precision":"exact"}')));
assert_istrue(~isempty(strfind(json, ...
  '"text":"y","children":[],"span":{"startByte":0,"endByte":1,"startLine":1,"startColumn":1,"endLine":1,"endColumn":2,"precision":"exact"}')));
operatorSource = ['elementwise = a .* b;' char(10) 'matrixwise = a * b;'];
operatorJson = nelson.introspection.astparse(operatorSource, 'Source', 'text', 'Format', 'json');
assert_istrue(~isempty(strfind(operatorJson, '"operator":".*"')));
assert_istrue(~isempty(strfind(operatorJson, '"operator":"*"')));
transposeSource = ['nonconjugate = a.' char(39) ';' char(10) ...
  'conjugate = a' char(39) ';'];
transposeJson = nelson.introspection.astparse(transposeSource, 'Source', 'text', 'Format', 'json');
assert_istrue(~isempty(strfind(transposeJson, ['"operator":".' char(39) '"'])));
assert_istrue(~isempty(strfind(transposeJson, ['"operator":"' char(39) '"'])));
ambiguousTree = nelson.introspection.astparse('result = f(x);', 'Source', 'text');
ambiguousName = ambiguousTree.root.children{1}.children{1}.children{1}.children{2}.children{1};
assert_isequal(ambiguousName.kind, 'Name');
assert_isequal(ambiguousName.text, 'f');
assert_isequal(ambiguousName.children{1}.kind, 'ParenApply');
metaclassSource = ['value = ?ClassdefOverloadDispatch;' char(10) 'after = 7;'];
metaclassJson = nelson.introspection.astparse(metaclassSource, 'Source', 'text', 'Format', 'json');
metaclassStart = strfind(metaclassSource, '?') - 1;
metaclassText = '?ClassdefOverloadDispatch';
metaclassEnd = metaclassStart + length(metaclassText);
assert_istrue(~isempty(strfind(metaclassJson, '"kind":"MetaClassQuery"')));
assert_istrue(~isempty(strfind(metaclassJson, ['"text":"' metaclassText '"'])));
assert_istrue(~isempty(strfind(metaclassJson, ['"name":"' metaclassText(2:end) '"'])));
assert_istrue(~isempty(strfind(metaclassJson, sprintf( ...
  '"span":{"startByte":%d,"endByte":%d,"startLine":1,"startColumn":%d,"endLine":1,"endColumn":%d,"precision":"exact"}', ...
  metaclassStart, metaclassEnd, metaclassStart + 1, metaclassEnd + 1))));
afterAssignment = strfind(metaclassSource, '= 7') - 1;
assert_istrue(~isempty(strfind(metaclassJson, sprintf( ...
  '"operatorSpan":{"startByte":%d,"endByte":%d,"startLine":2,"startColumn":7,"endLine":2,"endColumn":8,"precision":"exact"}', ...
  afterAssignment, afterAssignment + 1))));
afterStart = strfind(metaclassSource, 'after') - 1;
assert_istrue(~isempty(strfind(metaclassJson, sprintf( ...
  '"text":"after","children":[],"span":{"startByte":%d,"endByte":%d,"startLine":2,"startColumn":1,"endLine":2,"endColumn":6,"precision":"exact"}', ...
  afterStart, afterStart + length('after')))));
metaclassTree = nelson.introspection.astparse(metaclassSource, 'Source', 'text');
metaclassNode = metaclassTree.root.children{1}.children{1}.children{1} ...
    .children{2}.children{1};
assert_isequal(metaclassNode.kind, 'MetaClassQuery');
assert_isequal(metaclassNode.text, metaclassText);
assert_isequal(metaclassNode.name, metaclassText(2:end));
assert_isequal(metaclassNode.span.startByte, uint64(metaclassStart));
assert_isequal(metaclassNode.span.endByte, uint64(metaclassEnd));
assert_istrue(~isempty(strfind(metaclassJson, ['"text":"after"'])));
metaclassLiteralSource = ['text = ' char(34) '?ClassdefOverloadDispatch' char(34) ';' char(10) '% ?ClassdefOverloadDispatch' char(10) 'after = 1;'];
metaclassLiteralJson = nelson.introspection.astparse(metaclassLiteralSource, 'Source', 'text', 'Format', 'json');
assert_istrue(isempty(strfind(metaclassLiteralJson, '"kind":"MetaClassQuery"')));
assert_istrue(~isempty(strfind(metaclassLiteralJson, '"text":"after"')));
ignoredOutputTree = nelson.introspection.astparse('[~, value] = size([1 2]);', 'Source', 'text');
ignoredOutputNode = ignoredOutputTree.root.children{1}.children{1}.children{1} ...
    .children{1}.children{1}.children{1}.children{1};
assert_isequal(ignoredOutputNode.kind, 'IgnoredOutput');
assert_istrue(~isfield(ignoredOutputNode, 'text'));
assert_isequal(ignoredOutputNode.span.startByte, uint64(1));
assert_isequal(ignoredOutputNode.span.endByte, uint64(2));
controlSource = ['if condition' char(10) 'value = 1;' char(10) 'end'];
controlJson = nelson.introspection.astparse(controlSource, 'Source', 'text', 'Format', 'json');
assert_istrue(~isempty(strfind(controlJson, '"kind":"If"')));
assert_istrue(~isempty(strfind(controlJson, '"kind":"Branch"')));
assert_istrue(~isempty(strfind(controlJson, '"text":"if"')));
assert_istrue(~isempty(strfind(controlJson, ...
  '"keywordSpan":{"startByte":0,"endByte":2,"startLine":1,"startColumn":1,"endLine":1,"endColumn":3,"precision":"exact"}')));
loopSource = ['for item = 1:2' char(10) 'value = item;' char(10) 'end'];
[loopTree, loopDiagnostics] = nelson.introspection.astparse(loopSource, 'Source', 'text');
assert_istrue(loopTree.complete);
assert_istrue(isempty(loopDiagnostics));
loopNode = loopTree.root.children{1}.children{1}.children{1};
assert_isequal(loopNode.kind, 'For');
assert_isequal(loopNode.variable.text, 'item');
assert_isequal(loopNode.iterable.kind, 'Range');
assert_isequal(loopNode.body.kind, 'Block');
branchSource = ['if condition' char(10) 'value = 1;' char(10) ...
  'else' char(10) 'value = 0;' char(10) 'end'];
[branchTree, branchDiagnostics] = nelson.introspection.astparse(branchSource, 'Source', 'text');
assert_istrue(branchTree.complete);
assert_istrue(isempty(branchDiagnostics));
ifNode = branchTree.root.children{1}.children{1}.children{1};
assert_isequal(ifNode.kind, 'If');
assert_isequal(numel(ifNode.branches), 2);
assert_isequal(ifNode.branches{1}.condition.kind, 'Name');
assert_isequal(ifNode.branches{2}.text, 'else');
assert_istrue(~isfield(ifNode.branches{2}, 'condition'));
advancedSource = ['for k = 1:3' char(10) 'if k == 2' char(10) 'continue;' char(10) ...
  'elseif k == 3' char(10) 'break;' char(10) 'else' char(10) 'value = k;' char(10) ...
  'end' char(10) 'end' char(10) 'while value' char(10) 'break;' char(10) 'end' char(10) ...
  'switch value' char(10) 'case 1' char(10) 'value = 2;' char(10) ...
  'case 2' char(10) 'value = 3;' char(10) 'otherwise' char(10) 'value = 4;' char(10) ...
  'end' char(10) 'try' char(10) 'value = f(value);' char(10) 'catch err' char(10) ...
  'value = 0;' char(10) 'end' char(10) 'return;'];
advancedTree = nelson.introspection.astparse(advancedSource, 'Source', 'text');
assert_istrue(advancedTree.complete);
advancedStatements = advancedTree.root.children{1}.children;
forNode = advancedStatements{1}.children{1};
whileNode = advancedStatements{2}.children{1};
switchNode = advancedStatements{3}.children{1};
tryNode = advancedStatements{4}.children{1};
returnNode = advancedStatements{5}.children{1};
assert_isequal(forNode.kind, 'For');
assert_isequal(forNode.body.children{1}.children{1}.kind, 'If');
assert_isequal(forNode.body.children{1}.children{1}.branches{2}.body.children{1}.children{1}.kind, 'Break');
assert_isequal(whileNode.kind, 'While');
assert_isequal(whileNode.body.children{1}.children{1}.kind, 'Break');
assert_isequal(switchNode.kind, 'Switch');
assert_isequal(numel(switchNode.cases), 2);
assert_isequal(switchNode.cases{1}.kind, 'Case');
assert_isequal(switchNode.otherwise.text, 'otherwise');
assert_isequal(tryNode.kind, 'Try');
assert_isequal(tryNode.handler.kind, 'Catch');
assert_isequal(tryNode.handler.binding.text, 'err');
assert_isequal(returnNode.kind, 'Return');
assert_isequal(advancedSource(double(forNode.span.startByte) + 1:double(forNode.span.startByte) + 3), 'for');
crlfJson = nelson.introspection.astparse([source char(13) char(10)], 'Source', 'text', 'Format', 'json');
assert_istrue(~isempty(strfind(crlfJson, ...
    '"span":{"startByte":4,"endByte":9,"startLine":1,"startColumn":5,"endLine":1,"endColumn":10,"precision":"exact"}')));
mixedLineEndings = ['% first' char(13) char(10) '% second' char(13) source];
mixedLineEndingJson = nelson.introspection.astparse(mixedLineEndings, 'Source', 'text', 'Format', 'json');
assert_istrue(~isempty(strfind(mixedLineEndingJson, ...
  '"span":{"startByte":22,"endByte":27,"startLine":3,"startColumn":5,"endLine":3,"endColumn":10,"precision":"exact"}')));
commentSource = ['% header' char(10) 'value = "not % comment"; % tail' char(10) ...
  '%{ block' char(10) 'inside' char(10) '%}' char(10) 'next = value;'];
commentTree = nelson.introspection.astparse(commentSource, 'Source', 'text', 'IncludeComments', true);
assert_istrue(commentTree.complete);
assert_isequal(numel(commentTree.comments), 3);
assert_isequal(commentTree.comments{1}.kind, 'line');
assert_isequal(commentTree.comments{1}.text, '% header');
assert_isequal(commentTree.comments{2}.text, '% tail');
assert_isequal(commentTree.comments{3}.kind, 'block');
assert_isequal(commentTree.comments{3}.text, ['%{ block' char(10) 'inside' char(10) '%}']);
assert_isequal(commentTree.comments{1}.span.startByte, uint64(0));
commentJson = nelson.introspection.astparse(commentSource, 'Source', 'text', 'Format', 'json', ...
  'IncludeComments', true);
assert_istrue(~isempty(strfind(commentJson, '"comments":[')));
assert_istrue(~isempty(strfind(commentJson, '"kind":"block"')));
tokenSource = ['value = 1;' char(10) 'next = value + 2; % trailing'];
tokenTree = nelson.introspection.astparse(tokenSource, 'Source', 'text', 'IncludeTokens', true);
assert_istrue(tokenTree.complete);
assert_istrue(isfield(tokenTree, 'tokens'));
tokenKinds = cell(1, numel(tokenTree.tokens));
tokenTexts = cell(1, numel(tokenTree.tokens));
for k = 1:numel(tokenTree.tokens)
  tokenKinds{k} = tokenTree.tokens{k}.kind;
  tokenTexts{k} = tokenTree.tokens{k}.text;
  tokenSpan = tokenTree.tokens{k}.span;
  assert_isequal(tokenSpan.precision, 'exact');
  assert_isequal(tokenTexts{k}, ...
    tokenSource(double(tokenSpan.startByte) + 1:double(tokenSpan.endByte)));
end
assert_isequal(tokenTexts{1}, 'value');
assert_istrue(any(strcmp(tokenKinds, 'identifier')));
assert_istrue(any(strcmp(tokenKinds, 'separator')));
assert_istrue(~any(strcmp(tokenTexts, '% trailing')));
tokenJson = nelson.introspection.astparse('value = 1;', 'Source', 'text', 'Format', 'json', ...
  'IncludeTokens', true);
assert_istrue(~isempty(strfind(tokenJson, '"tokens":[')));
continuationSource = ['value = 1 ...' char(13) char(10) '% continuation' ...
  char(13) char(10) ' + 2;'];
continuationTree = nelson.introspection.astparse(continuationSource, 'Source', 'text', ...
  'IncludeComments', true, 'IncludeTokens', true, 'PositionEncoding', 'utf16');
assert_istrue(continuationTree.complete);
assert_isequal(numel(continuationTree.comments), 1);
assert_isequal(continuationTree.comments{1}.text, '% continuation');
assert_isequal(continuationTree.comments{1}.span.startLine, uint64(2));
assert_isequal(continuationTree.comments{1}.span.startUtf16, ...
  continuationTree.comments{1}.span.startByte);
continuationFound = false;
for k = 1:numel(continuationTree.tokens)
  if strcmp(continuationTree.tokens{k}.text, '...')
    continuationFound = true;
    assert_isequal(continuationTree.tokens{k}.kind, 'separator');
  end
end
assert_istrue(continuationFound);
argumentLexSource = ['function y = f(x)' char(10) 'arguments' char(10) ...
  ' % argument help' char(10) ' x (1,1) double {mustBeFinite} = 1' char(10) ...
  'end' char(10) 'y = x;' char(10) 'end'];
argumentLexTree = nelson.introspection.astparse(argumentLexSource, 'Source', 'text', ...
  'IncludeComments', true, 'IncludeTokens', true);
assert_istrue(argumentLexTree.complete);
assert_isequal(argumentLexTree.comments{1}.text, '% argument help');
validatorFound = false;
for k = 1:numel(argumentLexTree.tokens)
  if strcmp(argumentLexTree.tokens{k}.text, 'mustBeFinite')
    validatorFound = true;
  end
end
assert_istrue(validatorFound);
queryTokenSource = ['value = ?ClassdefOverloadDispatch; % query' char(10) 'after = 7;'];
queryTokenTree = nelson.introspection.astparse(queryTokenSource, 'Source', 'text', ...
  'IncludeComments', true, 'IncludeTokens', true);
assert_istrue(queryTokenTree.complete);
assert_isequal(queryTokenTree.comments{1}.text, '% query');
queryFound = false;
for k = 1:numel(queryTokenTree.tokens)
  queryToken = queryTokenTree.tokens{k};
  assert_isequal(queryToken.text, queryTokenSource( ...
    double(queryToken.span.startByte) + 1:double(queryToken.span.endByte)));
  if strcmp(queryToken.kind, 'metaclassQuery')
    queryFound = true;
    assert_isequal(queryToken.text, '?ClassdefOverloadDispatch');
  end
end
assert_istrue(queryFound);
nestedSource = ['function y = outer(x)' char(10) '% outer help' char(10) ...
  'y = inner(x);' char(10) 'function z = inner(a)' char(10) ...
  '% inner help' char(10) 'z = a + 1;' char(10) 'end' char(10) 'end'];
nestedTree = nelson.introspection.astparse(nestedSource, 'Source', 'text', ...
  'IncludeComments', true, 'IncludeTokens', true);
assert_istrue(nestedTree.complete);
assert_isequal(numel(nestedTree.comments), 2);
endCount = 0;
for k = 1:numel(nestedTree.tokens)
  nestedToken = nestedTree.tokens{k};
  if strcmp(nestedToken.text, 'end')
    endCount = endCount + 1;
  end
  assert_isequal(nestedToken.text, nestedSource( ...
    double(nestedToken.span.startByte) + 1:double(nestedToken.span.endByte)));
end
assert_isequal(endCount, 2);
tabSource = [char(9) ' y = k * x;'];
tabJson = nelson.introspection.astparse(tabSource, 'Source', 'text', 'Format', 'json');
assert_istrue(~isempty(strfind(tabJson, ...
  '"span":{"startByte":6,"endByte":11,"startLine":1,"startColumn":7,"endLine":1,"endColumn":12,"precision":"exact"}')));
unicodePrefix = '% café';
unicodeSource = [unicodePrefix char(10) source];
unicodeJson = nelson.introspection.astparse(unicodeSource, 'Source', 'text', 'Format', 'json');
% The UTF-8 bytes before k are 7 for the accented comment, one newline, then 4.
unicodeStartByte = 12;
unicodeEndByte = unicodeStartByte + 5;
expectedUnicodeSpan = sprintf('"span":{"startByte":%d,"endByte":%d,"startLine":2,"startColumn":5,"endLine":2,"endColumn":10,"precision":"exact"}', ...
    unicodeStartByte, unicodeEndByte);
assert_istrue(~isempty(strfind(unicodeJson, expectedUnicodeSpan)));
assert_istrue(~isempty(strfind(unicodeJson, ...
    sprintf('"operatorSpan":{"startByte":%d,"endByte":%d,"startLine":2,"startColumn":7,"endLine":2,"endColumn":8,"precision":"exact"}', ...
        unicodeStartByte + 2, unicodeStartByte + 3))));
decomposedPrefix = ['% e', char(769)];
decomposedSource = [decomposedPrefix char(10) source];
decomposedJson = nelson.introspection.astparse(decomposedSource, 'Source', 'text', 'Format', 'json');
decomposedStartByte = 10;
assert_istrue(~isempty(strfind(decomposedJson, ...
  sprintf('"span":{"startByte":%d,"endByte":%d,"startLine":2,"startColumn":5,"endLine":2,"endColumn":10,"precision":"exact"}', ...
    decomposedStartByte, decomposedStartByte + 5))));
utf16Source = ['% 😀' char(10) source];
utf16Json = nelson.introspection.astparse(utf16Source, 'Source', 'text', 'Format', 'json', ...
  'PositionEncoding', 'utf16', 'Revision', 'editor-17');
assert_istrue(~isempty(strfind(utf16Json, ...
  '"startUtf16":9,"endUtf16":14')));
assert_istrue(~isempty(strfind(utf16Json, ...
  '"startUtf16":11,"endUtf16":12')));
utf16Tree = nelson.introspection.astparse(utf16Source, 'Source', 'text', 'Revision', 'editor-17');
assert_isequal(utf16Tree.source.revision, 'editor-17');
assert_isequal(utf16Tree.source.positionEncoding, 'utf8');
utf16Positions = nelson.introspection.astparse(['% 😀' char(13) char(10) 'x = 1;' char(10) 'y = 2;'], ...
  'Source', 'text', 'PositionEncoding', 'utf16');
assert_isequal(utf16Positions.root.children{1}.children{2}.span.startUtf16, uint64(13));
assert_isequal(utf16Positions.root.span.endUtf16, uint64(19));
shortcutTree = nelson.introspection.astparse(['dir = 1;' char(10) 'dir' char(10) 'x = 2;'], 'Source', 'text');
shortcutStatements = shortcutTree.root.children{1}.children;
assert_isequal(shortcutStatements{2}.children{1}.kind, 'Expression');
assert_isequal(shortcutStatements{2}.children{1}.children{1}.text, 'dir');
shortcutCommand = nelson.introspection.astparse(['addpath ./utils/;' char(10) 'x = 1;'], 'Source', 'text');
assert_isequal(shortcutCommand.root.children{1}.children{1}.children{1}.kind, 'Command');
longPrefix = repmat(['% line' char(10)], 1, 70000);
longSource = [longPrefix source];
longJson = nelson.introspection.astparse(longSource, 'Source', 'text', 'Format', 'json');
longStartByte = 70000 * 7 + 4;
longEndByte = longStartByte + 5;
expectedLongSpan = sprintf('"span":{"startByte":%d,"endByte":%d,"startLine":70001,"startColumn":5,"endLine":70001,"endColumn":10,"precision":"exact"}', ...
    longStartByte, longEndByte);
assert_istrue(~isempty(strfind(longJson, expectedLongSpan)));
tokenRequest = nelson.introspection.astparse(source, 'Source', 'text', 'IncludeTokens', true);
assert_istrue(tokenRequest.complete);
assert_istrue(isempty(tokenRequest.diagnostics));
assert_istrue(~isempty(tokenRequest.tokens));

functionSource = ['function y = astparse_fixture(x)' char(10) 'y = x * 2;' char(10) 'end'];
functionTree = nelson.introspection.astparse(functionSource, 'Source', 'text');
functionNode = functionTree.root.children{1};
assert_isequal(functionNode.kind, 'Function');
assert_isequal(functionNode.name, 'astparse_fixture');
assert_isequal(functionNode.inputs, {'x'});
assert_isequal(functionNode.outputs, {'y'});
ignoredOutputFunction = ['function [~, value] = astparse_ignored_output_fixture(x)' ...
  char(10) 'value = x;' char(10) 'end'];
ignoredOutputFunctionTree = nelson.introspection.astparse(ignoredOutputFunction, 'Source', 'text');
assert_isequal(ignoredOutputFunctionTree.root.children{1}.outputs{1}, '~');
assert_isequal(ignoredOutputFunctionTree.root.children{1}.outputs{2}, 'value');

signatureSource = ['function y = astparse_signature_fixture(value)' char(10) ...
  'arguments' char(10) '  value (1,1) double = 2' char(10) ...
  'end' char(10) 'y = value;' char(10) 'end'];
signatureTree = nelson.introspection.astparse(signatureSource, 'Source', 'text');
signature = signatureTree.root.children{1}.signature;
assert_isequal(signature.declaredInputs, {'value'});
assert_isequal(signature.executionInputs, {'value'});
assert_isequal(signature.inputs{1}.name, 'value');
assert_isequal(signature.inputs{1}.defaultValue, '2');

argumentsTestPath = fullfile(nelsonroot(), 'modules', 'interpreter', 'tests', 'arguments');
addpath(argumentsTestPath);
global arguments_default_eval_count
arguments_default_eval_count = 0;
argumentsSource = ['function y = astparse_arguments_fixture(value)' char(10) ...
  'arguments' char(10) ...
  '  value = arguments_default_eval_counter()' char(10) ...
  'end' char(10) ...
  'y = value;' char(10) 'end'];
argumentsTree = nelson.introspection.astparse(argumentsSource, 'Source', 'text');
assert_istrue(argumentsTree.complete);
assert_isequal(arguments_default_eval_count, 0);
clear global arguments_default_eval_count
rmpath(argumentsTestPath);

invalidTree = nelson.introspection.astparse('function y = incomplete(', 'Source', 'text');
assert_istrue(~invalidTree.complete);
assert_istrue(~isempty(invalidTree.diagnostics));
again = nelson.introspection.astparse(source, 'Source', 'text');
assert_isequal(again, tree);

filePath = [tempname() '.m'];
fileId = fopen(filePath, 'w');
fprintf(fileId, 'y = k * x;');
fclose(fileId);
fileCleanup = onCleanup(@() delete(filePath));
fileTree = nelson.introspection.astparse(filePath);
assert_isequal(fileTree.source.kind, 'file');
assert_isequal(fileTree.source.encoding, 'UTF-8');
[~, fileName] = fileparts(filePath);
assert_isequal(fileTree.source.name, [fileName, '.m']);
assert_isequal(length(fileTree.source.hash), 64);
assert_istrue(fileTree.complete);

utf16Path = [tempname() '.m'];
fileId = fopen(utf16Path, 'wb');
fwrite(fileId, uint8([255 254 120 0 32 0 61 0 32 0 49 0 59 0]), 'uint8');
fclose(fileId);
utf16Cleanup = onCleanup(@() delete(utf16Path));
utf16Tree = nelson.introspection.astparse(utf16Path);
assert_isequal(utf16Tree.source.encoding, 'UTF-16LE');
assert_isequal(utf16Tree.source.hash, ...
  'b5e333eaf860dc9d6e9fabaf6e472f4ca9715e289d25fd27e5b604ad5a2b12d4');
assert_istrue(utf16Tree.complete);

missingPath = [tempname() '.m'];
[missingTree, missingDiagnostics] = nelson.introspection.astparse(missingPath);
assert_istrue(~missingTree.complete);
assert_isequal(missingDiagnostics.code, 'NLS-AST-003');

unicodeTree = nelson.introspection.astparse('message = "café";', 'Source', 'text');
assert_istrue(unicodeTree.complete);
literalTree = nelson.introspection.astparse(['a = 0x2A; b = "café"; c = ' char(39) 'it' char(39) char(39) 's' char(39) ';'], ...
  'Source', 'text');
literalStatements = literalTree.root.children{1}.children;
literal = literalStatements{1}.children{1}.children{2};
assert_isequal(literal.text, '42');
assert_isequal(literal.lexeme, '0x2A');
assert_isequal(literal.span.startByte, uint64(4));
assert_isequal(literal.span.endByte, uint64(8));
assert_isequal(literalStatements{2}.children{1}.children{2}.lexeme, '"café"');
assert_isequal(literalStatements{3}.children{1}.children{2}.text, ['it' char(39) 's']);
assert_isequal(literalStatements{3}.children{1}.children{2}.lexeme, ...
  [char(39) 'it' char(39) char(39) 's' char(39)]);
accessTree = nelson.introspection.astparse('v = A(1, end - 1);', 'Source', 'text');
accessName = accessTree.root.children{1}.children{1}.children{1}.children{2}.children{1};
accessIndex = accessName.children{1};
assert_isequal(accessIndex.kind, 'ParenApply');
assert_isequal(accessIndex.children{2}.left.kind, 'EndIndex');
assert_isequal(accessIndex.children{2}.left.dimension, uint64(2));
groupTree = nelson.introspection.astparse('v = (a + b) * c;', 'Source', 'text');
groupNode = groupTree.root.children{1}.children{1}.children{1}.children{2}.left;
assert_isequal(groupNode.kind, 'Group');
assert_isequal(groupNode.span.startByte, uint64(4));
assert_isequal(groupNode.span.endByte, uint64(11));
declarationTree = nelson.introspection.astparse(['global x y' char(10) 'persistent z' char(10) 'import pkg.*'], ...
  'Source', 'text');
declarations = declarationTree.root.children{1}.children;
assert_isequal(declarations{1}.children{1}.kind, 'Global');
assert_isequal(declarations{2}.children{1}.kind, 'Persistent');
assert_isequal(declarations{3}.children{1}.kind, 'Import');
manyStatements = nelson.introspection.astparse(repmat(['x = 1;' char(10)], 1, 1000), 'Source', 'text');
assert_istrue(manyStatements.complete);
assert_isequal(numel(manyStatements.root.children{1}.children), 1000);
[deepJson, deepDiagnostics] = nelson.introspection.astparse(['x = 1' repmat('+1', 1, 3000) ';'], ...
  'Source', 'text', 'Format', 'json');
assert_istrue(~isempty(deepJson));
assert_isequal(deepDiagnostics.code, 'NLS-AST-UNSUPPORTED');
assert_isequal(missingDiagnostics.producer, 'Nelson');
assert_isequal(missingDiagnostics.phase, 'source');
assert_isequal(missingDiagnostics.primarySpan.precision, 'unknown');

classSource = ['classdef AstparseDemo' char(10) 'end'];
[classTree, classDiagnostics] = nelson.introspection.astparse(classSource, 'Source', 'text');
assert_istrue(classTree.complete);
assert_istrue(isempty(classDiagnostics));
assert_isequal(classTree.root.children{1}.kind, 'Class');
assert_isequal(classTree.root.children{1}.name, 'AstparseDemo');

% Class members are exported in source order without evaluating defaults.
classSource = ['classdef (Sealed) Demo < Base' char(13) char(10) ...
  'properties (SetAccess = private)' char(13) char(10) ...
  ' Value (1,1) double = error(''must not execute'')' char(13) char(10) ...
  'end' char(13) char(10) 'methods' char(13) char(10) ...
  'function y = read(obj, x)' char(13) char(10) ...
  'y = x + 1;' char(13) char(10) 'end' char(13) char(10) ...
  'end' char(13) char(10) 'events' char(13) char(10) ...
  'Changed' char(13) char(10) 'end' char(13) char(10) 'end'];
[classTree, classDiagnostics] = nelson.introspection.astparse(classSource, 'Source', 'text');
assert_istrue(classTree.complete);
assert_istrue(isempty(classDiagnostics));
classNode = classTree.root.children{1};
assert_isequal(classNode.name, 'Demo');
assert_isequal(classNode.attributes, {'Sealed'});
assert_isequal(classNode.superclasses, {'Base'});
assert_isequal(classNode.children{1}.kind, 'Property');
assert_istrue(classNode.children{1}.hasDefault);
assert_isequal(classNode.children{1}.defaultExpression, 'error(''must not execute'')');
assert_isequal(classNode.children{2}.kind, 'Method');
assert_isequal(classNode.children{2}.signature.declaredInputs, {'obj', 'x'});
assert_isequal(classNode.children{3}.kind, 'Event');
methodJson = nelson.introspection.astparse(classSource, 'Source', 'text', 'Format', 'json', 'PositionEncoding', 'utf16');
assert_istrue(~isempty(strfind(methodJson, '"operator":"+","operatorSpan"')));
assert_istrue(isempty(strfind(methodJson, '"argumentSource"')));

noDefaultTree = nelson.introspection.astparse(['classdef NoDefault' char(10) 'properties' char(10) ...
  'Value' char(10) 'end' char(10) 'end'], 'Source', 'text');
assert_istrue(noDefaultTree.complete);
assert_istrue(~noDefaultTree.root.children{1}.children{1}.hasDefault);
assert_isequal(noDefaultTree.root.children{1}.children{1}.defaultExpression, '');

enumTree = nelson.introspection.astparse(['classdef Color' char(10) 'enumeration' char(10) ...
  'Red(1)' char(10) 'Blue(2)' char(10) 'end' char(10) 'end'], 'Source', 'text');
assert_istrue(enumTree.complete);
assert_isequal(enumTree.root.children{1}.children{2}.argumentSource, '2');

[invalidClass, invalidClassDiagnostics] = nelson.introspection.astparse(['classdef Invalid' char(10) ...
  'properties' char(10) '123' char(10) 'end' char(10) 'end'], 'Source', 'text');
assert_istrue(~invalidClass.complete);
assert_isequal(invalidClass.root.children{1}.children{1}.kind, 'UnsupportedSyntax');
assert_isequal(invalidClassDiagnostics.code, 'NLS-AST-UNSUPPORTED');

signatureClass = ['classdef SignatureClass' char(10) 'methods' char(10) ...
  'function y = read(obj, x)' char(10) 'arguments' char(10) ...
  'obj' char(10) 'x double' char(10) 'end' char(10) 'y = x;' char(10) ...
  'end' char(10) 'end' char(10) 'end'];
signatureTree = nelson.introspection.astparse(signatureClass, 'Source', 'text');
assert_istrue(signatureTree.complete);
signatureNode = signatureTree.root.children{1}.children{1}.signature;
assert_isequal(signatureNode.inputs{2}.sourceLine, uint64(6));
assert_isequal(signatureNode.inputs{2}.span.startLine, uint64(6));
assert_isequal(signatureNode.inputs{2}.span.endLine, uint64(6));
assert_isequal(signatureNode.inputs{2}.span.precision, 'exact');

signatureText = ['function y = example(x)' char(13) char(10) ...
  'arguments' char(13) char(10) ...
  '  x (1, ...' char(13) char(10) '     2) double = [1 2]' char(13) char(10) ...
  'end' char(13) char(10) 'y = x;' char(13) char(10) 'end'];
signatureTree = nelson.introspection.astparse(signatureText, 'Source', 'text');
argumentSpan = signatureTree.root.children{1}.signature.inputs{1}.span;
assert_isequal(argumentSpan.startLine, uint64(3));
assert_isequal(argumentSpan.endLine, uint64(4));
assert_isequal(signatureText(double(argumentSpan.startByte) + 1:double(argumentSpan.endByte)), ...
  ['  x (1, ...' char(13) char(10) '     2) double = [1 2]']);

global astparse_execution_marker;
astparse_execution_marker = 0;
nelson.introspection.astparse('astparse_execution_marker = 1;', 'Source', 'text');
assert_isequal(astparse_execution_marker, 0);

assert_checkerror("nelson.introspection.astparse('x', 'Source', 'unknown')", ...
    "Source must be 'file' or 'text'.");
assert_checkerror("nelson.introspection.astparse('x', 'Format', 'unknown')", ...
    "Format must be 'struct' or 'json'.");
assert_checkerror("nelson.introspection.astparse('x', 'SchemaVersion', '2.0.0')", ...
    "Requested AST schema version is not available.");
assert_checkerror("nelson.introspection.astparse('x', 'PositionEncoding', 'utf32')", ...
    "PositionEncoding must be 'utf8' or 'utf16'.");
