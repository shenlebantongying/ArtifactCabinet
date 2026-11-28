% https://www.mathworks.com/matlabcentral/cody/groups/286/problems/152

clear S
S.foo = 'hello';
S.bar = 3.14;

function c= struct2namedCell(S)
sf=fieldnames(S)
t=arrayfun(@(x) S.(x{:}),sf,UniformOutput=false)
c=horzcat(sf,t)
end

struct2namedCell(S)
