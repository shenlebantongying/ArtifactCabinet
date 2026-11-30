## Basic Typing

abstract type MyType <: Any end

struct MyObj1 <: MyType
    data::Int
end

struct MyObj2 <: MyType
    data::Int
end

struct MyObjNoData <: MyType
end

function extract_data(obj1::T1, obj2::T2 ) where {T1 <: MyType, T2 <: MyType}
    obj1.data + obj2.data
end


extract_data(MyObj1(1),MyObj2(2))

##
# ERROR! there is no obvious way to prevent this?
extract_data(MyObjNoData(), MyObjNoData())
