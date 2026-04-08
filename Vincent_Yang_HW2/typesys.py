class Type:
    pass


class IntType(Type):
    pass


class FloatType(Type):
    pass


class ArrayType(Type):
    def __init__(self, base_type: Type, size: int):
        self.base_type = base_type
        self.size = size


class RecordType(Type):
    def __init__(self, fields: dict[str, Type]):
        # fields is a dictionary mapping string names to Type objects
        self.fields = fields


def is_structurally_equivalent(t1: Type, t2: Type) -> bool:
    if isinstance(t1, IntType):
        return isinstance(t2, IntType)
    if isinstance(t1, FloatType):
        return isinstance(t2, FloatType)
    if isinstance(t1, ArrayType) and isinstance(t2, ArrayType):
        return t1.size == t2.size and is_structurally_equivalent(t1.base_type, t2.base_type)
    if isinstance(t1, RecordType) and isinstance(t2, RecordType):
        if len(t1.fields) != len(t2.fields):
            return False
        for k, v in t1.fields.items():
            find = t2.fields.get(k)
            if find is None:
                return False
            if not is_structurally_equivalent(v, find):
                return False
        return True
    return False


def can_coerce(t_from: Type, t_to: Type) -> bool:
    if is_structurally_equivalent(t_from, t_to):
        return True
    if isinstance(t_from, IntType) and isinstance(t_to, FloatType):
        return True
    if isinstance(t_from, ArrayType) and isinstance(t_to, ArrayType):
        return t_from.size == t_to.size and can_coerce(t_from.base_type, t_to.base_type)
    if isinstance(t_from, RecordType) and isinstance(t_to, RecordType):
        for k, v in t_to.fields.items():
            find = t_from.fields.get(k)
            if find is None:
                return False
            if not can_coerce(find, v):
                return False
        return True
    return False


print(is_structurally_equivalent(
    RecordType({"foo": IntType(), "bar": FloatType()}),
    RecordType({"foo": IntType(), "bar": FloatType()})))

# print(can_coerce(ArrayType(IntType(), 5), ArrayType(FloatType(), 5)))
# print(can_coerce(
#     RecordType({"foo": IntType(), "bar": FloatType(), "baz": IntType()}),
#     RecordType({"foo": IntType(), "bar": FloatType(), "baz": FloatType()})))
