module UnsafeAtomics

const unordered = Val{:unordered}()
const monotonic = Val{:monotonic}()
const acquire = Val{:acquire}()
const release = Val{:release}()
const acq_rel = Val{:acq_rel}()
const seq_cst = Val{:seq_cst}()

const IntTypes = Union{Int8,Int16,Int32,Int64,Int128,UInt8,UInt16,UInt32,UInt64,UInt128}

@inline julia_order(::Val{:unordered}) = :unordered
@inline julia_order(::Val{:monotonic}) = :monotonic
@inline julia_order(::Val{:acquire}) = :acquire
@inline julia_order(::Val{:release}) = :release
@inline julia_order(::Val{:acq_rel}) = :acquire_release
@inline julia_order(::Val{:seq_cst}) = :sequentially_consistent

@inline load(x) = load(x, seq_cst)
@inline store!(x, v) = store!(x, v, seq_cst)
@inline cas!(x, cmp, new) = cas!(x, cmp, new, seq_cst, seq_cst)
@inline modify!(ptr, op, x) = modify!(ptr, op, x, seq_cst)

right(_, x) = x

@inline load(x::Ptr{T}, ord::Val) where {T<:IntTypes} =
    unsafe_load(x, julia_order(ord))

@inline function store!(x::Ptr{T}, v::T, ord::Val) where {T<:IntTypes}
    unsafe_store!(x, v, julia_order(ord))
    return nothing
end

@inline cas!(x::Ptr{T}, cmp::T, new::T, so::Val, fo::Val) where {T<:IntTypes} =
    unsafe_replace!(x, cmp, new, julia_order(so), julia_order(fo)).old

@inline modify!(ptr::Ptr{T}, ::typeof(right), x::T, ord::Val) where {T<:IntTypes} =
    unsafe_swap!(ptr, x, julia_order(ord))

@inline modify!(ptr::Ptr{T}, op::OP, x::T, ord::Val) where {T<:IntTypes,OP} =
    first(unsafe_modify!(ptr, op, x, julia_order(ord)))

const OP_RMW_TABLE = [
    (+) => :add,
    (-) => :sub,
    right => :xchg,
    (&) => :and,
    (⊼) => :nand,
    (|) => :or,
    (⊻) => :xor,
    max => :max,
    min => :min,
]

for (op, rmwop) in OP_RMW_TABLE
    fn = Symbol(rmwop, "!")
    @eval @inline $fn(x, v) = $fn(x, v, seq_cst)
    @eval @inline $fn(x::Ptr{T}, v::T, ord::Val) where {T<:IntTypes} =
        modify!(x, $op, v, ord)
end

end  # module UnsafeAtomics
