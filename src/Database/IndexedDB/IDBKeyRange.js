"use strict"

export function _bound(lower, upper, lowerOpen, upperOpen) {
    try {
        return IDBKeyRange.bound(lower, upper, lowerOpen, upperOpen)
    } catch {
        return null
    }
}

export const _includes = (range, key) => range.includes(key)
export const _lower = range => range.lower
export const _lowerBound = (lower, open) => IDBKeyRange.lowerBound(lower, open)
export const _lowerOpen = range => range.lowerOpen
export const _only = key => IDBKeyRange.only(key)
export const _upper = range => range.upper
export const _upperBound = (upper, open) => IDBKeyRange.upperBound(upper, open)
export const _upperOpen = range => range.upperOpen
