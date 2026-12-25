"use strict"

export const _keyPath = index => index.keyPath
export const _multiEntry = index => index.multiEntry
export const _name = index => index.name
export const _objectStore = index => index.objectStore
export const _unique = index => index.unique
export const _count = index => range => () => index.count(range)
export const _get = index => range => () => index.get(range)
export const _getAllKeys = index => range => count => () => index.getAllKeys(range, count ?? undefined)
export const _getKey = index => range => () => index.getKey(range)
export const _openCursor = index => range => dir => () => index.openCursor(range, dir)
export const _openKeyCursor = index => range => dir => () => index.openKeyCursor(range, dir)
