"use strict"

export const _add = store => value => key => () => store.add(value, key ?? undefined)
export const _put = store => value => key => () => store.put(value, key ?? undefined)
export const _clear = store => () => store.clear()
export const _delete = store => query => () => store.delete(query)
export const _createIndex = store => name => path => params => () => store.createIndex(name, path, params)
export const _deleteIndex = store => name => () => store.deleteIndex(name)
export const _index = store => name => () => store.index(name)
export const _autoIncrement = store => store.autoIncrement
export const _indexNames = store => Array.from(store.indexNames)
export const _keyPath = store => store.keyPath
export const _name = store => store.name
export const _transaction = store => store.transaction
