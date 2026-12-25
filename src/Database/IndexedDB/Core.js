"use strict"

export const _direction = cursor => cursor.direction
export const _mode = tx => tx.mode
export const _database = db => ({ name: db.name, version: db.version })
export const _index = index => ({
    name: index.name, keyPath: String(index.keyPath), multiEntry: index.multiEntry, unique: index.unique
})
export const _store = store => ({
    name: store.name, keyPath: String(store.keyPath), autoIncrement: store.autoIncrement
})
export const _range = range => ({
    lower: String(range.lower), upper: String(range.upper),
    lowerOpen: range.lowerOpen, upperOpen: range.upperOpen
})
