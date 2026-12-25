"use strict"

export const _advance = cursor => count => () => cursor.advance(count)
export const _continue = cursor => key => () => cursor.continue(key ?? undefined)
export const _continuePrimaryKey = cursor => key => primaryKey => () => cursor.continuePrimaryKey(key, primaryKey)
export const _delete = cursor => () => cursor.delete()
export const _direction = cursor => cursor.direction
export const _key = cursor => () => cursor.key
export const _primaryKey = cursor => () => cursor.primaryKey
export const _source = store => index => cursor =>
    cursor.source instanceof IDBIndex ? index(cursor.source) : store(cursor.source)
export const _update = cursor => value => () => cursor.update(value)
export const _value = cursor => () => cursor.value
