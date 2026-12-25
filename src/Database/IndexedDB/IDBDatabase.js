"use strict"

export const _close = db => () => db.close()
export const _createObjectStore = db => name => options => () => db.createObjectStore(name, options)
export const _deleteObjectStore = db => name => () => db.deleteObjectStore(name)
export const _transaction = db => stores => mode => () => db.transaction(stores, mode)
export const _name = db => db.name
export const _objectStoreNames = db => Array.from(db.objectStoreNames)
export const _version = db => db.version
export const _onAbort = db => callback => () => { db.onabort = callback }
export const _onClose = db => callback => () => { db.onclose = callback }
export const _onError = db => callback => () => { db.onerror = event => callback(event.target.error) }
export const _onVersionChange = db => callback => () => { db.onversionchange = callback }
export const _completed = tx => callback => () => tx.addEventListener("complete", callback)
export const _aborted = tx => callback => () => tx.addEventListener("abort", callback)
