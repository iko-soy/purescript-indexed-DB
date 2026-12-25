"use strict"

export const _deleteDatabase = name => () => indexedDB.deleteDatabase(name)
export const _deleted = request => callback => () => { request.onsuccess = callback }
export const _open = name => () => indexedDB.open(name)
export const _openVersion = name => version => () => indexedDB.open(name, version)
export const _blocked = request => callback => () => { request.onblocked = callback }
export const _upgrade = request => callback => () => { request.onupgradeneeded = callback }
export const _close = db => () => db.close()
