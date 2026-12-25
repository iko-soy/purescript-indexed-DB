"use strict"

export const result = request => () => request.result
export const onSuccess = request => callback => () => { request.onsuccess = callback }
export const _onError = request => callback => () => { request.onerror = event => callback(event.target.error) }

const upgrades = new WeakMap()
export const rememberUpgrade = db => request => () => { upgrades.set(db, request) }
export const upgradeTransaction = db => () => upgrades.get(db)?.transaction
