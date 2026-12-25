"use strict"

export const _abort = tx => () => tx.abort()
export const _error = tx => tx.error
export const _mode = tx => tx.mode
export const _objectStore = tx => name => () => tx.objectStore(name)
export const _onAbort = tx => callback => () => { tx.onabort = callback }
export const _onComplete = tx => callback => () => { tx.oncomplete = callback }
export const _onError = tx => callback => () => { tx.onerror = event => callback(event.target.error) }
