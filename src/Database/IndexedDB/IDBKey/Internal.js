"use strict"

export const _int = Number
export const _number = Number
export const _string = String
export const _array = keys => Array.from(keys)

export const _dateTimeToForeign = (y, m, d, h, mi, s, ms) =>
    new Date(y, m, d, h, mi, s, ms)

export const _dateParts = date => ({
    year: date.getFullYear(),
    month: date.getMonth(),
    day: date.getDate(),
    hour: date.getHours(),
    minute: date.getMinutes(),
    second: date.getSeconds(),
    millisecond: date.getMilliseconds()
})
