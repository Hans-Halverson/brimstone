/*---
description: >
  Temporal.PlainMonthDay.from preserves the leap year status of years outside the i32 range.
---*/

function assertLeapYear(year) {
  const fields = { year, monthCode: "M02", day: 29 };
  assert.sameValue(Temporal.PlainMonthDay.from(fields).day, 29);
  assert.sameValue(Temporal.PlainMonthDay.from(fields, { overflow: 'reject' }).day, 29);
}

function assertCommonYear(year) {
  const fields = { year, monthCode: "M02", day: 29 };
  assert.sameValue(Temporal.PlainMonthDay.from(fields).day, 28);
  assert.throws(RangeError, () => Temporal.PlainMonthDay.from(fields, { overflow: 'reject' }));
}

// First years outside the i32 range in each direction
assertLeapYear(2147483648);
assertCommonYear(-2147483649);

// Century years are only leap years if divisible by 400
assertLeapYear(1000000000000000);
assertCommonYear(1000000000000100);
assertCommonYear(-1000000000000100);

// Year outside the i64 range
assertLeapYear(2 ** 64);

// Years outside the i32 range are still out of range when the year is range checked
assert.throws(RangeError, () => Temporal.PlainDate.from({ year: 1000000000000004, month: 2, day: 29 }));
assert.throws(RangeError, () => Temporal.PlainDate.from({ year: -1000000000000004, month: 2, day: 29 }));
assert.throws(RangeError, () => Temporal.PlainMonthDay.from({ year: 1000000000000004, monthCode: "M02", day: 29, calendar: "gregory" }));
