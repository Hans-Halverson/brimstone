/*---
description: >
  ArrayIterator.prototype.next checks whether the iterator is done before the length is read, which
  could change the done state of the iterator.
---*/

var iterator;
var calls = 0;
var nestedResult;

var arrayLike = {
  get length() {
    if (calls++ === 0) {
      nestedResult = iterator.next();
      return 2;
    }

    return 0;
  },
};

iterator = Array.prototype.keys.call(arrayLike);

var outerResult = iterator.next();

assert.sameValue(nestedResult.done, true);
assert.sameValue(outerResult.done, false);
assert.sameValue(outerResult.value, 0);
assert.sameValue(iterator.next().done, true);
