// Using declarations
using x1 = 1;
using x2 = 1, y2 = 2, z2 = 3;

// Keywords as identifiers
using await = 1;
using using = 1;
using of = 1;

async function f() {
  // Await using declarations
  await using x1 = 1;
  await using x2 = 1, y2 = 2, z2 = 3;

  // Await using declarations in for inits
  for (await using x = 1;;) {}
  for (await using x of []) {}
  for await (await using x of []) {}
}

// Using declarations in for inits
for (using x = 1;;)
for (using x of []) {}

// Not a using declaration
using
x3 = 1;

// A using declaration but not an await using declaration
await
using x4 = 1;

// Not a using declaration of any form
await
using
x5 = 1;

// Not using declarations
using;
using + 1;
using[x] = 1;