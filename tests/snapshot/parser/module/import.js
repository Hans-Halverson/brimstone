import 'a';

import * as a1 from 'b';


import a2 from 'b';

import a3, * as b1 from 'c';

import a4, { b2 } from 'c';


import {} from 'a';

import {a5} from 'b';

import {a6,} from 'b';

import {a7, b3, c1} from 'd';

import {a8 as b4, c2, d1 as e1} from 'f';

import {'a' as b5, 'c' as d2} from 'e';

import(a1)

import(a1);


// Contextual keywords allowed as import bindings
import of from 'a';
import async from 'b';
import from from 'a';
import using from 'a';
import as from 'a';
import get from 'a';
import set from 'a';
import target from 'a';
import meta from 'a';