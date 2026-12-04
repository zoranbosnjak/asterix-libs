"""This program generates samples of all categories, with all data bits set to
0 and 1.
"""

import sys
from binascii import hexlify
from typing import *

from asterix.base import *
import asterix.generated as GenReal
import tests.generated as GenTest
from tests import sample_records

manifest: Any = None
args = sys.argv[1:]
if args == []:
    manifest = GenReal.manifest
elif args == ['--testspecs']:
    manifest = GenTest.manifest
else:
    print('Unexpected argument')
    sys.exit(1)

latest = [manifest['CATS'][cat][-1] for cat in manifest['CATS']]


def dump(Spec: AstCat, r: Record) -> None:
    db = Spec.create([r])  # type: ignore
    print(hexlify(db.unparse().to_bytes()).decode('utf-8'))


for Spec in latest:
    for (_m_name, r1, r2) in sample_records(Spec):
        dump(Spec, r1)
        dump(Spec, r2)
