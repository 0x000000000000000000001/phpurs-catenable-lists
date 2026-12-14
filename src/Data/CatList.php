<?php
declare(strict_types=1);

namespace Data\CatList;

final class CatListObj
{
    /** @param array<int, mixed> $array */
    public function __construct(
        public array $array,
        public int $offset = 0,
    ) {}
}

#[\PhpursExport('empty')]
function emptyList(): CatListObj
{
    return new CatListObj([]);
}

#[\PhpursExport('null')]
function isNull(CatListObj $cat): bool
{
    return \count($cat->array) === $cat->offset;
}

function length(CatListObj $cat): int
{
    return \count($cat->array) - $cat->offset;
}

function append(CatListObj $cat1, CatListObj $cat2): CatListObj
{
    $a1 = \array_slice($cat1->array, $cat1->offset);
    $a2 = \array_slice($cat2->array, $cat2->offset);
    return new CatListObj(\array_merge($a1, $a2));
}

function cons(mixed $a, CatListObj $cat): CatListObj
{
    if ($cat->offset > 0) {
        $newArr = $cat->array;
        $newArr[$cat->offset - 1] = $a;
        return new CatListObj($newArr, $cat->offset - 1);
    }
    $a1 = \array_slice($cat->array, $cat->offset);
    \array_unshift($a1, $a);
    return new CatListObj($a1);
}

function singleton(mixed $a): CatListObj
{
    return new CatListObj([$a]);
}

function snoc(CatListObj $cat, mixed $a): CatListObj
{
    $newArr = $cat->array;
    $newArr[] = $a;
    return new CatListObj($newArr, $cat->offset);
}

function unconsImpl(mixed $nothing, callable $just, CatListObj $cat): mixed
{
    if (\count($cat->array) === $cat->offset) {
        return $nothing;
    }
    $val = $cat->array[$cat->offset];
    $rest = new CatListObj($cat->array, $cat->offset + 1);
    $f = $just($val);
    return $f($rest);
}
