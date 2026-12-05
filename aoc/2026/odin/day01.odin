package main

import "core:fmt"
import "core:os"
import "core:slice"
import "core:strconv"
import "core:strings"
import "core:testing"

EXAMPLE :: `
57
57
55
57
76
78
57
45
43
78
43
76
43
78
57
45
57
76
43
43
76
`


@(test)
test_part1_example :: proc(t: ^testing.T) {
	tallied := tally(EXAMPLE)
	defer delete(tallied)
	testing.expect_value(t, solve1(tallied), 186276)
}

@(test)
test_part2_example :: proc(t: ^testing.T) {
	tallied := tally(EXAMPLE)
	defer delete(tallied)
	testing.expect_value(t, solve2(tallied), 193050)
}


tally :: proc(input: string) -> []slice.Map_Entry(int, int) {
	text := input
	counts := make(map[int]int)
	defer delete(counts)

	for line in strings.split_lines_iterator(&text) {
		if line == "" {continue}
		num, ok := strconv.parse_int(line)
		if !ok {
			fmt.panicf("bad line: %q", line)
		}
		counts[num] += 1
	}

	entries, err := slice.map_entries(counts)
	if err != nil {
		fmt.panicf("could not convert map: %v", err)
	}

	slice.sort_by(entries, proc(a, b: slice.Map_Entry(int, int)) -> bool {
		return b.value < a.value
	})
	return entries

}

product :: proc(entries: []slice.Map_Entry(int, int)) -> int {
	total := 1
	for entry in entries {
		total *= entry.key
	}

	return total
}

solve1 :: proc(tallied: []slice.Map_Entry(int, int)) -> int {
	return product(tallied[:3])
}

solve2 :: proc(tallied: []slice.Map_Entry(int, int)) -> int {
	return product(tallied[len(tallied) - 3:])
}


main :: proc() {
	data, err := os.read_entire_file("../inputs/Day01.txt", context.allocator)
	if err != nil {
		fmt.panicf("Could not read file: %v", err)
	}
	defer delete(data)

	tallied := tally(string(data))
	defer delete(tallied)

	part1 := solve1(tallied)
	part2 := solve2(tallied)

	fmt.println("Part 1:", part1)
	fmt.println("Part 2:", part2)
}
