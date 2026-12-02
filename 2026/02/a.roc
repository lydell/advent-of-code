app [main!] { pf: platform "https://github.com/roc-lang/basic-cli/releases/download/0.28.1/7brgwR8YUqfeGrkdfF1V4GPPN7DnP7ftqub9KcrTEZtr.tar.zst" }

import pf.OsStr
import pf.Stderr
import pf.Stdin
import pf.Stdout

main! : List(OsStr) => Try({}, _)
main! = |_| {
	bytes = Stdin.read_to_end!() ? NoStdin

	instructions : List(U8)
	instructions =
		bytes.map(
			|byte| {
				match byte {
					# r
					114 => 0
					# o
					111 => 1
					# y
					121 => 2
					# b
					103 => 3
					# g
					98 => 4
					# v
					118 => 5
					_ => crash "Unexpected byte: ${byte.to_str()}"

				}
			},
		)

	distance =
		instructions.fold(
			0,
			|position, instruction| {
				diff = instruction.to_i32() - (position % 6)
				step = if diff <= 0 {
					diff + 6
				} else {
					diff
				}
				position + step
			},
		)

	Stdout.line!(distance.to_str())
}
