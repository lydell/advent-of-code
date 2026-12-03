app [main!] { pf: platform "https://github.com/roc-lang/basic-cli/releases/download/0.28.1/7brgwR8YUqfeGrkdfF1V4GPPN7DnP7ftqub9KcrTEZtr.tar.zst" }

import pf.OsStr
import pf.Stderr
import pf.Stdin
import pf.Stdout

main! : List(OsStr) => Try({}, _)
main! = |_| {
	bytes = Stdin.read_to_end!() ? NoStdin

	(_, _, last, all_but_last) =
		bytes.fold(
			(0, 0, [], []),
			|(x, y, current, acc), byte|
				match byte {
					# newline
					10 => (0, y + 1, [], acc.append(current))
					# #
					35 => (x + 1, y, current.append(x), acc)
					# .
					46 => (x + 1, y, current, acc)
					_ => crash "Unexpected byte: ${byte.to_str()}"
				},
		)

	map = all_but_last.append(last)

	$count : U32
	var $count = 0

	for y in 0..<map.len() {
		line = map.get(y) ? YFail
		for i in 0..<line.len() {
			x = line.get(i) ? XFail
			for j in i + 1..<line.len() {
				x2 = line.get(j) ? XFail2
				dx = x2 - x
				y2 = y + dx
				match map.get(y2) {
					Ok(line2) => {
						if line2.contains(x) and line2.contains(x2) {
							$count = $count + 1
						}
					}
					Err(OutOfBounds) => {}
				}
			}
		}
	}

	Stdout.line!($count.to_str())
}
