app [main!] { pf: platform "https://github.com/roc-lang/basic-cli/releases/download/0.28.1/7brgwR8YUqfeGrkdfF1V4GPPN7DnP7ftqub9KcrTEZtr.tar.zst" }

import pf.OsStr
import pf.Stderr
import pf.Stdin
import pf.Stdout

main! : List(OsStr) => Try({}, _)
main! = |_| {
	numbers = Stdin.lines()
		|> Stream.fold!(
			[],
			|acc, item|
				match item {
					Ok(line) =>
						match U16.from_str(line) {
							Ok(int) => List.append(acc, int)
							Err(BadNumStr) => crash "Bad line: ${line}"
						}
					Err(error) => {
						dbg error
						crash "Could not read stdin"
					}
				},
		)

	grouped =
		numbers
			|> List.fold(
				Dict.empty(),
				|acc, number|
					Dict.update(
						acc,
						number,
						|maybe| Ok(maybe.ok_or(0) + 1),
					),
			)

	sorted =
		grouped
			|> Dict.to_list
			|> List.sort_by(|(_, count)| count)

	a =
		sorted
			|> List.take_last(3)
			|> List.fold(1.U32, |acc, (number, _)| acc * number.to_u32())

	b =
		sorted
			|> List.take_first(3)
			|> List.fold(1.U32, |acc, (number, _)| acc * number.to_u32())

	Stdout.line!("${a.to_str()}\n${b.to_str()}")
}
