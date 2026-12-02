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

	a = instructions.fold(0, walk)

	counts =
		instructions.fold(Dict.empty(), |dict, instruction|
			dict.update(instruction, |maybe| Ok(maybe.ok_or(0) + 1.U32)))

	b =
		consume(0, counts)

	Stdout.line!("${a.to_str()}\n${b.to_str()}")
}

walk : I32, U8 -> I32
walk = |position, instruction| {
	diff = instruction.to_i32() - (position % 6)
	step = if diff <= 0 {
		diff + 6
	} else {
		diff
	}
	position + step
}

consume : I32, Dict(U8, U32) -> I32
consume = |position, counts| {
	i = (position % 6).to_u8_wrap()
	match find_instruction(i, i, counts) {
		Err(NoMoreInstructions) => position
		Ok((instruction, new_counts)) => {
			consume(walk(position, instruction), new_counts)
		}
	}
}

find_instruction : U8, U8, Dict(U8, U32) -> Try((U8, Dict(U8, U32)), [NoMoreInstructions])
find_instruction = |i, start_i, counts| {
	maybe_return = match counts.get(i) {
		Ok(count) =>
			if count > 0 {
				Ok((i, counts.insert(i, count - 1)))
			} else {
				Err(No)
			}
		Err(KeyNotFound) => Err(No)
	}

	match maybe_return {
		Ok(return_value) => Ok(return_value)
		Err(No) => {
			next = if i == 0 {
				5
			} else {
				(i - 1) % 6
			}
			if next == start_i {
				Err(NoMoreInstructions)
			} else {
				find_instruction(next, start_i, counts)
			}
		}
	}
}
