package de.tobiasarens.aoc26.day01;

import de.tobiasarens.aoc26.common.DayResult;
import de.tobiasarens.aoc26.common.DayService;
import de.tobiasarens.aoc26.common.DaySolver;
import org.springframework.stereotype.Service;

import java.util.stream.Collectors;

@DaySolver(1)
@Service
public class Day01Service extends DayService {


    private Solver part1Solver = new Part1Solver();
    private Solver part2Solver = new Part2Solver();

    @Override
    public Day01Output part1(String input) {

        Day01Input parsed = new Day01Input(InputMapper.splitOnNewLine(input).stream().map(Integer::parseInt).collect(Collectors.toUnmodifiableList()));
        return part1Solver.solve(parsed);
    }


    @Override
    public Day01Output part2(String input) {
        Day01Input parsed = new Day01Input(InputMapper.splitOnNewLine(input).stream().map(Integer::parseInt).collect(Collectors.toUnmodifiableList()));
        return part2Solver.solve(parsed);
    }

}
