package de.tobiasarens.aoc26.day01;

import org.springframework.beans.factory.annotation.Autowired;
import org.springframework.web.bind.annotation.PostMapping;
import org.springframework.web.bind.annotation.RequestBody;
import org.springframework.web.bind.annotation.RequestMapping;
import org.springframework.web.bind.annotation.RestController;

import java.util.stream.Collectors;

@RestController()
@RequestMapping("legacy/day01")
public class Day01Controller {

    @Autowired
    private Day01Service service;

    @PostMapping("/part1")
    public Day01Output solve(@RequestBody String input) {

        Day01Input parsed = new Day01Input(InputMapper.splitOnNewLine(input).stream().map(Integer::parseInt).collect(Collectors.toUnmodifiableList()));

        return service.part1(input);

    }

    @PostMapping("/part2")
    public Day01Output solvePart2(@RequestBody String input) {

        Day01Input parsed = new Day01Input(InputMapper.splitOnNewLine(input).stream().map(Integer::parseInt).collect(Collectors.toUnmodifiableList()));

        return service.part2(input);

    }
}
