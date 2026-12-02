package de.tobiasarens.aoc26;

import de.tobiasarens.aoc26.common.DayRegistry;
import de.tobiasarens.aoc26.common.DayResult;
import de.tobiasarens.aoc26.common.DayService;
import org.springframework.beans.factory.annotation.Autowired;
import org.springframework.web.bind.annotation.*;

@RestController
public class AocController {

    @Autowired
    private DayRegistry registry;

    @PostMapping("day{day:[0-9]+}/part{part:[1-2]}")
    public DayResult solve(@PathVariable("day") int day, @PathVariable("part") int part, @RequestBody String input) {
        DayService service = registry.get(day);

        if (part == 1) {
            return service.part1(input);
        }
        else if (part == 2) {
            return service.part2(input);
        }
        throw new IllegalStateException("Unexpected part");
    }
}
