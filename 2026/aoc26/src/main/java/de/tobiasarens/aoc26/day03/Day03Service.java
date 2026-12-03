package de.tobiasarens.aoc26.day03;

import de.tobiasarens.aoc26.common.DayResult;
import de.tobiasarens.aoc26.common.DayService;
import de.tobiasarens.aoc26.common.DaySolver;

import static de.tobiasarens.aoc26.day03.Element.TREE;

@DaySolver(3)
public class Day03Service extends DayService {

    @Override
    public DayResult part1(String input) {
        Forest forest = Forest.fromString(input);

        int squares = 0;

        var treeCoords = forest.findAll(TREE);

        for (var tree : treeCoords) {
            int remainX = forest.getHeight() - tree.y();
            int remainY = forest.getWidth() - tree.x();

            for(int i = 1; i <= Math.min(remainX, remainY); i++) {
                if(forest.get(tree.x() + i, tree.y()).equals(TREE)) {
                    if(forest.get(tree.x(), tree.y() + i).equals(TREE)) {
                        if(forest.get(tree.x() + i, tree.y() + i).equals(TREE)) {
                            squares++;
                        }
                    }
                }
            }
        }

        return new Day03Result(squares);
    }

    @Override
    public DayResult part2(String input) {
        return null;
    }
}
