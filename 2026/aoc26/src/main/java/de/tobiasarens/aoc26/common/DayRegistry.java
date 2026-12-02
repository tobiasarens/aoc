package de.tobiasarens.aoc26.common;

import org.springframework.aop.support.AopUtils;
import org.springframework.core.annotation.AnnotatedElementUtils;
import org.springframework.http.HttpStatus;
import org.springframework.stereotype.Component;
import org.springframework.web.server.ResponseStatusException;

import java.lang.reflect.AnnotatedElement;
import java.util.HashMap;
import java.util.List;
import java.util.Map;

@Component
public class DayRegistry {

    private final Map<Integer, DayService> services;

    public DayRegistry(List<DayService> discoveredServices) {
        Map<Integer, DayService> registered = new HashMap<>();

        for (DayService service : discoveredServices) {
            Class<?> targetClass = AopUtils.getTargetClass(service);

            DaySolver annotation = AnnotatedElementUtils.findMergedAnnotation(targetClass, DaySolver.class);
            if (annotation == null) {
                throw new IllegalStateException("Missing @DaySolver");
            }

            int day = annotation.value();

            if (registered.putIfAbsent(day, service) != null) {
                throw new IllegalStateException("Multiple definitions for day " + day);
            }
        }

        services = registered;
    }

    public DayService get(int day) {
        DayService service = services.get(day);

        if (service == null) {
            throw new ResponseStatusException(HttpStatus.NOT_FOUND, "No Solution registered for day " + day);
        }

        return service;
    }
}
