/*
 * This program is part of the OpenLMIS logistics management information system platform software.
 * Copyright © 2017 VillageReach
 *
 * This program is free software: you can redistribute it and/or modify it under the terms
 * of the GNU Affero General Public License as published by the Free Software Foundation, either
 * version 3 of the License, or (at your option) any later version.
 *
 * This program is distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY;
 * without even the implied warranty of MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.
 * See the GNU Affero General Public License for more details. You should have received a copy of
 * the GNU Affero General Public License along with this program. If not, see
 * http://www.gnu.org/licenses.  For additional information contact info@OpenLMIS.org.
 */

package org.openlmis.requisition.code;

import java.time.DateTimeException;
import java.time.LocalDate;
import java.time.format.DateTimeFormatter;
import java.util.Arrays;
import java.util.List;
import java.util.function.Function;

/**
 * Renders a date using a {@link DateTimeFormatter} pattern given as the argument, for example
 * {@code {date:ddMMyyyy}} or {@code {date:yyyy-MM-dd}}. Without an argument it renders
 * {@value #DEFAULT_FORMAT}.
 *
 * @param <T> type of entity the code is generated for
 */
public final class DateToken<T> implements PatternToken<T> {

  static final String DEFAULT_FORMAT = "yyyyMMdd";
  private static final String QUOTED_TEXT = "'[^']*'";

  /**
   * Dates a format is checked against when the pattern is compiled. The last day of a leap year
   * has the widest day of year, so formats too narrow to print any date fail at startup, not on
   * the first initiate that hits such a date.
   */
  private static final List<LocalDate> PROBE_DATES = Arrays.asList(
      LocalDate.of(2000, 1, 1), LocalDate.of(2000, 12, 31));

  private final String description;
  private final Function<T, LocalDate> dateOf;

  public DateToken(String description, Function<T, LocalDate> dateOf) {
    this.description = description;
    this.dateOf = dateOf;
  }

  @Override
  public Function<T, String> bind(String argument) {
    String format = formatOf(argument);
    DateTimeFormatter formatter;
    try {
      formatter = DateTimeFormatter.ofPattern(format);
      PROBE_DATES.forEach(formatter::format);
    } catch (IllegalArgumentException | DateTimeException ex) {
      throw new CodeGenerationException(
          "Invalid date format '" + format + "' for " + description, ex);
    }
    return entity -> render(entity, formatter);
  }

  /**
   * Tells whether a date format given as a token argument contains any of the given pattern
   * letters, ignoring quoted text. A missing argument stands for the default format.
   */
  public static boolean containsField(String argument, String letters) {
    String fields = formatOf(argument).replaceAll(QUOTED_TEXT, "");
    return fields.chars().anyMatch(letter -> letters.indexOf(letter) >= 0);
  }

  private static String formatOf(String argument) {
    return argument == null || argument.isEmpty() ? DEFAULT_FORMAT : argument;
  }

  @Override
  public String apply(T entity, String argument) {
    return bind(argument).apply(entity);
  }

  private String render(T entity, DateTimeFormatter formatter) {
    LocalDate date = dateOf.apply(entity);
    if (date == null) {
      throw new CodeGenerationException(
          "Code pattern requires " + description + " but it is not set");
    }
    try {
      return date.format(formatter);
    } catch (DateTimeException ex) {
      throw new CodeGenerationException(
          "Cannot render " + description + " " + date + ": " + ex.getMessage(), ex);
    }
  }
}
