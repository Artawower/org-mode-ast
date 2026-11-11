import { parse } from '../parser';
import { hasNodeIncorrectRanges } from '../../test-helper';
import { OrgNode } from '../../models/index.js';

describe('Clock', () => {
  it('should parse open (running) clock', () => {
    const orgDoc = `CLOCK: [2024-01-01 Mon 10:00]`;
    const result = parse(orgDoc);

    expect(hasNodeIncorrectRanges(result, orgDoc)).toBeFalsy();
    expect(result.toString()).toMatchInlineSnapshot(`
      "root [0-29]
        clock [0-29]
          clockKeyword [0-6] ("CLOCK:")
          text [6-7] (" ")
          date [7-29]
            operator [7-8] ("[")
            text [8-28] ("2024-01-01 Mon 10:00")
            operator [28-29] ("]")
      "
    `);
  });

  it('should parse closed clock with duration', () => {
    const orgDoc = `CLOCK: [2024-01-01 Mon 10:00]--[2024-01-01 Mon 12:00] =>  2:00`;
    const result = parse(orgDoc);

    expect(hasNodeIncorrectRanges(result, orgDoc)).toBeFalsy();
    expect(result.toString()).toMatchInlineSnapshot(`
      "root [0-62]
        clock [0-62]
          clockKeyword [0-6] ("CLOCK:")
          text [6-7] (" ")
          dateRange [7-53]
            date [7-29]
              operator [7-8] ("[")
              text [8-28] ("2024-01-01 Mon 10:00")
              operator [28-29] ("]")
            operator [29-31] ("--")
            date [31-53]
              operator [31-32] ("[")
              text [32-52] ("2024-01-01 Mon 12:00")
              operator [52-53] ("]")
          clockDuration [53-62]
            operator [53-58] (" =>  ")
            text [58-62] ("2:00")
      "
    `);
  });

  it('should parse multi-day clock', () => {
    const orgDoc = `CLOCK: [2024-01-01 Mon 23:00]--[2024-01-02 Tue 01:30] =>  2:30`;
    const result = parse(orgDoc);

    expect(hasNodeIncorrectRanges(result, orgDoc)).toBeFalsy();
    expect(result.toString()).toMatchInlineSnapshot(`
      "root [0-62]
        clock [0-62]
          clockKeyword [0-6] ("CLOCK:")
          text [6-7] (" ")
          dateRange [7-53]
            date [7-29]
              operator [7-8] ("[")
              text [8-28] ("2024-01-01 Mon 23:00")
              operator [28-29] ("]")
            operator [29-31] ("--")
            date [31-53]
              operator [31-32] ("[")
              text [32-52] ("2024-01-02 Tue 01:30")
              operator [52-53] ("]")
          clockDuration [53-62]
            operator [53-58] (" =>  ")
            text [58-62] ("2:30")
      "
    `);
  });

  it('should parse clock inside logbook drawer', () => {
    const orgDoc = `* Task
:LOGBOOK:
CLOCK: [2024-01-01 Mon 10:00]--[2024-01-01 Mon 12:00] =>  2:00
:END:`;
    const result = parse(orgDoc);

    expect(hasNodeIncorrectRanges(result, orgDoc)).toBeFalsy();
    expect(result.toString()).toMatchInlineSnapshot(`
      "root [0-85]
        headline [0-85]
            :level 1:
          title [0-7]
            operator [0-2] ("* ")
            text [2-6] ("Task")
            newLine [6-7]
          section [7-85]
            property [7-16]
              text [7-16] (":LOGBOOK:")
            newLine [16-17]
            clock [17-79]
              clockKeyword [17-23] ("CLOCK:")
              text [23-24] (" ")
              dateRange [24-70]
                date [24-46]
                  operator [24-25] ("[")
                  text [25-45] ("2024-01-01 Mon 10:00")
                  operator [45-46] ("]")
                operator [46-48] ("--")
                date [48-70]
                  operator [48-49] ("[")
                  text [49-69] ("2024-01-01 Mon 12:00")
                  operator [69-70] ("]")
              clockDuration [70-79]
                operator [70-75] (" =>  ")
                text [75-79] ("2:00")
            newLine [79-80]
            property [80-85]
              text [80-85] (":END:")
      "
    `);
  });

  it('should parse clock with two-digit hours in duration', () => {
    const orgDoc = `CLOCK: [2024-01-01 Mon 00:00]--[2024-01-01 Mon 23:45] => 23:45`;
    const result = parse(orgDoc);

    expect(hasNodeIncorrectRanges(result, orgDoc)).toBeFalsy();
    expect(result.toString()).toMatchInlineSnapshot(`
      "root [0-62]
        clock [0-62]
          clockKeyword [0-6] ("CLOCK:")
          text [6-7] (" ")
          dateRange [7-53]
            date [7-29]
              operator [7-8] ("[")
              text [8-28] ("2024-01-01 Mon 00:00")
              operator [28-29] ("]")
            operator [29-31] ("--")
            date [31-53]
              operator [31-32] ("[")
              text [32-52] ("2024-01-01 Mon 23:45")
              operator [52-53] ("]")
          clockDuration [53-62]
            operator [53-57] (" => ")
            text [57-62] ("23:45")
      "
    `);
  });

  it('should NOT parse CLOCK keyword in middle of line as clock', () => {
    const orgDoc = `Some text CLOCK: [2024-01-01 Mon 10:00]`;
    const result = parse(orgDoc);

    expect(hasNodeIncorrectRanges(result, orgDoc)).toBeFalsy();
    expect(result.toString()).toMatchInlineSnapshot(`
      "root [0-39]
        text [0-17] ("Some text CLOCK: ")
        date [17-39]
          operator [17-18] ("[")
          text [18-38] ("2024-01-01 Mon 10:00")
          operator [38-39] ("]")
      "
    `);
  });

  it('should keep earlier logbook clocks intact while wrapping later ones', () => {
    const orgDoc = `* TODO Task
:LOGBOOK:
CLOCK: [2024-01-01 Mon 10:00]--[2024-01-01 Mon 11:00] =>  1:00
CLOCK: [2024-01-02 Tue 10:00]--[2024-01-02 Tue 10:30] =>  0:30
:END:
`;
    const result = parse(orgDoc);

    expect(hasNodeIncorrectRanges(result, orgDoc)).toBeFalsy();
    expect(result.toString()).toMatchInlineSnapshot(`
      "root [0-154]
        headline [0-154]
            :level 1:
          title [0-12]
            operator [0-2] ("* ")
            todoKeyword [2-6] ("TODO")
            text [6-11] (" Task")
            newLine [11-12]
          section [12-154]
            property [12-21]
              text [12-21] (":LOGBOOK:")
            newLine [21-22]
            clock [22-84]
              clockKeyword [22-28] ("CLOCK:")
              text [28-29] (" ")
              dateRange [29-75]
                date [29-51]
                  operator [29-30] ("[")
                  text [30-50] ("2024-01-01 Mon 10:00")
                  operator [50-51] ("]")
                operator [51-53] ("--")
                date [53-75]
                  operator [53-54] ("[")
                  text [54-74] ("2024-01-01 Mon 11:00")
                  operator [74-75] ("]")
              clockDuration [75-84]
                operator [75-80] (" =>  ")
                text [80-84] ("1:00")
            newLine [84-85]
            clock [85-147]
              clockKeyword [85-91] ("CLOCK:")
              text [91-92] (" ")
              dateRange [92-138]
                date [92-114]
                  operator [92-93] ("[")
                  text [93-113] ("2024-01-02 Tue 10:00")
                  operator [113-114] ("]")
                operator [114-116] ("--")
                date [116-138]
                  operator [116-117] ("[")
                  text [117-137] ("2024-01-02 Tue 10:30")
                  operator [137-138] ("]")
              clockDuration [138-147]
                operator [138-143] (" =>  ")
                text [143-147] ("0:30")
            newLine [147-148]
            property [148-153]
              text [148-153] (":END:")
            newLine [153-154]
      "
    `);
  });

  it('should keep list item ranges when a clock follows the list', () => {
    const orgDoc = `* Task
- Item
CLOCK: [2024-01-01 Mon 10:00]`;
    const result = parse(orgDoc);

    expect(hasNodeIncorrectRanges(result, orgDoc)).toBeFalsy();
    expect(result.toString()).toMatchInlineSnapshot(`
      "root [0-43]
        headline [0-43]
            :level 1:
          title [0-7]
            operator [0-2] ("* ")
            text [2-6] ("Task")
            newLine [6-7]
          section [7-43]
            list [7-14]
                :unordered:
                :level 0:
              listItem [7-14]
                title [7-14]
                  operator [7-9] ("- ")
                  text [9-13] ("Item")
                  newLine [13-14]
            clock [14-43]
              clockKeyword [14-20] ("CLOCK:")
              text [20-21] (" ")
              date [21-43]
                operator [21-22] ("[")
                text [22-42] ("2024-01-01 Mon 10:00")
                operator [42-43] ("]")
      "
    `);
  });

  it('should wrap logbook clocks in linear position recalculations', () => {
    const countRecalculations = (clockCount: number): number => {
      const clock =
        'CLOCK: [2024-01-01 Mon 10:00]--[2024-01-01 Mon 11:00] =>  1:00\n';
      const orgDoc = `* TODO Task\n:LOGBOOK:\n${clock.repeat(
        clockCount
      )}:END:\n`;
      const prototype = OrgNode.prototype as unknown as Record<
        string,
        () => void
      >;
      const spy = jest.spyOn(prototype, 'recalculateForEachNestedNodes');
      parse(orgDoc);
      const calls = spy.mock.calls.length;
      spy.mockRestore();
      return calls;
    };

    const growth = countRecalculations(200) / countRecalculations(100);

    expect(growth).toBeLessThan(3);
  });
});
