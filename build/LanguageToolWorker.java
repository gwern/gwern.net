// Private, line-delimited JSON pipe for markdown.el. Run with Java's source
// launcher and LanguageTool 6.6's commandline jar on the class path.
import com.google.gson.Gson;
import java.io.*;
import java.util.*;
import java.util.regex.Pattern;
import org.languagetool.*;
import org.languagetool.rules.CategoryId;
import org.languagetool.tools.StringTools;
import org.languagetool.tools.Tools;
import static java.nio.charset.StandardCharsets.UTF_8;

class LanguageToolWorker {
    private static final Pattern BREAK = Pattern.compile("\\r\\n?|\\n");
    private static final Pattern COMMENT = Pattern.compile("<!--.*?-->", Pattern.DOTALL);
    private static final Pattern TAG = Pattern.compile("(?<!<)<[^<>]+>", Pattern.DOTALL);

    // The CLI filters XML before checking. Keep the original UTF-16 index of
    // each surviving character, including the space substituted for a comment.
    private static String filter(String text, int[] source, Pattern pattern, String replacement) {
        var match = pattern.matcher(text);
        var result = new StringBuilder();
        int last = 0;
        while (match.find()) {
            System.arraycopy(source, last, source, result.length(), match.start() - last);
            result.append(text, last, match.start());
            source[result.length()] = source[match.start()];
            result.append(replacement);
            last = match.end();
        }
        System.arraycopy(source, last, source, result.length(), text.length() - last);
        return result.append(text, last, text.length()).toString();
    }

    private static void checkLine(JLanguageTool tool, String line, int base, List<Object> out)
            throws IOException {
        String text = StringTools.filterXML(line);
        var matches = tool.check(text + "\n");  // CLI -b --line-by-line
        if (matches.isEmpty()) return;
        int[] source = new int[line.length()];
        Arrays.setAll(source, i -> i);
        if (!text.equals(line)) {
            String plain = filter(line, source, COMMENT, " ");
            if (!text.equals(filter(plain, source, TAG, "")))
                throw new IOException("Unexpected LanguageTool markup filter");
        }
        for (var match : matches) {
            int from = match.getFromPos(), to = match.getToPos();
            if (from < 0 || to <= from || to > text.length())
                throw new IOException("Invalid LanguageTool match bounds");
            int start = source[from], end = source[to - 1] + 1;
            String original = line.substring(start, end);
            // Never offer a replacement which would silently delete markup.
            var suggestions = original.equals(text.substring(from, to))
                ? match.getSuggestedReplacements() : List.of();
            out.add(List.of(base + line.codePointCount(0, start), original,
                            match.getRule().getFullId(),
                            tool.getLanguage().toAdvancedTypography(match.getMessage()), suggestions));
        }
    }

    private static List<Object> check(JLanguageTool tool, String text) throws IOException {
        var result = new ArrayList<>();
        var breaks = BREAK.matcher(text);
        int start = 0, base = 0;
        while (breaks.find()) {
            checkLine(tool, text.substring(start, breaks.start()), base, result);
            base += text.codePointCount(start, breaks.end());
            start = breaks.end();
        }
        if (start < text.length()) checkLine(tool, text.substring(start), base, result);
        return result;
    }

    public static void main(String[] args) throws IOException {
        var input = new BufferedReader(new InputStreamReader(System.in, UTF_8));
        var output = new PrintWriter(System.out, true, UTF_8);
        System.setOut(System.err);  // Keep library diagnostics out of the protocol.
        var language = Languages.getLanguageForShortCode(args[0]);
        var mother = args[1].isEmpty() ? null : Languages.getLanguageForShortCode(args[1]);
        language.getSentenceTokenizer().setSingleLineBreaksMarksParagraph(true);
        var tool = new MultiThreadedJLanguageTool(language, mother);
        try {
            tool.setCleanOverlappingMatches(false);
            var disabled = new HashSet<CategoryId>();
            for (String id : args[3].split(",")) if (!id.isEmpty()) disabled.add(new CategoryId(id));
            Tools.selectRules(tool, disabled, Set.of(), new HashSet<>(Arrays.asList(args[2].split(","))),
                              Set.of(), false, false);
            var json = new Gson();
            String request;
            while ((request = input.readLine()) != null)
                output.println(json.toJson(check(tool, json.fromJson(request, String.class))));
        } finally {
            tool.shutdown();
        }
    }
}
