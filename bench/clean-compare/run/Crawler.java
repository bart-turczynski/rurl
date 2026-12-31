// Crawler SETTINGS.json URLS.json OUT: BasicURLNormalizer of crawler-commons
import com.google.gson.*;
import crawlercommons.filters.basic.BasicURLNormalizer;
import java.io.PrintWriter;
import java.nio.file.*;
import java.util.*;

public class Crawler {
  public static void main(String[] v) throws Exception {
    Gson g = new GsonBuilder().serializeNulls().disableHtmlEscaping().create();
    JsonArray urls = JsonParser.parseString(Files.readString(Path.of(v[1]))).getAsJsonArray();
    try (PrintWriter out = new PrintWriter(v[2], "UTF-8")) {
      for (JsonElement s : JsonParser.parseString(Files.readString(Path.of(v[0]))).getAsJsonArray()) {
        JsonObject o = s.getAsJsonObject();
        if (!o.get("tool").getAsString().equals("crawler-commons")) continue;
        Set<String> remove = new TreeSet<>();
        JsonElement r = o.getAsJsonObject("args").get("remove");
        if (r != null) r.getAsJsonArray().forEach(x -> remove.add(x.getAsString()));
        BasicURLNormalizer n = BasicURLNormalizer.newBuilder().queryParamsToRemove(remove).idnNormalization(BasicURLNormalizer.IdnNormalization.PUNYCODE).build();
        List<Object> a = new ArrayList<>();
        for (JsonElement u : urls) {
          try { String x = n.filter(u.getAsString()); a.add(x == null ? Map.of("refused", "null") : x); }
          catch (Throwable e) { a.add(Map.of("refused", e.toString())); }
        }
        out.println(g.toJson(Map.of("id", o.get("id").getAsString(), "answer", a)));
      }
    }
  }
}
