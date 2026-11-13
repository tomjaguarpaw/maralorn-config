let
  context =
    c:
    {
      fallback = false;
      vikunjaLabel = null;
      vikunjaRoots = [ ];
      habiticaTags = [ ];
      habiticaTodos = false;
      githubProjects = [ ];
      inboxQueues = [ ];
    }
    // c;
in
{
  xdg.configFile."task-matrix.json".text = builtins.toJSON {
    contexts = map context [
      {
        key = "work";
        name = "Arbeit";
        githubProjects = [
          {
            owner = "heilmannsoftware";
            number = 17;
          }
        ];
        inboxQueues = [
          "Arbeit-E-Mails"
          "Reviews"
        ];
      }
      {
        key = "household";
        name = "Haushalt";
        habiticaTodos = true;
      }
      {
        key = "opensource";
        name = "Open Source";
      }
      {
        key = "engagement";
        name = "Ehrenamt";
      }
      {
        key = "default";
        name = "Standard";
        fallback = true;
        inboxQueues = [
          "E-Mails"
          "Inbox"
          "Sortieren"
        ];
      }
    ];
  };
}
