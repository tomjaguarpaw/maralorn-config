let
  context =
    c:
    {
      fallback = false;
      followsWorkMode = false;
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
        followsWorkMode = true;
        vikunjaLabel = 36;
        vikunjaRoots = [ 226 ];
        habiticaTags = [ "work" ];
        githubProjects = [
          {
            owner = "heilmannsoftware";
            number = 17;
          }
        ];
        inboxQueues = [
          "Arbeit-E-Mails"
          "Reviews"
          "Discuss"
        ];
      }
      {
        key = "household";
        name = "Haushalt";
        vikunjaLabel = 34;
        vikunjaRoots = [ 227 ];
        habiticaTodos = true;
      }
      {
        key = "engagement";
        name = "Ehrenamt";
        vikunjaLabel = 44;
        vikunjaRoots = [ 1046 ];
      }
      {
        key = "default";
        name = "Standard";
        fallback = true;
        habiticaTags = [ "default" ];
        inboxQueues = [
          "E-Mails"
          "Inbox"
          "Sortieren"
        ];
      }
      {
        key = "opensource";
        name = "Open Source";
        vikunjaLabel = 37;
        vikunjaRoots = [ 223 ];
      }
    ];
  };
}
