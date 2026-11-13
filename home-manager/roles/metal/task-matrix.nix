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
        vikunjaLabel = null; # TODO: id of this context's Vikunja label
        vikunjaRoots = [ ]; # TODO: ids of the Vikunja tasks whose trees belong to this context
        habiticaTags = [ ]; # TODO: names of the Habitica tags that put a daily into this context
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
        vikunjaLabel = null; # TODO: id of this context's Vikunja label
        vikunjaRoots = [ ]; # TODO: ids of the Vikunja tasks whose trees belong to this context
        habiticaTags = [ ]; # TODO: names of the Habitica tags that put a daily into this context
        habiticaTodos = true;
      }
      {
        key = "engagement";
        name = "Ehrenamt";
        vikunjaLabel = null; # TODO: id of this context's Vikunja label
        vikunjaRoots = [ ]; # TODO: ids of the Vikunja tasks whose trees belong to this context
        habiticaTags = [ ]; # TODO: names of the Habitica tags that put a daily into this context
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
      {
        key = "opensource";
        name = "Open Source";
        vikunjaLabel = null; # TODO: id of this context's Vikunja label
        vikunjaRoots = [ ]; # TODO: ids of the Vikunja tasks whose trees belong to this context
        habiticaTags = [ ]; # TODO: names of the Habitica tags that put a daily into this context
      }
    ];
  };
}
