{
  #hardware.printers = {
  #  ensureDefaultPrinter = "Jakobs-Drucker";
  #  ensurePrinters = [
  #    {
  #      name = "Jakobs-Drucker";
  #      location = "Mobil";
  #      description = "Brother MFC-L2710DW";
  #      deviceUri = "ipp://BRW8CC84B70E3BD.local";
  #      model = "everywhere";
  #    }
  #  ];
  #};
  services = {
    avahi.enable = true;
    printing.enable = true;
    #printing.clientConf = "ServerName athene.fritz.box";
  };
}
