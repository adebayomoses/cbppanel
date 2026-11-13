# Small extracts in the formats of the real source files.

efsy_lines <- c(
  "fipstate,fipscty,naics12,emp,year,v1",
  "1,1,221111,5,2010,",
  "1,1,311111,10,2010,",
  "1,1,311119,2.5,2010,",
  "1,1,322121,4,2010,",
  "1,1,31////,1,2010,",
  "1,1,325110,3,2017,",
  "42,1,331110,7,2010,",
  "42,1,332111,6,2010,",
  "36,5,333111,8,2010,"
)

cbp_2010_lines <- c(
  paste0('"fipstate","fipscty","naics","empflag","emp_nf","emp","qp1_nf",',
         '"qp1","ap_nf","ap","est","n1_4"'),
  '"01","001","------",,"G",10167,"G",63783,"G",273052,871,447',
  '"01","001","31----",,"G",3621,"G",36184,"G",150997,144,62',
  '"01","001","311///","F","D",0,"D",0,"D",0,27,12',
  '"01","001","322///",,"G",500,"G",1,"G",1,5,1',
  '"01","001","3221//",,"G",500,"G",1,"G",1,5,1',
  '"01","999","31----",,"G",50,"G",1,"G",1,2,1'
)

cbp_2021_lines <- c(
  paste0('"fipstate","fipscty","naics","emp_nf","emp","qp1_nf","qp1",',
         '"ap_nf","ap","est","n<5"'),
  '"01","001","31----","G",3700,"G",1,"G",1,150,60',
  '"01","001","311///","H",900,"H",1,"H",1,20,5',
  '"01","001","325///","J",300,"J",1,"J",1,10,5'
)

adj_2010_lines <- c(
  '"Bradford County, PA"\t42015\t"Bradford County, PA"\t42015',
  '\t\t"Chemung County, NY"\t36015',
  '\t\t"Tioga County, PA"\t42117',
  '"Chemung County, NY"\t36015\t"Chemung County, NY"\t36015',
  '\t\t"Bradford County, PA"\t42015',
  '"Tioga County, PA"\t42117\t"Tioga County, PA"\t42117',
  '\t\t"Bradford County, PA"\t42015'
)

adj_pipe_lines <- c(
  "County Name|County GEOID|Neighbor Name|Neighbor GEOID",
  "Bradford County, PA|42015|Bradford County, PA|42015",
  "Bradford County, PA|42015|Chemung County, NY|36015",
  "Chemung County, NY|36015|Bradford County, PA|42015"
)
